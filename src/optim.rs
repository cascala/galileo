//! Constrained optimization. Linear programs (simplex) and quadratic
//! programs (KKT conditions on every active set) are solved in exact
//! rational arithmetic; any other problem by an augmented Lagrangian search.

use crate::num::Number;
use crate::numeric::{Code, run};
use std::cmp::Ordering;

/// a · x <= b, or a · x == b when `eq`
#[derive(Clone, Debug)]
pub struct Lin {
    pub a: Vec<Number>,
    pub b: Number,
    pub eq: bool,
}

fn z() -> Number {
    Number::zero()
}

fn dot(a: &[Number], x: &[Number]) -> Number {
    a.iter().zip(x).fold(z(), |s, (p, q)| s.add(&p.mul(q)))
}

fn lt0(v: &Number) -> bool {
    v.cmp_value(z()) == Ordering::Less
}

fn gt0(v: &Number) -> bool {
    v.cmp_value(z()) == Ordering::Greater
}

#[derive(Debug)]
pub enum Lp {
    /// the optimal point, its value, and whether another point may tie
    Optimal(Vec<Number>, Number, bool),
    Infeasible,
    Unbounded,
}

/// Minimize c · x over free x subject to the constraints (two-phase simplex,
/// Bland's rule, exact for exact numbers)
pub fn lp(c: &[Number], cons: &[Lin]) -> Lp {
    let n = c.len();
    let m = cons.len();
    // columns: u (n), v (n) with x = u − v, one slack per inequality, one artificial per row
    let nslack = cons.iter().filter(|k| !k.eq).count();
    let (su, sa) = (2 * n, 2 * n + nslack);
    let w = sa + m;
    let mut tab: Vec<Vec<Number>> = vec![];
    let mut basis = vec![];
    let mut s = su;
    for (i, k) in cons.iter().enumerate() {
        let mut row = vec![z(); w + 1];
        for j in 0..n {
            row[j] = k.a[j].clone();
            row[n + j] = k.a[j].neg();
        }
        if !k.eq {
            row[s] = Number::one();
            s += 1;
        }
        row[w] = k.b.clone();
        if lt0(&k.b) {
            for v in row.iter_mut() {
                *v = v.neg();
            }
        }
        row[sa + i] = Number::one();
        tab.push(row);
        basis.push(sa + i);
    }
    let mut c1 = vec![z(); w];
    for v in c1.iter_mut().skip(sa) {
        *v = Number::one();
    }
    if simplex(&mut tab, &mut basis, &c1, w).is_err() {
        return Lp::Infeasible; // cannot happen: phase 1 is bounded below by 0
    }
    let phase1 = tab
        .iter()
        .zip(&basis)
        .fold(z(), |acc, (r, &b)| acc.add(&c1[b].mul(&r[w])));
    if !phase1.is_zero() {
        return Lp::Infeasible;
    }
    // drive artificial variables out of the basis; drop redundant rows
    let mut i = 0;
    while i < tab.len() {
        if basis[i] >= sa {
            match (0..sa).find(|&j| !tab[i][j].is_zero()) {
                Some(j) => pivot(&mut tab, &mut basis, i, j),
                None => {
                    tab.remove(i);
                    basis.remove(i);
                    continue;
                }
            }
        }
        i += 1;
    }
    let mut c2 = vec![z(); w];
    for j in 0..n {
        c2[j] = c[j].clone();
        c2[n + j] = c[j].neg();
    }
    if simplex(&mut tab, &mut basis, &c2, sa).is_err() {
        return Lp::Unbounded;
    }
    let mut zv = vec![z(); w];
    for (r, &b) in tab.iter().zip(&basis) {
        zv[b] = r[w].clone();
    }
    let x: Vec<Number> = (0..n).map(|j| zv[j].sub(&zv[n + j])).collect();
    let value = dot(c, &x);
    // a zero reduced cost on a nonbasic column: moving along it keeps the value
    let tie = (0..sa)
        .filter(|j| !basis.contains(j))
        .any(|j| reduced(&tab, &basis, &c2, j).is_zero() && tab.iter().any(|r| gt0(&r[j])));
    Lp::Optimal(x, value, tie)
}

fn reduced(tab: &[Vec<Number>], basis: &[usize], c: &[Number], j: usize) -> Number {
    tab.iter()
        .zip(basis)
        .fold(c[j].clone(), |acc, (r, &b)| acc.sub(&c[b].mul(&r[j])))
}

fn pivot(tab: &mut [Vec<Number>], basis: &mut [usize], i: usize, j: usize) {
    let p = tab[i][j].clone();
    for v in tab[i].iter_mut() {
        *v = v.div(&p).unwrap();
    }
    let pr = tab[i].clone();
    for (r, row) in tab.iter_mut().enumerate() {
        if r == i || row[j].is_zero() {
            continue;
        }
        let f = row[j].clone();
        for (v, q) in row.iter_mut().zip(&pr) {
            *v = v.sub(&f.mul(q));
        }
    }
    basis[i] = j;
}

/// Minimize c · z over the columns below `cols` from a feasible basis.
/// Err(()) when unbounded.
fn simplex(
    tab: &mut [Vec<Number>],
    basis: &mut [usize],
    c: &[Number],
    cols: usize,
) -> Result<(), ()> {
    let w = tab.first().map_or(0, |r| r.len() - 1);
    loop {
        let Some(j) = (0..cols).find(|&j| !basis.contains(&j) && lt0(&reduced(tab, basis, c, j)))
        else {
            return Ok(());
        };
        let mut best: Option<(usize, Number)> = None;
        for (i, r) in tab.iter().enumerate() {
            if !gt0(&r[j]) {
                continue;
            }
            let ratio = r[w].div(&r[j]).unwrap();
            let better = match &best {
                None => true,
                Some((bi, br)) => match ratio.cmp_value(br) {
                    Ordering::Less => true,
                    Ordering::Equal => basis[i] < basis[*bi],
                    Ordering::Greater => false,
                },
            };
            if better {
                best = Some((i, ratio));
            }
        }
        let Some((i, _)) = best else { return Err(()) };
        pivot(tab, basis, i, j);
    }
}

/// Whether the symmetric matrix h is positive semidefinite (exact elimination)
pub fn psd(h: &[Vec<Number>]) -> bool {
    let mut a = h.to_vec();
    let n = a.len();
    for k in 0..n {
        let p = a[k][k].clone();
        if lt0(&p) {
            return false;
        }
        if p.is_zero() {
            if (k + 1..n).any(|j| !a[k][j].is_zero()) {
                return false;
            }
            continue;
        }
        for i in k + 1..n {
            let f = a[i][k].div(&p).unwrap();
            for j in k..n {
                let v = a[i][j].sub(&f.mul(&a[k][j]));
                a[i][j] = v;
            }
        }
    }
    true
}

/// Some solution of a x = b (free unknowns 0), or None when inconsistent
fn solve_any(mut a: Vec<Vec<Number>>, mut b: Vec<Number>) -> Option<Vec<Number>> {
    let (m, n) = (a.len(), a.first().map_or(0, |r| r.len()));
    let mut piv = vec![];
    let mut r = 0;
    for c in 0..n {
        let Some(p) = (r..m).find(|&i| !a[i][c].is_zero()) else {
            continue;
        };
        a.swap(r, p);
        b.swap(r, p);
        let d = a[r][c].clone();
        for v in a[r].iter_mut() {
            *v = v.div(&d).unwrap();
        }
        b[r] = b[r].div(&d).unwrap();
        for i in 0..m {
            if i != r && !a[i][c].is_zero() {
                let f = a[i][c].clone();
                for j in 0..n {
                    let v = a[i][j].sub(&f.mul(&a[r][j]));
                    a[i][j] = v;
                }
                let v = b[i].sub(&f.mul(&b[r]));
                b[i] = v;
            }
        }
        piv.push(c);
        r += 1;
        if r == m {
            break;
        }
    }
    if (r..m).any(|i| !b[i].is_zero()) {
        return None;
    }
    let mut x = vec![z(); n];
    for (i, &c) in piv.iter().enumerate() {
        x[c] = b[i].clone();
    }
    Some(x)
}

#[derive(Debug)]
pub enum Qp {
    Optimal(Vec<Number>, Number),
    Infeasible,
    Unbounded,
    /// too many constraints to try every active set
    TooLarge,
    /// no point meets the optimality conditions (f has no minimum)
    NoMinimum,
}

pub struct QpInfo {
    pub convex: bool,
    /// the answer is the global minimum (false: f is not convex and the
    /// region is unbounded, so only the best KKT point is known)
    pub proven: bool,
    /// indices of the inequalities that hold with equality at the answer
    pub active: Vec<usize>,
}

/// Minimize ½ xᵀ H x + c · x subject to the constraints
pub fn qp(h: &[Vec<Number>], c: &[Number], cons: &[Lin]) -> (Qp, QpInfo) {
    let n = c.len();
    let mut info = QpInfo {
        convex: psd(h),
        proven: true,
        active: vec![],
    };
    if let Lp::Infeasible = lp(&vec![z(); n], cons) {
        return (Qp::Infeasible, info);
    }
    let one = Number::one();
    let box_d = |extra: &mut Vec<Lin>| {
        for j in 0..n {
            let mut e = vec![z(); n];
            e[j] = one.clone();
            extra.push(Lin {
                a: e.clone(),
                b: one.clone(),
                eq: false,
            });
            extra.push(Lin {
                a: e.iter().map(|v| v.neg()).collect(),
                b: one.clone(),
                eq: false,
            });
        }
    };
    if info.convex {
        // unbounded iff some direction d of the region has H d = 0 and c · d < 0
        let mut dc: Vec<Lin> = cons
            .iter()
            .map(|k| Lin {
                a: k.a.clone(),
                b: z(),
                eq: k.eq,
            })
            .collect();
        for r in h {
            dc.push(Lin {
                a: r.clone(),
                b: z(),
                eq: true,
            });
        }
        box_d(&mut dc);
        if let Lp::Optimal(_, v, _) = lp(c, &dc) {
            if lt0(&v) {
                return (Qp::Unbounded, info);
            }
        }
    } else {
        // the region is bounded when every coordinate is
        for j in 0..n {
            for s in [1, -1] {
                let mut e = vec![z(); n];
                e[j] = Number::int(s);
                if let Lp::Unbounded = lp(&e, cons) {
                    info.proven = false;
                }
            }
        }
    }
    let eqs: Vec<&Lin> = cons.iter().filter(|k| k.eq).collect();
    let ineq: Vec<(usize, &Lin)> = cons.iter().enumerate().filter(|(_, k)| !k.eq).collect();
    let m = ineq.len();
    let kmax = n.min(m);
    let count: f64 = (0..=kmax).map(|k| binom(m, k)).sum();
    if count > 100_000.0 {
        return (Qp::TooLarge, info);
    }
    let f = |x: &[Number]| -> Number {
        let hx: Vec<Number> = h.iter().map(|r| dot(r, x)).collect();
        dot(x, &hx).div(Number::int(2)).unwrap().add(&dot(c, x))
    };
    let mut best: Option<(Vec<Number>, Number)> = None;
    let mut subset: Vec<usize> = vec![];
    'sizes: for k in 0..=kmax {
        let mut combos = vec![];
        choose(m, k, 0, &mut subset, &mut combos);
        for s in combos {
            let rows: Vec<&Lin> = eqs
                .iter()
                .copied()
                .chain(s.iter().map(|&i| ineq[i].1))
                .collect();
            let r = rows.len();
            let dim = n + r;
            let mut a = vec![vec![z(); dim]; dim];
            let mut b = vec![z(); dim];
            for i in 0..n {
                for j in 0..n {
                    a[i][j] = h[i][j].clone();
                }
                for (l, row) in rows.iter().enumerate() {
                    a[i][n + l] = row.a[i].clone();
                }
                b[i] = c[i].neg();
            }
            for (l, row) in rows.iter().enumerate() {
                for j in 0..n {
                    a[n + l][j] = row.a[j].clone();
                }
                b[n + l] = row.b.clone();
            }
            let Some(sol) = solve_any(a, b) else { continue };
            let x = &sol[..n];
            if s.iter()
                .enumerate()
                .any(|(l, _)| lt0(&sol[n + eqs.len() + l]))
            {
                continue;
            }
            if ineq.iter().any(|(_, k)| gt0(&dot(&k.a, x).sub(&k.b))) {
                continue;
            }
            let v = f(x);
            if best.as_ref().is_none_or(|(_, bv)| lt0(&v.sub(bv))) {
                best = Some((x.to_vec(), v));
                if info.convex {
                    break 'sizes; // a KKT point of a convex problem is the minimum
                }
            }
        }
    }
    match best {
        Some((x, v)) => {
            info.active = ineq
                .iter()
                .filter(|(_, k)| dot(&k.a, &x).sub(&k.b).is_zero())
                .map(|(i, _)| *i)
                .collect();
            (Qp::Optimal(x, v), info)
        }
        None => (Qp::NoMinimum, info),
    }
}

fn binom(m: usize, k: usize) -> f64 {
    (0..k).fold(1.0, |acc, i| acc * (m - i) as f64 / (i + 1) as f64)
}

fn choose(m: usize, k: usize, from: usize, cur: &mut Vec<usize>, out: &mut Vec<Vec<usize>>) {
    if cur.len() == k {
        out.push(cur.clone());
        return;
    }
    for i in from..m {
        cur.push(i);
        choose(m, k, i + 1, cur, out);
        cur.pop();
    }
}

/// A smooth function with its gradient, compiled
pub struct Smooth {
    pub f: Code,
    pub grad: Vec<Code>,
    /// second derivatives, for the final Newton polish
    pub hess: Vec<Vec<Code>>,
}

impl Smooth {
    fn val(&self, x: &[f64]) -> f64 {
        run(&self.f, x)
    }
    fn g(&self, x: &[f64]) -> Vec<f64> {
        self.grad.iter().map(|c| run(c, x)).collect()
    }
    fn h(&self, x: &[f64]) -> Vec<Vec<f64>> {
        self.hess
            .iter()
            .map(|r| r.iter().map(|c| run(c, x)).collect())
            .collect()
    }
}

pub struct Nlp {
    pub f: Smooth,
    /// g(x) <= 0
    pub ineq: Vec<Smooth>,
    /// h(x) == 0
    pub eq: Vec<Smooth>,
}

pub struct NlpResult {
    pub x: Vec<f64>,
    pub value: f64,
    /// the largest constraint violation at x
    pub violation: f64,
    pub outer: usize,
}

impl Nlp {
    pub fn violation(&self, x: &[f64]) -> f64 {
        let a = self
            .ineq
            .iter()
            .map(|g| g.val(x).max(0.0))
            .fold(0.0, f64::max);
        let b = self.eq.iter().map(|h| h.val(x).abs()).fold(0.0, f64::max);
        a.max(b)
    }

    /// Augmented Lagrangian: minimize f + penalty terms with BFGS, update the
    /// multipliers, and raise the penalty until the constraints hold.
    pub fn solve(&self, start: &[f64]) -> Result<NlpResult, String> {
        let mut x = start.to_vec();
        if !self.f.val(&x).is_finite() {
            return Err("f has no real value at the starting point; give another start".into());
        }
        let mut lam = vec![0.0; self.eq.len()];
        let mut mu = vec![0.0; self.ineq.len()];
        let mut rho = 10.0;
        let mut prev = self.violation(&x);
        let mut outer = 0;
        let mut kicks = 0;
        let mut seed: u64 = 0x2545_f491_4f6c_dd1d;
        for k in 0..60 {
            outer = k + 1;
            let l = |y: &[f64]| -> (f64, Vec<f64>) {
                let mut v = self.f.val(y);
                let mut g = self.f.g(y);
                for (h, lk) in self.eq.iter().zip(&lam) {
                    let hv = h.val(y);
                    v += lk * hv + rho / 2.0 * hv * hv;
                    for (gi, d) in g.iter_mut().zip(h.g(y)) {
                        *gi += (lk + rho * hv) * d;
                    }
                }
                for (c, mk) in self.ineq.iter().zip(&mu) {
                    let s = (mk + rho * c.val(y)).max(0.0);
                    v += (s * s - mk * mk) / (2.0 * rho);
                    if s > 0.0 {
                        for (gi, d) in g.iter_mut().zip(c.g(y)) {
                            *gi += s * d;
                        }
                    }
                }
                (v, g)
            };
            let xn = bfgs(&l, &x)?;
            let step = xn
                .iter()
                .zip(&x)
                .map(|(a, b)| (a - b).abs())
                .fold(0.0, f64::max);
            x = xn;
            for (h, lk) in self.eq.iter().zip(lam.iter_mut()) {
                *lk += rho * h.val(&x);
            }
            for (c, mk) in self.ineq.iter().zip(mu.iter_mut()) {
                *mk = (*mk + rho * c.val(&x)).max(0.0);
            }
            let viol = self.violation(&x);
            let scale = 1.0 + x.iter().map(|v| v.abs()).fold(0.0, f64::max);
            if viol < 1e-10 * scale && step < 1e-9 * scale {
                break;
            }
            if step < 1e-9 * scale && viol > 1e-6 * scale && kicks < 5 {
                // stuck where the penalty has no slope (a saddle such as the
                // origin for x*y >= 1): nudge the point and go on
                kicks += 1;
                for v in x.iter_mut() {
                    seed = seed
                        .wrapping_mul(6364136223846793005)
                        .wrapping_add(1442695040888963407);
                    *v += 1e-2 * scale * (((seed >> 11) as f64 / (1u64 << 53) as f64) - 0.5);
                }
            }
            if viol > 0.25 * prev {
                rho = (rho * 10.0).min(1e12);
            }
            prev = viol;
        }
        let x = self.polish(&x, &lam, &mu).unwrap_or(x);
        Ok(NlpResult {
            value: self.f.val(&x),
            violation: self.violation(&x),
            x,
            outer,
        })
    }

    /// Newton's method on the optimality (KKT) equations of the constraints
    /// that are active at x: grad f + sum of multipliers times their gradients
    /// = 0, and the active constraints = 0. Sharpens the penalty search's
    /// answer to full precision; None when it does not converge to a valid point.
    fn polish(&self, x0: &[f64], lam: &[f64], mu: &[f64]) -> Option<Vec<f64>> {
        let n = x0.len();
        let scale = 1.0 + x0.iter().map(|v| v.abs()).fold(0.0, f64::max);
        let act: Vec<(&Smooth, f64, bool)> = self
            .eq
            .iter()
            .zip(lam)
            .map(|(h, l)| (h, *l, true))
            .chain(
                self.ineq
                    .iter()
                    .zip(mu)
                    .filter(|(g, m)| **m > 0.0 && g.val(x0).abs() < 1e-5 * scale)
                    .map(|(g, m)| (g, *m, false)),
            )
            .collect();
        if act.len() > n {
            return None;
        }
        let k = act.len();
        let mut z: Vec<f64> = x0.iter().cloned().chain(act.iter().map(|a| a.1)).collect();
        let resid = |z: &[f64]| -> Vec<f64> {
            let x = &z[..n];
            let mut r = self.f.g(x);
            for (j, (c, _, _)) in act.iter().enumerate() {
                for (ri, d) in r.iter_mut().zip(c.g(x)) {
                    *ri += z[n + j] * d;
                }
            }
            r.extend(act.iter().map(|(c, _, _)| c.val(x)));
            r
        };
        let norm = |v: &[f64]| v.iter().map(|t| t * t).sum::<f64>().sqrt();
        let r0 = norm(&resid(&z));
        let mut r = r0;
        for _ in 0..30 {
            if r <= 1e-15 * scale {
                break;
            }
            let x = z[..n].to_vec();
            let mut m = vec![vec![0.0; n + k]; n + k];
            let hf = self.f.h(&x);
            for i in 0..n {
                for j in 0..n {
                    m[i][j] = hf[i][j];
                }
            }
            for (l, (c, _, _)) in act.iter().enumerate() {
                let hc = c.h(&x);
                let gc = c.g(&x);
                for i in 0..n {
                    for j in 0..n {
                        m[i][j] += z[n + l] * hc[i][j];
                    }
                    m[i][n + l] = gc[i];
                    m[n + l][i] = gc[i];
                }
            }
            let piv = crate::stiff::lu(&mut m)?;
            let rv = resid(&z);
            let dz = crate::stiff::lu_solve(&m, &piv, &rv);
            let zn: Vec<f64> = z.iter().zip(&dz).map(|(a, b)| a - b).collect();
            let rn = norm(&resid(&zn));
            if !(rn < r) {
                break;
            }
            z = zn;
            r = rn;
        }
        let x = z[..n].to_vec();
        let ok = r < r0
            && act
                .iter()
                .enumerate()
                .all(|(j, (_, _, eq))| *eq || z[n + j] >= 0.0)
            && self.ineq.iter().all(|g| g.val(&x) <= 1e-12 * scale)
            && self.f.val(&x).is_finite()
            && x.iter().zip(x0).all(|(a, b)| (a - b).abs() <= 1e-3 * scale);
        ok.then_some(x)
    }
}

/// BFGS with a backtracking line search on a function that returns its value and gradient
fn bfgs(f: &dyn Fn(&[f64]) -> (f64, Vec<f64>), x0: &[f64]) -> Result<Vec<f64>, String> {
    let n = x0.len();
    let mut x = x0.to_vec();
    let (mut fx, mut g) = f(&x);
    if !fx.is_finite() {
        return Err(
            "the search reached a point where f has no real value; give another start".into(),
        );
    }
    let mut hinv: Vec<Vec<f64>> = (0..n)
        .map(|i| (0..n).map(|j| if i == j { 1.0 } else { 0.0 }).collect())
        .collect();
    for _ in 0..2000 {
        let gn = g.iter().map(|v| v * v).sum::<f64>().sqrt();
        if gn <= 1e-12 * (1.0 + fx.abs()) {
            break;
        }
        let mut p: Vec<f64> = (0..n)
            .map(|i| -(0..n).map(|j| hinv[i][j] * g[j]).sum::<f64>())
            .collect();
        let mut slope: f64 = p.iter().zip(&g).map(|(a, b)| a * b).sum();
        if slope >= 0.0 {
            // not a descent direction: restart from steepest descent
            for (i, row) in hinv.iter_mut().enumerate() {
                for (j, v) in row.iter_mut().enumerate() {
                    *v = if i == j { 1.0 } else { 0.0 };
                }
            }
            p = g.iter().map(|v| -v).collect();
            slope = -gn * gn;
        }
        let mut t = 1.0;
        let (mut xn, mut fnew, mut gnew);
        loop {
            xn = x.iter().zip(&p).map(|(a, b)| a + t * b).collect::<Vec<_>>();
            (fnew, gnew) = f(&xn);
            if fnew.is_finite() && fnew <= fx + 1e-4 * t * slope {
                break;
            }
            t /= 2.0;
            if t < 1e-20 {
                return Ok(x);
            }
        }
        let s: Vec<f64> = xn.iter().zip(&x).map(|(a, b)| a - b).collect();
        let y: Vec<f64> = gnew.iter().zip(&g).map(|(a, b)| a - b).collect();
        let sy: f64 = s.iter().zip(&y).map(|(a, b)| a * b).sum();
        let done = s
            .iter()
            .zip(&x)
            .all(|(d, v)| d.abs() <= 1e-15 * (1.0 + v.abs()));
        x = xn;
        fx = fnew;
        g = gnew;
        if done {
            break;
        }
        if sy > 1e-300 {
            let hy: Vec<f64> = (0..n)
                .map(|i| (0..n).map(|j| hinv[i][j] * y[j]).sum())
                .collect();
            let yhy: f64 = y.iter().zip(&hy).map(|(a, b)| a * b).sum();
            for i in 0..n {
                for j in 0..n {
                    hinv[i][j] +=
                        ((sy + yhy) * s[i] * s[j]) / (sy * sy) - (hy[i] * s[j] + s[i] * hy[j]) / sy;
                }
            }
        }
    }
    Ok(x)
}

#[cfg(test)]
mod tests {
    use super::*;
    fn ns(v: &[i128]) -> Vec<Number> {
        v.iter().map(|k| Number::int(*k)).collect()
    }
    fn le(a: &[i128], b: i128) -> Lin {
        Lin {
            a: ns(a),
            b: Number::int(b),
            eq: false,
        }
    }

    #[test]
    fn small_lp() {
        // max 3x + 2y with x + y <= 4, x + 3y <= 6, x, y >= 0  ->  (4, 0), 12
        let cons = vec![
            le(&[1, 1], 4),
            le(&[1, 3], 6),
            le(&[-1, 0], 0),
            le(&[0, -1], 0),
        ];
        match lp(&ns(&[-3, -2]), &cons) {
            Lp::Optimal(x, v, _) => {
                assert_eq!(x, ns(&[4, 0]));
                assert_eq!(v, Number::int(-12));
            }
            other => panic!("{:?}", other),
        }
        assert!(matches!(
            lp(&ns(&[-1, 0]), &[le(&[0, 1], 1)]),
            Lp::Unbounded
        ));
        assert!(matches!(
            lp(&ns(&[1, 0]), &[le(&[1, 0], -1), le(&[-1, 0], -1)]),
            Lp::Infeasible
        ));
    }

    #[test]
    fn small_qp() {
        // (x-2)^2 + (y-2)^2 with x + y <= 2: (1, 1)
        let h = vec![ns(&[2, 0]), ns(&[0, 2])];
        let (r, info) = qp(&h, &ns(&[-4, -4]), &[le(&[1, 1], 2)]);
        assert!(info.convex);
        match r {
            Qp::Optimal(x, _) => assert_eq!(x, ns(&[1, 1])),
            other => panic!("{:?}", other),
        }
    }
}
