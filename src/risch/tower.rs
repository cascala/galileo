//! The tower of monomials: constants (letters, pi, log 2, ...), then x, then
//! exponentials and logarithms, each with its derivative. Also the tools that
//! ask whether a sum of logarithms already lies in the tower.

use super::field::*;
use crate::expr::Expr;
use crate::num::Number;
use std::cell::Cell;

#[derive(Clone, Debug)]
pub enum Kind {
    /// a constant treated as transcendental (a letter, pi, log(2), ...)
    Param,
    /// the integration variable
    X,
    /// t = exp(u), Dt = Du t
    Exp(F),
    /// t = log(v), Dt = Dv / v
    Log(F),
}

#[derive(Clone, Debug)]
pub struct Level {
    pub kind: Kind,
    /// Dt as a polynomial in t
    pub dt: P,
    pub expr: Expr,
}

/// the answer could not be decided (out of scope or out of budget)
#[derive(Debug, Clone, Copy)]
pub struct Unk;

/// Ok(Some) found, Ok(None) proved impossible, Err undecided
pub type R3<T> = Result<Option<T>, Unk>;

/// an antiderivative g + sum of c log(w), the c constants
#[derive(Clone, Debug)]
pub struct Anti {
    pub g: F,
    pub logs: Vec<(F, F)>,
}

impl Anti {
    pub fn zero() -> Anti {
        Anti {
            g: F::zero(),
            logs: vec![],
        }
    }
    pub fn plus(mut self, o: Anti) -> Anti {
        self.g = add(&self.g, &o.g);
        self.logs.extend(o.logs);
        self
    }
}

pub struct Tower {
    pub lv: Vec<Level>,
    /// the level of x; levels below it are constants
    pub x: usize,
    steps: Cell<usize>,
}

const BUDGET: usize = 400_000;

impl Default for Tower {
    fn default() -> Tower {
        Tower::new()
    }
}

impl Tower {
    pub fn new() -> Tower {
        Tower {
            lv: vec![],
            x: usize::MAX,
            steps: Cell::new(0),
        }
    }

    pub fn push(&mut self, kind: Kind, dt: P, expr: Expr) -> usize {
        if let Kind::X = kind {
            self.x = self.lv.len();
        }
        self.lv.push(Level { kind, dt, expr });
        self.lv.len() - 1
    }

    pub fn tick(&self, n: usize) -> Result<(), Unk> {
        let s = self.steps.get() + n;
        self.steps.set(s);
        if s > BUDGET { Err(Unk) } else { Ok(()) }
    }

    pub fn is_const(&self, a: &F) -> bool {
        a.level().is_none_or(|l| l < self.x)
    }

    /// the derivation
    pub fn d(&self, a: &F) -> F {
        match a {
            F::C(_) => F::zero(),
            F::R(r) => {
                if r.lv < self.x {
                    return F::zero();
                }
                let dn = self.dp(&r.n, r.lv);
                if r.d.len() == 1 {
                    return F::from_poly(&dn, r.lv);
                }
                let dd = self.dp(&r.d, r.lv);
                frac(
                    psub(&pmul(&dn, &r.d), &pmul(&r.n, &dd)),
                    pmul(&r.d, &r.d),
                    r.lv,
                )
            }
        }
    }

    /// the derivation of a polynomial in the variable of level lv
    pub fn dp(&self, p: &[F], lv: usize) -> P {
        if lv < self.x {
            return trim(p.iter().map(|c| self.d(c)).collect());
        }
        let a: P = trim(p.iter().map(|c| self.d(c)).collect());
        padd(&a, &pmul(&pdiff(p), &self.lv[lv].dt))
    }

    pub fn exp_arg(&self, lv: usize) -> Option<&F> {
        match &self.lv[lv].kind {
            Kind::Exp(u) => Some(u),
            _ => None,
        }
    }

    /// numbers for each level, for probes
    pub fn probe(&self, k: usize) -> Vec<C> {
        (0..self.lv.len())
            .map(|i| {
                let a = 0.37 + 0.131 * ((i * 7 + k * 13) % 17) as f64 + 0.011 * k as f64;
                let b = 0.23 + 0.093 * ((i * 5 + k * 11) % 13) as f64 - 0.007 * i as f64;
                C::new(a, b)
            })
            .collect()
    }

    /// rational numbers k with target = sum k_j cols_j exactly; Ok(None) when there are none
    pub fn relation(&self, target: &F, cols: &[F]) -> R3<Vec<Number>> {
        if cols.is_empty() {
            return Ok(if target.is_zero() { Some(vec![]) } else { None });
        }
        let n = cols.len();
        let m = n + 4;
        // real equations (real and imaginary parts), so that k is found over the reals
        let mut a: Vec<Vec<f64>> = vec![];
        let mut b: Vec<f64> = vec![];
        for r in 0..m {
            let v = self.probe(r + 3);
            let row: Vec<C> = cols.iter().map(|c| ceval(c, &v)).collect();
            let t = ceval(target, &v);
            if row.iter().any(|c| !c.finite()) || !t.finite() {
                return Err(Unk);
            }
            a.push(row.iter().map(|c| c.re).collect());
            b.push(t.re);
            a.push(row.iter().map(|c| c.im).collect());
            b.push(t.im);
        }
        let mut mm = vec![vec![0.0f64; n + 1]; n];
        for i in 0..n {
            for j in 0..n {
                mm[i][j] = a.iter().map(|row| row[i] * row[j]).sum();
            }
            mm[i][n] = a.iter().zip(&b).map(|(row, bb)| row[i] * bb).sum();
        }
        let scale = mm
            .iter()
            .map(|r| r[..n].iter().map(|c| c.abs()).fold(0.0, f64::max))
            .fold(0.0, f64::max);
        for c in 0..n {
            let p = (c..n)
                .max_by(|&i, &j| mm[i][c].abs().partial_cmp(&mm[j][c].abs()).unwrap())
                .unwrap();
            if mm[p][c].abs() <= 1e-11 * scale.max(1e-300) {
                // the columns are dependent: the tower is not what it should be
                return Err(Unk);
            }
            mm.swap(c, p);
            for i in 0..n {
                if i != c {
                    let f = mm[i][c] / mm[c][c];
                    for j in c..=n {
                        let t = mm[c][j];
                        mm[i][j] -= f * t;
                    }
                }
            }
        }
        let mut ks = vec![];
        for (i, row) in mm.iter().enumerate() {
            let k = row[n] / row[i];
            match rationalize(k) {
                Some(q) => ks.push(q),
                None => return Ok(None),
            }
        }
        // exact check
        let mut s = target.clone();
        for (k, c) in ks.iter().zip(cols) {
            s = sub(&s, &mul(&F::C(G::rat(k.clone())), c));
        }
        Ok(if s.is_zero() { Some(ks) } else { None })
    }

    /// levels below `top` (inclusive) that are logarithms or exponentials
    pub fn monomials(&self, top: usize) -> (Vec<usize>, Vec<usize>) {
        let (mut logs, mut exps) = (vec![], vec![]);
        for l in self.x + 1..=top.min(self.lv.len() - 1) {
            match self.lv[l].kind {
                Kind::Log(_) => logs.push(l),
                Kind::Exp(_) => exps.push(l),
                _ => {}
            }
        }
        (logs, exps)
    }

    /// monic polynomial factors (level, poly, exponent) of w, and its constant content
    fn split(&self, w: &F, k: i64, out: &mut Vec<(usize, P, i64)>, cst: &mut F) {
        match w.level() {
            Some(l) if l >= self.x => {
                let (n, d) = w.frac(l);
                let c = lc(&n);
                let nm = monic(&n);
                if deg(&nm) >= 1 {
                    out.push((l, nm, k));
                }
                if deg(&d) >= 1 {
                    out.push((l, d, -k));
                }
                self.split(&c, k, out, cst);
            }
            _ => *cst = mul(cst, &powi(w, k)),
        }
    }

    /// a gcd-free basis of the polynomial factors of the ws (with t for each
    /// exponential level), and each w's exponents over it
    pub fn basis(&self, ws: &[F]) -> (Vec<(usize, P)>, Vec<Vec<i64>>) {
        let mut facs = vec![];
        for w in ws {
            let mut out = vec![];
            let mut c = F::one();
            self.split(w, 1, &mut out, &mut c);
            facs.push(out);
        }
        let mut basis: Vec<(usize, P)> = vec![];
        let mut todo: Vec<(usize, P)> = vec![];
        for l in self.x + 1..self.lv.len() {
            if let Kind::Exp(_) = self.lv[l].kind {
                todo.push((l, vec![F::zero(), F::one()]));
            }
        }
        for f in &facs {
            for (l, p, _) in f {
                todo.push((*l, p.clone()));
            }
        }
        while let Some((l, q)) = todo.pop() {
            if deg(&q) <= 0 {
                continue;
            }
            let mut hit = None;
            for (i, (bl, b)) in basis.iter().enumerate() {
                if *bl != l {
                    continue;
                }
                let g = pgcd(&q, b);
                if deg(&g) >= 1 {
                    hit = Some((i, g));
                    break;
                }
            }
            match hit {
                None => basis.push((l, q)),
                Some((i, g)) => {
                    let (_, b) = basis.remove(i);
                    if g == b && g == q {
                        basis.push((l, g));
                        continue;
                    }
                    todo.push((l, pquo(&b, &g)));
                    todo.push((l, pquo(&q, &g)));
                    todo.push((l, g));
                }
            }
        }
        let exps = facs
            .iter()
            .map(|f| {
                let mut e = vec![0i64; basis.len()];
                for (l, p, k) in f {
                    let mut p = p.clone();
                    for (i, (bl, b)) in basis.iter().enumerate() {
                        if bl != l {
                            continue;
                        }
                        loop {
                            if deg(&p) < deg(b) {
                                break;
                            }
                            let (q, r) = pdivrem(&p, b);
                            if !r.is_empty() {
                                break;
                            }
                            p = q;
                            e[i] += k;
                        }
                    }
                }
                e
            })
            .collect();
        (basis, exps)
    }

    /// sum of c log(w) as an element of the tower up to level `top`, up to a
    /// constant; the coefficient of the log level `sep` is returned apart
    pub fn logs_in_field(&self, logs: &[(F, F)], top: usize, sep: Option<usize>) -> R3<(F, F)> {
        Ok(self.logs_coeffs(logs, top, sep)?.map(|(e, c, _)| (e, c)))
    }

    /// as logs_in_field, with the coefficient of each log level as well
    #[allow(clippy::type_complexity)]
    pub fn logs_coeffs(
        &self,
        logs: &[(F, F)],
        top: usize,
        sep: Option<usize>,
    ) -> R3<(F, F, Vec<(usize, F)>)> {
        self.tick(1)?;
        if logs.is_empty() {
            return Ok(Some((F::zero(), F::zero(), vec![])));
        }
        let (lmons, emons) = self.monomials(top);
        let mut ws: Vec<F> = logs.iter().map(|(_, w)| w.clone()).collect();
        for &m in &lmons {
            if let Kind::Log(v) = &self.lv[m].kind {
                ws.push(v.clone());
            }
        }
        let (basis, exps) = self.basis(&ws);
        let nb = basis.len();
        let mut v = vec![F::zero(); nb];
        for (i, (c, _)) in logs.iter().enumerate() {
            for j in 0..nb {
                if exps[i][j] != 0 {
                    v[j] = add(&v[j], &mul(c, &F::int(exps[i][j] as i128)));
                }
            }
        }
        let mut gens: Vec<Vec<i64>> = vec![];
        for (k, _) in lmons.iter().enumerate() {
            gens.push(exps[logs.len() + k].clone());
        }
        for &e in &emons {
            let mut u = vec![0i64; nb];
            let idx = basis
                .iter()
                .position(|(l, p)| *l == e && *p == vec![F::zero(), F::one()])
                .ok_or(Unk)?;
            u[idx] = 1;
            gens.push(u);
        }
        let Some(k) = span_solve(&v, &gens) else {
            return Ok(None);
        };
        let mut elem = F::zero();
        let mut csep = F::zero();
        for (j, &m) in lmons.iter().enumerate() {
            if Some(m) == sep {
                csep = k[j].clone();
            } else {
                elem = add(&elem, &mul(&k[j], &F::var(m)));
            }
        }
        for (j, &e) in emons.iter().enumerate() {
            let u = self.exp_arg(e).unwrap();
            elem = add(&elem, &mul(&k[lmons.len() + j], u));
        }
        let ks = lmons
            .iter()
            .enumerate()
            .map(|(j, &m)| (m, k[j].clone()))
            .collect();
        Ok(Some((elem, csep, ks)))
    }

    /// z in the tower up to `top` and an integer m with b = m Du_eta + Dz/z
    /// (m = 0 without eta); Ok(None) when there are none
    pub fn log_deriv(&self, b: &F, top: usize, eta: Option<usize>) -> R3<(F, i64)> {
        self.tick(1)?;
        let Some(anti) = self.integrate(b)? else {
            return Ok(None);
        };
        let (lmons, emons) = self.monomials(top);
        let mut cols: Vec<F> = vec![];
        for &m in &lmons {
            cols.push(self.d(&F::var(m)));
        }
        for &e in &emons {
            cols.push(self.d(self.exp_arg(e).unwrap()));
        }
        if let Some(e) = eta {
            cols.push(self.d(self.exp_arg(e).ok_or(Unk)?));
        }
        let Some(k) = self.relation(&self.d(&anti.g), &cols)? else {
            return Ok(None);
        };
        let m = if eta.is_some() {
            let km = k.last().unwrap();
            if !km.is_integer() {
                return Ok(None);
            }
            km.as_int().ok_or(Unk)? as i64
        } else {
            0
        };
        let mut ws: Vec<F> = anti.logs.iter().map(|(_, w)| w.clone()).collect();
        for &l in &lmons {
            if let Kind::Log(v) = &self.lv[l].kind {
                ws.push(v.clone());
            }
        }
        let (basis, exps) = self.basis(&ws);
        let nb = basis.len();
        let mut v = vec![F::zero(); nb];
        for (i, (c, _)) in anti.logs.iter().enumerate() {
            for j in 0..nb {
                v[j] = add(&v[j], &mul(c, &F::int(exps[i][j] as i128)));
            }
        }
        for (j, _) in lmons.iter().enumerate() {
            let kj = F::C(G::rat(k[j].clone()));
            for i in 0..nb {
                v[i] = add(
                    &v[i],
                    &mul(&kj, &F::int(exps[anti.logs.len() + j][i] as i128)),
                );
            }
        }
        for (j, &e) in emons.iter().enumerate() {
            let idx = basis
                .iter()
                .position(|(l, p)| *l == e && *p == vec![F::zero(), F::one()])
                .ok_or(Unk)?;
            v[idx] = add(&v[idx], &F::C(G::rat(k[lmons.len() + j].clone())));
        }
        let mut z = F::one();
        for (i, (l, p)) in basis.iter().enumerate() {
            let Some(n) = v[i].as_g().and_then(|g| g.as_int()) else {
                return Ok(None);
            };
            if n != 0 {
                z = mul(&z, &powi(&F::from_poly(p, *l), n as i64));
            }
        }
        Ok(Some((z, m)))
    }
}

/// a float as a fraction with a small denominator
pub fn rationalize(v: f64) -> Option<Number> {
    if !v.is_finite() {
        return None;
    }
    let (mut h0, mut h1, mut k0, mut k1) = (0i128, 1i128, 1i128, 0i128);
    let mut x = v;
    for _ in 0..40 {
        let a = x.floor();
        if a.abs() > 1e15 {
            break;
        }
        let ai = a as i128;
        let h2 = ai * h1 + h0;
        let k2 = ai * k1 + k0;
        if k2 > 1_000_000 {
            break;
        }
        (h0, h1, k0, k1) = (h1, h2, k1, k2);
        if (v - h1 as f64 / k1 as f64).abs() <= 1e-9 * (1.0 + v.abs()) {
            return Number::rat(h1, k1);
        }
        let f = x - a;
        if f.abs() < 1e-300 {
            break;
        }
        x = 1.0 / f;
    }
    None
}

/// constants k with v = sum k_j gens_j, by elimination over the constants
pub fn span_solve(v: &[F], gens: &[Vec<i64>]) -> Option<Vec<F>> {
    let nr = v.len();
    let nc = gens.len();
    let mut m: Vec<Vec<F>> = (0..nr)
        .map(|i| {
            let mut r: Vec<F> = gens.iter().map(|g| F::int(g[i] as i128)).collect();
            r.push(v[i].clone());
            r
        })
        .collect();
    let mut piv = vec![];
    let mut row = 0;
    for c in 0..nc {
        let Some(p) = (row..nr).find(|&i| !m[i][c].is_zero()) else {
            continue;
        };
        m.swap(row, p);
        let pv = inv(&m[row][c]);
        for j in c..=nc {
            m[row][j] = mul(&m[row][j], &pv);
        }
        for i in 0..nr {
            if i != row && !m[i][c].is_zero() {
                let f = m[i][c].clone();
                for j in c..=nc {
                    let t = mul(&f, &m[row][j]);
                    m[i][j] = sub(&m[i][j], &t);
                }
            }
        }
        piv.push(c);
        row += 1;
    }
    if (row..nr).any(|i| !m[i][nc].is_zero()) {
        return None;
    }
    let mut k = vec![F::zero(); nc];
    for (r, &c) in piv.iter().enumerate() {
        k[c] = m[r][nc].clone();
    }
    Some(k)
}

/// complex roots of a polynomial with complex float coefficients (Durand-Kerner)
pub fn croots(p: &[C]) -> Vec<C> {
    let n = p.len() - 1;
    if n == 0 {
        return vec![];
    }
    let l = p[n];
    let q: Vec<C> = p.iter().map(|c| c.div(l)).collect();
    let mut z: Vec<C> = (0..n)
        .map(|k| {
            let a = 0.4 + 0.9 * (k as f64);
            let r = 1.0 + q.iter().map(|c| c.abs()).fold(0.0, f64::max);
            C::new(r * a.cos(), r * a.sin())
        })
        .collect();
    let ev = |x: C| {
        let mut s = C::new(0.0, 0.0);
        for c in q.iter().rev() {
            s = s.mul(x).add(*c);
        }
        s
    };
    for _ in 0..500 {
        let mut delta: f64 = 0.0;
        for i in 0..n {
            let mut den = C::new(1.0, 0.0);
            for j in 0..n {
                if i != j {
                    den = den.mul(z[i].sub(z[j]));
                }
            }
            let step = ev(z[i]).div(den);
            if step.finite() {
                z[i] = z[i].sub(step);
                delta = delta.max(step.abs());
            }
        }
        if delta < 1e-15 {
            break;
        }
    }
    z
}
