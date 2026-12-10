//! Numerical tools for control and signals: eigenvalues of real matrices
//! (balancing, Hessenberg form and the shifted QR algorithm), roots of
//! polynomials with decimal coefficients (eigenvalues of the companion
//! matrix, polished by Newton's method) and complex arithmetic helpers.

pub type C = (f64, f64);

pub fn cadd(a: C, b: C) -> C {
    (a.0 + b.0, a.1 + b.1)
}
pub fn csub(a: C, b: C) -> C {
    (a.0 - b.0, a.1 - b.1)
}
pub fn cmul(a: C, b: C) -> C {
    (a.0 * b.0 - a.1 * b.1, a.0 * b.1 + a.1 * b.0)
}
pub fn cdiv(a: C, b: C) -> C {
    let d = b.0 * b.0 + b.1 * b.1;
    ((a.0 * b.0 + a.1 * b.1) / d, (a.1 * b.0 - a.0 * b.1) / d)
}
pub fn cabs(a: C) -> f64 {
    a.0.hypot(a.1)
}

/// the value of the polynomial with real coefficients c (low to high) at z
pub fn horner(c: &[f64], z: C) -> C {
    c.iter()
        .rev()
        .fold((0.0, 0.0), |acc, &k| cadd(cmul(acc, z), (k, 0.0)))
}

/// the value of the polynomial with complex coefficients c (low to high) at z
pub fn chorner(c: &[C], z: C) -> C {
    c.iter()
        .rev()
        .fold((0.0, 0.0), |acc, &k| cadd(cmul(acc, z), k))
}

fn balance(a: &mut [Vec<f64>]) {
    let n = a.len();
    let radix = 2.0;
    let sqrdx = radix * radix;
    let mut done = false;
    let mut guard = 0;
    while !done && guard < 200 {
        guard += 1;
        done = true;
        for i in 0..n {
            let (mut r, mut c) = (0.0, 0.0);
            for j in 0..n {
                if j != i {
                    c += a[j][i].abs();
                    r += a[i][j].abs();
                }
            }
            if c != 0.0 && r != 0.0 {
                let mut g = r / radix;
                let mut f = 1.0;
                let s = c + r;
                while c < g {
                    f *= radix;
                    c *= sqrdx;
                }
                g = r * radix;
                while c > g {
                    f /= radix;
                    c /= sqrdx;
                }
                if (c + r) / f < 0.95 * s {
                    done = false;
                    let g = 1.0 / f;
                    for j in 0..n {
                        a[i][j] *= g;
                    }
                    for row in a.iter_mut() {
                        row[i] *= f;
                    }
                }
            }
        }
    }
}

/// reduce to upper Hessenberg form by elimination with pivoting
fn hessenberg(a: &mut [Vec<f64>]) {
    let n = a.len();
    for m in 1..n.saturating_sub(1) {
        let mut x = 0.0f64;
        let mut i = m;
        for j in m..n {
            if a[j][m - 1].abs() > x.abs() {
                x = a[j][m - 1];
                i = j;
            }
        }
        if i != m {
            for j in (m - 1)..n {
                let t = a[i][j];
                a[i][j] = a[m][j];
                a[m][j] = t;
            }
            for row in a.iter_mut() {
                row.swap(i, m);
            }
        }
        if x != 0.0 {
            for i in (m + 1)..n {
                let mut y = a[i][m - 1];
                if y != 0.0 {
                    y /= x;
                    a[i][m - 1] = y;
                    for j in m..n {
                        a[i][j] -= y * a[m][j];
                    }
                    for row in a.iter_mut() {
                        row[m] += y * row[i];
                    }
                }
            }
        }
    }
    for i in 0..n {
        for j in 0..i.saturating_sub(1) {
            a[i][j] = 0.0;
        }
    }
}

fn sign(a: f64, b: f64) -> f64 {
    if b >= 0.0 { a.abs() } else { -a.abs() }
}

/// eigenvalues of an upper Hessenberg matrix (shifted QR); None if it fails to converge
#[allow(unused_assignments)]
fn hqr(h: &[Vec<f64>]) -> Option<Vec<C>> {
    let n = h.len();
    // 1-based copy
    let mut a = vec![vec![0.0; n + 1]; n + 1];
    for i in 0..n {
        for j in 0..n {
            a[i + 1][j + 1] = h[i][j];
        }
    }
    let mut wr = vec![0.0; n + 1];
    let mut wi = vec![0.0; n + 1];
    let mut anorm = 0.0;
    for i in 1..=n {
        for j in i.saturating_sub(1).max(1)..=n {
            anorm += a[i][j].abs();
        }
    }
    let mut nn = n;
    let mut t = 0.0;
    let (mut p, mut q, mut r) = (0.0f64, 0.0f64, 0.0f64);
    while nn >= 1 {
        let mut its = 0;
        loop {
            let mut l = nn;
            while l >= 2 {
                let mut s = a[l - 1][l - 1].abs() + a[l][l].abs();
                if s == 0.0 {
                    s = anorm;
                }
                if a[l][l - 1].abs() <= f64::EPSILON * s {
                    a[l][l - 1] = 0.0;
                    break;
                }
                l -= 1;
            }
            let mut x = a[nn][nn];
            if l == nn {
                wr[nn] = x + t;
                wi[nn] = 0.0;
                nn -= 1;
            } else {
                let mut y = a[nn - 1][nn - 1];
                let mut w = a[nn][nn - 1] * a[nn - 1][nn];
                if l == nn - 1 {
                    p = 0.5 * (y - x);
                    q = p * p + w;
                    let mut z = q.abs().sqrt();
                    x += t;
                    if q >= 0.0 {
                        z = p + sign(z, p);
                        wr[nn - 1] = x + z;
                        wr[nn] = x + z;
                        if z != 0.0 {
                            wr[nn] = x - w / z;
                        }
                        wi[nn - 1] = 0.0;
                        wi[nn] = 0.0;
                    } else {
                        wr[nn - 1] = x + p;
                        wr[nn] = x + p;
                        wi[nn - 1] = -z;
                        wi[nn] = z;
                    }
                    nn -= 2;
                } else {
                    if its == 300 {
                        return None;
                    }
                    if its > 0 && its % 10 == 0 {
                        t += x;
                        for i in 1..=nn {
                            a[i][i] -= x;
                        }
                        let s = a[nn][nn - 1].abs() + a[nn - 1][nn - 2].abs();
                        x = 0.75 * s;
                        y = x;
                        w = -0.4375 * s * s;
                    }
                    its += 1;
                    let mut m = nn - 2;
                    loop {
                        let z = a[m][m];
                        r = x - z;
                        let s = y - z;
                        p = (r * s - w) / a[m + 1][m] + a[m][m + 1];
                        q = a[m + 1][m + 1] - z - r - s;
                        r = a[m + 2][m + 1];
                        let s = p.abs() + q.abs() + r.abs();
                        p /= s;
                        q /= s;
                        r /= s;
                        if m == l {
                            break;
                        }
                        let u = a[m][m - 1].abs() * (q.abs() + r.abs());
                        let v = p.abs() * (a[m - 1][m - 1].abs() + z.abs() + a[m + 1][m + 1].abs());
                        if u <= f64::EPSILON * v {
                            break;
                        }
                        m -= 1;
                    }
                    for i in (m + 2)..=nn {
                        a[i][i - 2] = 0.0;
                        if i != m + 2 {
                            a[i][i - 3] = 0.0;
                        }
                    }
                    let mut k = m;
                    while k < nn {
                        let mut xx = 0.0;
                        if k != m {
                            p = a[k][k - 1];
                            q = a[k + 1][k - 1];
                            r = 0.0;
                            if k != nn - 1 {
                                r = a[k + 2][k - 1];
                            }
                            xx = p.abs() + q.abs() + r.abs();
                            if xx != 0.0 {
                                p /= xx;
                                q /= xx;
                                r /= xx;
                            }
                        }
                        let s = sign((p * p + q * q + r * r).sqrt(), p);
                        if s != 0.0 {
                            if k == m {
                                if l != m {
                                    a[k][k - 1] = -a[k][k - 1];
                                }
                            } else {
                                a[k][k - 1] = -s * xx;
                            }
                            p += s;
                            let x = p / s;
                            let y = q / s;
                            let z = r / s;
                            q /= p;
                            r /= p;
                            for j in k..=nn {
                                let mut pp = a[k][j] + q * a[k + 1][j];
                                if k != nn - 1 {
                                    pp += r * a[k + 2][j];
                                    a[k + 2][j] -= pp * z;
                                }
                                a[k + 1][j] -= pp * y;
                                a[k][j] -= pp * x;
                            }
                            let mmin = if nn < k + 3 { nn } else { k + 3 };
                            for i in l..=mmin {
                                let mut pp = x * a[i][k] + y * a[i][k + 1];
                                if k != nn - 1 {
                                    pp += z * a[i][k + 2];
                                    a[i][k + 2] -= pp * r;
                                }
                                a[i][k + 1] -= pp * q;
                                a[i][k] -= pp;
                            }
                        }
                        k += 1;
                    }
                }
            }
            if nn < 2 || l + 1 >= nn {
                break;
            }
        }
    }
    Some((1..=n).map(|i| (wr[i], wi[i])).collect())
}

/// Eigenvalues of a real square matrix, sorted: real ones first by value, then
/// complex pairs by real part (negative imaginary part first).
pub fn eigvals(a: &[Vec<f64>]) -> Option<Vec<C>> {
    let n = a.len();
    if n == 0 {
        return Some(vec![]);
    }
    if a.iter().flatten().any(|x| !x.is_finite()) {
        return None;
    }
    let mut m = a.to_vec();
    balance(&mut m);
    hessenberg(&mut m);
    let mut ev = hqr(&m)?;
    let scale = a
        .iter()
        .flatten()
        .fold(0.0f64, |s, x| s.max(x.abs()))
        .max(1e-300);
    clean(&mut ev, scale);
    Some(ev)
}

/// set tiny imaginary parts to 0, average clusters (a repeated eigenvalue comes
/// out split by about the square root of the rounding error), and sort
pub fn clean(z: &mut Vec<C>, scale: f64) {
    for r in z.iter_mut() {
        if r.1.abs() < 1e-9 * (scale + cabs(*r)) {
            r.1 = 0.0;
        }
        if r.0.abs() < 1e-13 * scale {
            r.0 = 0.0;
        }
    }
    // clusters
    let n = z.len();
    let mut used = vec![false; n];
    let mut out = vec![];
    for i in 0..n {
        if used[i] {
            continue;
        }
        let mut group = vec![i];
        used[i] = true;
        for j in (i + 1)..n {
            if !used[j] && cabs(csub(z[i], z[j])) < 2e-5 * (scale.min(1.0) + cabs(z[i])) {
                used[j] = true;
                group.push(j);
            }
        }
        if group.len() > 1 {
            let k = group.len() as f64;
            let mean = group.iter().fold((0.0, 0.0), |s, &g| cadd(s, z[g]));
            let mut mean = (mean.0 / k, mean.1 / k);
            if mean.1.abs() < 1e-7 * (scale + cabs(mean)) {
                mean.1 = 0.0;
            }
            out.extend(std::iter::repeat_n(mean, group.len()));
        } else {
            out.push(z[i]);
        }
    }
    sort(&mut out);
    *z = out;
}

pub fn sort(z: &mut [C]) {
    z.sort_by(|a, b| {
        (a.1 != 0.0)
            .cmp(&(b.1 != 0.0))
            .then(a.0.total_cmp(&b.0))
            .then(a.1.total_cmp(&b.1))
    });
}

/// Roots of the polynomial with real coefficients c (low to high), with
/// multiplicity, sorted as `eigvals`. Leading zero coefficients are dropped.
pub fn roots(c: &[f64]) -> Option<Vec<C>> {
    let mut c: Vec<f64> = c.to_vec();
    while c.len() > 1 && *c.last().unwrap() == 0.0 {
        c.pop();
    }
    if c.iter().any(|x| !x.is_finite()) {
        return None;
    }
    let mut out = vec![];
    let zeros = c.iter().take_while(|&&x| x == 0.0).count();
    if zeros == c.len() {
        return None;
    }
    out.extend(std::iter::repeat_n((0.0, 0.0), zeros));
    let c = &c[zeros..];
    let n = c.len() - 1;
    if n == 0 {
        return Some(out);
    }
    let lead = c[n];
    // companion matrix
    let mut m = vec![vec![0.0; n]; n];
    for (j, v) in m[0].iter_mut().enumerate() {
        *v = -c[n - 1 - j] / lead;
    }
    for i in 1..n {
        m[i][i - 1] = 1.0;
    }
    balance(&mut m);
    let z = hqr(&m)?;
    let scale = z.iter().fold(0.0f64, |s, r| s.max(cabs(*r))).max(1e-300);
    let mut z = z;
    clean(&mut z, scale);
    // Newton polish on the original polynomial, for simple roots (a repeated root
    // is best as the mean of its cluster)
    let d: Vec<f64> = (1..=n).map(|k| k as f64 * c[k]).collect();
    let counts: Vec<usize> = z
        .iter()
        .map(|r| z.iter().filter(|q| *q == r).count())
        .collect();
    for (r, cnt) in z.iter_mut().zip(counts) {
        if cnt > 1 {
            continue;
        }
        let mut best = cabs(horner(c, *r));
        for _ in 0..8 {
            let f = horner(c, *r);
            let fp = horner(&d, *r);
            if cabs(fp) == 0.0 {
                break;
            }
            let nr = csub(*r, cdiv(f, fp));
            let nv = cabs(horner(c, nr));
            if nv < best {
                *r = nr;
                best = nv;
            } else {
                break;
            }
        }
    }
    for r in z.iter_mut() {
        if r.1.abs() < 1e-9 * (scale + cabs(*r)) {
            r.1 = 0.0;
        }
        if r.0.abs() < 1e-13 * scale {
            r.0 = 0.0;
        }
    }
    out.extend(z);
    sort(&mut out);
    Some(out)
}

/// x rounded to 12 significant digits (the rest is rounding noise)
pub fn round12(x: f64) -> f64 {
    if x == 0.0 || !x.is_finite() {
        return x;
    }
    format!("{:.11e}", x).parse().unwrap_or(x)
}

use crate::expr::{Const, Expr};

/// a complex number as an expression, at full precision (the display hides
/// float noise); a part below 1e-13 of the other is rounding noise and is 0
pub fn cexpr(r: C) -> Expr {
    let scale = r.0.abs().max(r.1.abs());
    let clean = |x: f64| if x.abs() < 1e-13 * scale { 0.0 } else { x };
    let (re, im) = (clean(r.0), clean(r.1));
    if im == 0.0 {
        Expr::float(re)
    } else if re == 0.0 {
        crate::build::mul2(Expr::float(im), Expr::Const(Const::I))
    } else {
        crate::build::add2(
            Expr::float(re),
            crate::build::mul2(Expr::float(im), Expr::Const(Const::I)),
        )
    }
}

/// a matrix of plain numbers with at least one decimal, as floats
pub fn decimal_matrix(m: &[Vec<Expr>]) -> Option<Vec<Vec<f64>>> {
    let mut any_float = false;
    let mut out = vec![];
    for row in m {
        let mut r = vec![];
        for e in row {
            let n = e.num()?;
            any_float |= !n.is_exact();
            let v = n.to_f64();
            if !v.is_finite() {
                return None;
            }
            r.push(v);
        }
        out.push(r);
    }
    any_float.then_some(out)
}

/// polynomial coefficients that are plain numbers, at least one a decimal
pub fn decimal_coeffs(c: &[Expr]) -> Option<Vec<f64>> {
    let m = decimal_matrix(&[c.to_vec()])?;
    Some(m.into_iter().next().unwrap())
}

/// coefficients of P(p + h) in powers of h (P low to high)
pub fn taylor_at(c: &[C], p: C) -> Vec<C> {
    let mut a = c.to_vec();
    let n = a.len();
    let mut out = vec![];
    for _ in 0..n {
        // synthetic division by (x - p): remainder is the next Taylor coefficient
        let mut carry = (0.0, 0.0);
        for k in (0..a.len()).rev() {
            let v = cadd(a[k], cmul(carry, p));
            a[k] = carry;
            carry = v;
        }
        out.push(carry);
        a.remove(0);
        if a.is_empty() {
            break;
        }
    }
    out
}

/// A term c t^(k-1) e^(p t)/(k-1)! of an inverse Laplace transform
#[derive(Clone, Debug)]
pub struct Mode {
    pub pole: C,
    pub k: usize,
    pub c: C,
}

/// distinct poles with multiplicities, from roots with repeats
pub fn group_roots(z: &[C]) -> Vec<(C, usize)> {
    let mut out: Vec<(C, usize)> = vec![];
    for r in z {
        match out.iter_mut().find(|(p, _)| p == r) {
            Some(e) => e.1 += 1,
            None => out.push((*r, 1)),
        }
    }
    out
}

/// The inverse Laplace transform of num(s)/den(s) (real coefficients, low to
/// high): the weight of dirac(t) (when the degrees are equal) and the modes.
pub fn inverse_laplace(num: &[f64], den: &[f64]) -> Option<(f64, Vec<Mode>)> {
    let mut den = den.to_vec();
    while den.len() > 1 && *den.last().unwrap() == 0.0 {
        den.pop();
    }
    let mut num = num.to_vec();
    while num.len() > 1 && *num.last().unwrap() == 0.0 {
        num.pop();
    }
    let dd = den.len() - 1;
    if dd == 0 || num.len() - 1 > dd {
        return None;
    }
    // proper part: num = q den + r
    let mut dirac = 0.0;
    if num.len() - 1 == dd {
        dirac = num[dd] / den[dd];
        for k in 0..=dd {
            num[k] -= dirac * den[k];
        }
        num.pop();
        if num.is_empty() {
            num.push(0.0);
        }
    }
    let z = roots(&den)?;
    let poles = group_roots(&z);
    let lead = den[dd];
    let numc: Vec<C> = num.iter().map(|&x| (x, 0.0)).collect();
    let mut modes = vec![];
    for (i, &(p, m)) in poles.iter().enumerate() {
        // Q(s) = lead * prod over the other poles (s - q)^mq
        let mut q: Vec<C> = vec![(lead, 0.0)];
        for (j, &(r, mr)) in poles.iter().enumerate() {
            if j == i {
                continue;
            }
            for _ in 0..mr {
                let mut nq = vec![(0.0, 0.0); q.len() + 1];
                for (k, &c) in q.iter().enumerate() {
                    nq[k + 1] = cadd(nq[k + 1], c);
                    nq[k] = csub(nq[k], cmul(c, r));
                }
                q = nq;
            }
        }
        let nt = taylor_at(&numc, p);
        let qt = taylor_at(&q, p);
        // series of N/Q at p up to order m-1
        let mut g: Vec<C> = vec![];
        for k in 0..m {
            let mut v = nt.get(k).copied().unwrap_or((0.0, 0.0));
            for j in 1..=k {
                v = csub(v, cmul(qt.get(j).copied().unwrap_or((0.0, 0.0)), g[k - j]));
            }
            g.push(cdiv(v, qt[0]));
        }
        // c_k for 1/(s-p)^k is g[m-k]
        for k in 1..=m {
            modes.push(Mode {
                pole: p,
                k,
                c: g[m - k],
            });
        }
    }
    Some((dirac, modes))
}

/// the modes as an expression in t: complex pairs as e^(a t) (A cos(b t) + B sin(b t))
pub fn modes_expr(dirac: f64, modes: &[Mode], t: &Expr) -> Expr {
    use crate::build::*;
    let scale = modes
        .iter()
        .fold(0.0f64, |s, m| s.max(cabs(m.c)))
        .max(dirac.abs())
        .max(1e-300);
    let small = |x: f64| x.abs() < 1e-11 * scale;
    let mut terms = vec![];
    if dirac != 0.0 && !small(dirac) {
        terms.push(mul2(
            Expr::float(round12(dirac)),
            crate::special::apply("dirac", vec![t.clone()]),
        ));
    }
    let fact = |k: usize| (1..k).map(|j| j as f64).product::<f64>();
    let num = |x: f64| -> Expr {
        let r = round12(x);
        if r == r.round() && r.abs() < 1e15 {
            Expr::int(r as i128)
        } else {
            Expr::float(r)
        }
    };
    let rate = |a: f64| -> Option<Expr> {
        let a = round12(a);
        (a != 0.0).then(|| exp(mul2(num(a), t.clone())))
    };
    for m in modes {
        let (a, b) = m.pole;
        if b < 0.0 {
            continue; // the conjugate's term covers it
        }
        let tk = if m.k > 1 {
            pow(t.clone(), Expr::int(m.k as i128 - 1))
        } else {
            Expr::one()
        };
        let f = fact(m.k);
        if b == 0.0 {
            if small(m.c.0) {
                continue;
            }
            let mut fs = vec![num(m.c.0 / f), tk];
            if let Some(e) = rate(a) {
                fs.push(e);
            }
            terms.push(mul(fs));
        } else {
            let bt = mul2(num(b), t.clone());
            let (ca, cb) = (2.0 * m.c.0 / f, -2.0 * m.c.1 / f);
            let mut inner = vec![];
            if !small(ca) {
                inner.push(mul2(num(ca), func(crate::expr::Func::Cos, bt.clone())));
            }
            if !small(cb) {
                inner.push(mul2(num(cb), func(crate::expr::Func::Sin, bt)));
            }
            if inner.is_empty() {
                continue;
            }
            let mut fs = vec![add(inner), tk];
            if let Some(e) = rate(a) {
                fs.push(e);
            }
            terms.push(mul(fs));
        }
    }
    add(terms)
}

/// Nelder–Mead simplex search for a minimum of f from x0 (no derivatives,
/// so f can be any numeric procedure). Returns (x, f(x), evaluations).
pub fn nelder_mead(
    mut f: impl FnMut(&[f64]) -> f64,
    x0: &[f64],
    max_evals: usize,
) -> (Vec<f64>, f64, usize) {
    let n = x0.len();
    let mut evals = 0;
    let mut call = |x: &[f64], evals: &mut usize| {
        *evals += 1;
        let v = f(x);
        if v.is_nan() { f64::INFINITY } else { v }
    };
    let mut simplex: Vec<(Vec<f64>, f64)> = vec![];
    let v0 = call(x0, &mut evals);
    simplex.push((x0.to_vec(), v0));
    for i in 0..n {
        let mut x = x0.to_vec();
        x[i] = if x[i] != 0.0 { x[i] * 1.1 } else { 0.1 };
        let v = call(&x, &mut evals);
        simplex.push((x, v));
    }
    while evals < max_evals {
        simplex.sort_by(|a, b| a.1.total_cmp(&b.1));
        let (best, worst) = (simplex[0].1, simplex[n].1);
        let size = (1..=n)
            .map(|i| {
                simplex[i]
                    .0
                    .iter()
                    .zip(&simplex[0].0)
                    .map(|(a, b)| (a - b).abs())
                    .fold(0.0, f64::max)
            })
            .fold(0.0, f64::max);
        let scale = simplex[0].0.iter().fold(1e-12f64, |s, x| s.max(x.abs()));
        if (worst - best).abs() <= 1e-12 * (1.0 + best.abs()) && size <= 1e-9 * scale {
            break;
        }
        // centroid of all but the worst
        let mut c = vec![0.0; n];
        for (x, _) in &simplex[..n] {
            for k in 0..n {
                c[k] += x[k] / n as f64;
            }
        }
        let at = |t: f64, w: &[f64]| -> Vec<f64> {
            c.iter().zip(w).map(|(ci, wi)| ci + t * (wi - ci)).collect()
        };
        let w = simplex[n].0.clone();
        let xr = at(-1.0, &w);
        let fr = call(&xr, &mut evals);
        if fr < simplex[0].1 {
            let xe = at(-2.0, &w);
            let fe = call(&xe, &mut evals);
            simplex[n] = if fe < fr { (xe, fe) } else { (xr, fr) };
        } else if fr < simplex[n - 1].1 {
            simplex[n] = (xr, fr);
        } else {
            let (xc, fc) = if fr < simplex[n].1 {
                let x = at(-0.5, &w);
                let v = call(&x, &mut evals);
                (x, v)
            } else {
                let x = at(0.5, &w);
                let v = call(&x, &mut evals);
                (x, v)
            };
            if fc < fr.min(simplex[n].1) {
                simplex[n] = (xc, fc);
            } else {
                // shrink toward the best
                let b = simplex[0].0.clone();
                for i in 1..=n {
                    let x: Vec<f64> = simplex[i]
                        .0
                        .iter()
                        .zip(&b)
                        .map(|(xi, bi)| bi + 0.5 * (xi - bi))
                        .collect();
                    let v = call(&x, &mut evals);
                    simplex[i] = (x, v);
                }
            }
        }
    }
    simplex.sort_by(|a, b| a.1.total_cmp(&b.1));
    let (x, v) = simplex.swap_remove(0);
    (x, v, evals)
}

pub type M = Vec<Vec<f64>>;

pub fn mmul(a: &M, b: &M) -> M {
    let (n, k, m) = (a.len(), b.len(), b.first().map_or(0, |r| r.len()));
    let mut c = vec![vec![0.0; m]; n];
    for i in 0..n {
        for l in 0..k {
            let x = a[i][l];
            if x != 0.0 {
                for j in 0..m {
                    c[i][j] += x * b[l][j];
                }
            }
        }
    }
    c
}

pub fn mtrans(a: &M) -> M {
    let m = a.first().map_or(0, |r| r.len());
    (0..m).map(|j| a.iter().map(|r| r[j]).collect()).collect()
}

/// solve A X = B by elimination with partial pivoting; None when A is singular
pub fn msolve(a: &M, b: &M) -> Option<M> {
    let n = a.len();
    let m = b.first().map_or(0, |r| r.len());
    let mut aa: M = a
        .iter()
        .zip(b)
        .map(|(r, s)| r.iter().chain(s).copied().collect())
        .collect();
    let scale = a
        .iter()
        .flatten()
        .fold(0.0f64, |s, x| s.max(x.abs()))
        .max(1e-300);
    for c in 0..n {
        let p = (c..n).max_by(|&i, &j| aa[i][c].abs().total_cmp(&aa[j][c].abs()))?;
        if aa[p][c].abs() < 1e-14 * scale {
            return None;
        }
        aa.swap(c, p);
        let piv = aa[c][c];
        for j in c..n + m {
            aa[c][j] /= piv;
        }
        for i in 0..n {
            if i != c {
                let f = aa[i][c];
                if f != 0.0 {
                    for j in c..n + m {
                        aa[i][j] -= f * aa[c][j];
                    }
                }
            }
        }
    }
    Some(aa.into_iter().map(|r| r[n..].to_vec()).collect())
}

pub fn eye(n: usize) -> M {
    (0..n)
        .map(|i| (0..n).map(|j| if i == j { 1.0 } else { 0.0 }).collect())
        .collect()
}

/// The stabilizing solution P of the Riccati equation A'P + PA - P B R^-1 B' P + Q = 0
/// (matrix sign function of the Hamiltonian)
pub fn care(a: &M, b: &M, q: &M, r: &M) -> Option<M> {
    let n = a.len();
    let rinv_bt = msolve(r, &mtrans(b))?;
    let g = mmul(b, &rinv_bt);
    let mut z = vec![vec![0.0; 2 * n]; 2 * n];
    for i in 0..n {
        for j in 0..n {
            z[i][j] = a[i][j];
            z[i][j + n] = -g[i][j];
            z[i + n][j] = -q[i][j];
            z[i + n][j + n] = -a[j][i];
        }
    }
    let i2 = eye(2 * n);
    for _ in 0..100 {
        let zi = msolve(&z, &i2)?;
        // determinant scaling speeds up convergence
        let det_abs = lu_det(&z).abs();
        let c = if det_abs > 0.0 && det_abs.is_finite() {
            det_abs.powf(-1.0 / (2 * n) as f64)
        } else {
            1.0
        };
        let nz: M = (0..2 * n)
            .map(|i| {
                (0..2 * n)
                    .map(|j| 0.5 * (c * z[i][j] + zi[i][j] / c))
                    .collect()
            })
            .collect();
        let diff = nz
            .iter()
            .flatten()
            .zip(z.iter().flatten())
            .map(|(x, y)| (x - y).abs())
            .fold(0.0, f64::max);
        let size = nz.iter().flatten().fold(0.0f64, |s, x| s.max(x.abs()));
        z = nz;
        if diff <= 1e-13 * size {
            break;
        }
    }
    // [W12; W22 + I] P = -[W11 + I; W21], by least squares
    let mut lhs = vec![vec![0.0; n]; 2 * n];
    let mut rhs = vec![vec![0.0; n]; 2 * n];
    for i in 0..n {
        for j in 0..n {
            lhs[i][j] = z[i][j + n];
            lhs[i + n][j] = z[i + n][j + n] + if i == j { 1.0 } else { 0.0 };
            rhs[i][j] = -(z[i][j] + if i == j { 1.0 } else { 0.0 });
            rhs[i + n][j] = -z[i + n][j];
        }
    }
    let lt = mtrans(&lhs);
    let p = msolve(&mmul(&lt, &lhs), &mmul(&lt, &rhs))?;
    // symmetric
    Some(
        (0..n)
            .map(|i| (0..n).map(|j| 0.5 * (p[i][j] + p[j][i])).collect())
            .collect(),
    )
}

fn lu_det(a: &M) -> f64 {
    let n = a.len();
    let mut m = a.clone();
    let mut d = 1.0;
    for c in 0..n {
        let p = (c..n)
            .max_by(|&i, &j| m[i][c].abs().total_cmp(&m[j][c].abs()))
            .unwrap();
        if m[p][c] == 0.0 {
            return 0.0;
        }
        if p != c {
            m.swap(c, p);
            d = -d;
        }
        d *= m[c][c];
        for i in c + 1..n {
            let f = m[i][c] / m[c][c];
            for j in c..n {
                m[i][j] -= f * m[c][j];
            }
        }
    }
    d
}
