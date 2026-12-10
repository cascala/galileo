//! Step and impulse functions: heaviside(u), dirac(u) and the derivatives of
//! dirac (dirac'(u), shown as d(dirac, u), dirac''(u), ...).
//!
//! * sifting: f(x) dirac(x - a) = f(a) dirac(x - a), and for the k-th derivative
//!   f(x) dirac^(k)(x - a) = sum_j (-1)^j C(k, j) f^(j)(a) dirac^(k-j)(x - a)
//! * Macaulay form: a polynomial times heaviside(x - a) is written in powers of
//!   (x - a), the form used for beams: heaviside(x - 2)*(x - 2)^2
//! * antiderivatives of sums of polynomials (or other integrable functions)
//!   times step functions, and of impulses

use crate::build::*;
use crate::calc::{self, simplify};
use crate::cas;
use crate::expr::{Expr, Func};

/// The order of an impulse name: dirac is 0, its derivative dirac' (shown as
/// d(dirac, u)) is 1, dirac'' is 2, ...
pub fn dirac_order(name: &str) -> Option<usize> {
    let rest = name.strip_prefix("dirac")?;
    rest.chars().all(|c| c == '\'').then_some(rest.len())
}

fn dirac_name(k: usize) -> String {
    format!("dirac{}", "'".repeat(k))
}

fn dirac_app(k: usize, u: Expr) -> Expr {
    crate::special::apply(&dirac_name(k), vec![u])
}

fn heaviside(u: Expr) -> Expr {
    crate::special::apply("heaviside", vec![u])
}

fn is_step_name(f: &str) -> bool {
    f == "heaviside" || f == "sign" || dirac_order(f).is_some()
}

/// Whether e has heaviside, sign or an impulse (with an argument in x, if given)
pub fn has_steps(e: &Expr, x: Option<&str>) -> bool {
    match e {
        Expr::Apply(f, a)
            if a.len() == 1 && is_step_name(f) && x.map_or(true, |x| a[0].contains_sym(x)) =>
        {
            true
        }
        Expr::Func(Func::Abs, a) if x.is_some_and(|x| a.contains_sym(x)) => true,
        Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) => v.iter().any(|t| has_steps(t, x)),
        Expr::Pow(p, q) => has_steps(p, x) || has_steps(q, x),
        Expr::Func(_, a) => has_steps(a, x),
        _ => false,
    }
}

/// u = p x + q with a number p != 0: (p, root -q/p)
fn linear(u: &Expr, x: &str) -> Option<(Expr, Expr)> {
    let c = cas::poly_coeffs(u, x)?;
    if c.len() != 2 || c[1].num().is_none() || c[1].is_zero() || c[0].contains_sym(x) {
        return None;
    }
    Some((
        c[1].clone(),
        simplify(&neg(div(c[0].clone(), c[1].clone()))),
    ))
}

/// The variable of an impulse or step argument: the symbol u is linear in,
/// with a numeric coefficient, preferring a positive one (x in x - a)
fn variable(u: &Expr) -> Option<(String, Expr, Expr)> {
    let mut best: Option<(String, Expr, Expr)> = None;
    for s in u.symbols() {
        if let Some((p, r)) = linear(u, &s) {
            let pos = p.num().is_some_and(|n| n.to_f64() > 0.0);
            if pos {
                return Some((s, p, r));
            }
            if best.is_none() {
                best = Some((s, p, r));
            }
        }
    }
    best
}

/// Whether some step function in e has an argument that vanishes at x = x0
/// (then e is not smooth there and an impulse at x0 can't sift it)
fn kinked_at(e: &Expr, x: &str, x0: &Expr) -> bool {
    match e {
        Expr::Apply(f, a) if a.len() == 1 && is_step_name(f) && a[0].contains_sym(x) => {
            cas::is_zero(&simplify(&calc::subst(&a[0], x, x0)))
        }
        Expr::Func(Func::Abs, a) if a.contains_sym(x) => {
            cas::is_zero(&simplify(&calc::subst(a, x, x0)))
        }
        Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) => v.iter().any(|t| kinked_at(t, x, x0)),
        Expr::Pow(p, q) => kinked_at(p, x, x0) || kinked_at(q, x, x0),
        Expr::Func(_, a) => kinked_at(a, x, x0),
        _ => false,
    }
}

fn binom(k: usize, j: usize) -> i128 {
    (0..j).fold(1i128, |acc, i| acc * (k - i) as i128 / (i + 1) as i128)
}

/// f(x) dirac^(k)(p x + q) = sum_j (-1)^j C(k, j) g^(j)(0) dirac^(k-j)(u), where
/// g(u) = f((u - q)/p), so g^(j)(0) = f^(j)(x0)/p^j
fn sift_product(factors: &[Expr]) -> Option<Expr> {
    for (i, f) in factors.iter().enumerate() {
        let Expr::Apply(name, a) = f else { continue };
        let Some(k) = (a.len() == 1).then(|| dirac_order(name)).flatten() else {
            continue;
        };
        let u = &a[0];
        let Some((x, p, x0)) = variable(u) else {
            continue;
        };
        let rest: Vec<Expr> = factors
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, t)| t.clone())
            .collect();
        let rest = mul(rest);
        if !rest.contains_sym(&x) || has_steps(&rest, Some(&x)) && kinked_at(&rest, &x, &x0) {
            continue;
        }
        if dirac_order_in(&rest, &x) {
            continue;
        }
        let mut terms = vec![];
        let mut dj = rest.clone();
        for j in 0..=k {
            if j > 0 {
                dj = calc::deriv(&dj, &x);
            }
            let at = simplify(&calc::subst(&dj, &x, &x0));
            if cas::is_zero(&at) {
                continue;
            }
            let sign = if j % 2 == 0 { 1 } else { -1 };
            terms.push(mul(vec![
                Expr::int(sign * binom(k, j)),
                at,
                pow(p.clone(), Expr::int(-(j as i128))),
                dirac_app(k - j, u.clone()),
            ]));
        }
        return Some(add(terms));
    }
    None
}

/// whether e holds an impulse in x (a product of two impulses is not sifted)
fn dirac_order_in(e: &Expr, x: &str) -> bool {
    match e {
        Expr::Apply(f, a) if a.len() == 1 && dirac_order(f).is_some() && a[0].contains_sym(x) => {
            true
        }
        Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) => v.iter().any(|t| dirac_order_in(t, x)),
        Expr::Pow(p, q) => dirac_order_in(p, x) || dirac_order_in(q, x),
        Expr::Func(_, a) => dirac_order_in(a, x),
        _ => false,
    }
}

/// Sift every product with an impulse: f(x) dirac(x - a) = f(a) dirac(x - a)
pub fn sift(e: &Expr) -> Expr {
    if !has_steps(e, None) {
        return e.clone();
    }
    let inner = e.map_children(&mut |c| sift(c));
    if let Expr::Mul(v) = &inner {
        if let Some(r) = sift_product(v) {
            return r;
        }
    }
    inner
}

/// The terms of a sum
fn terms(e: &Expr) -> Vec<Expr> {
    match e {
        Expr::Add(v) => v.clone(),
        o => vec![o.clone()],
    }
}

fn factors(e: &Expr) -> Vec<Expr> {
    match e {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    }
}

/// A polynomial c(x) in powers of (x - a): sum_k c_k (x - a)^k, as (k, c_k)
fn taylor(c: &Expr, x: &str, a: &Expr) -> Option<Vec<(usize, Expr)>> {
    let s = "macaulay__";
    let shifted = calc::expand(&calc::subst(c, x, &add2(Expr::sym(s), a.clone())));
    let co = cas::poly_coeffs(&shifted, s)?;
    if co.iter().any(|t| t.contains_sym(x)) {
        return None;
    }
    Some(
        co.into_iter()
            .enumerate()
            .map(|(k, t)| (k, simplify(&t)))
            .filter(|(_, t)| !cas::is_zero(t))
            .collect(),
    )
}

/// sum_k c_k u^k heaviside(u), term by term
fn macaulay_terms(tc: &[(usize, Expr)], u: &Expr) -> Vec<Expr> {
    tc.iter()
        .map(|(k, c)| {
            mul(vec![
                c.clone(),
                pow(u.clone(), Expr::int(*k as i128)),
                heaviside(u.clone()),
            ])
        })
        .collect()
}

/// Write each polynomial times heaviside(x - a) in powers of (x - a) when that
/// takes fewer terms: x^2 heaviside(x-2) - 4 x heaviside(x-2) + 4 heaviside(x-2)
/// is heaviside(x-2)*(x-2)^2
pub fn macaulay(e: &Expr) -> Expr {
    if !has_steps(e, None) {
        return e.clone();
    }
    if let Expr::Matrix(_) = e {
        return e.map_children(&mut |c| macaulay(c));
    }
    // group the terms by their one heaviside factor
    let mut groups: Vec<(Expr, Vec<Expr>)> = vec![];
    let mut others = vec![];
    for t in terms(e) {
        let fs = factors(&t);
        let hs: Vec<usize> = fs
            .iter()
            .enumerate()
            .filter(|(_, f)| matches!(f, Expr::Apply(n, a) if n == "heaviside" && a.len() == 1))
            .map(|(i, _)| i)
            .collect();
        if hs.len() != 1 {
            others.push(t);
            continue;
        }
        let Expr::Apply(_, a) = &fs[hs[0]] else {
            unreachable!()
        };
        let u = a[0].clone();
        let c = mul(fs
            .iter()
            .enumerate()
            .filter(|(i, _)| *i != hs[0])
            .map(|(_, f)| f.clone())
            .collect());
        match groups.iter_mut().find(|(g, _)| *g == u) {
            Some((_, cs)) => cs.push(c),
            None => groups.push((u, vec![c])),
        }
    }
    if groups.is_empty() {
        return e.clone();
    }
    let mut out = others;
    for (u, cs) in groups {
        let c = add(cs.clone());
        let n = terms(&calc::expand(&c)).len();
        let form = variable(&u)
            .filter(|(_, p, _)| p.num().is_some_and(|q| q.is_one()))
            .and_then(|(x, _, a)| {
                let tc = taylor(&c, &x, &a)?;
                (tc.len() < n || tc.len() == n && tc.iter().all(|(k, _)| *k > 0))
                    .then(|| macaulay_terms(&tc, &u))
            });
        match form {
            Some(ts) => out.extend(ts),
            None => out.extend(cs.into_iter().map(|c| mul2(c, heaviside(u.clone())))),
        }
    }
    add(out)
}

/// heaviside(p x + q) in terms of heaviside(x - x0), sign and abs of linear
/// arguments in terms of heaviside, impulses of p x + q in terms of x - x0
fn normalize(e: &Expr, x: &str) -> Option<Expr> {
    Some(match e {
        Expr::Apply(f, a) if a.len() == 1 && a[0].contains_sym(x) && is_step_name(f) => {
            let (p, x0) = linear(&a[0], x)?;
            let pv = p.num()?.to_f64();
            // a step that switches off at a symbolic point (heaviside(t - x)) is left
            // to the other methods, which keep it in its own variable
            if pv < 0.0 && !x0.symbols().is_empty() && f != "dirac" && dirac_order(f).is_none() {
                return None;
            }
            let u = sub(Expr::sym(x), x0);
            let h = heaviside(u.clone());
            match f.as_str() {
                "heaviside" if pv > 0.0 => h,
                "heaviside" => sub(Expr::one(), h),
                "sign" if pv > 0.0 => sub(mul2(Expr::int(2), h), Expr::one()),
                "sign" => sub(Expr::one(), mul2(Expr::int(2), h)),
                _ => {
                    // dirac^(k)(p y) = dirac^(k)(y) / (|p| p^k)
                    let k = dirac_order(f)?;
                    mul(vec![
                        dirac_app(k, u),
                        pow(func(Func::Abs, p.clone()), Expr::int(-1)),
                        pow(p, Expr::int(-(k as i128))),
                    ])
                }
            }
        }
        Expr::Func(Func::Abs, a) if a.contains_sym(x) => {
            let (p, x0) = linear(a, x)?;
            let pv = p.num()?.to_f64();
            let s = sub(
                mul2(Expr::int(2), heaviside(sub(Expr::sym(x), x0))),
                Expr::one(),
            );
            mul(vec![(**a).clone(), if pv > 0.0 { s } else { neg(s) }])
        }
        Expr::Add(v) => add(v.iter().map(|t| normalize(t, x)).collect::<Option<_>>()?),
        Expr::Mul(v) => mul(v.iter().map(|t| normalize(t, x)).collect::<Option<_>>()?),
        Expr::Pow(b, q) => {
            if q.contains_sym(x) && has_steps(q, Some(x)) {
                return None;
            }
            pow(normalize(b, x)?, (**q).clone())
        }
        o if has_steps(o, Some(x)) => return None,
        o => o.clone(),
    })
}

/// The antiderivative of f with heaviside, sign, abs or impulses of linear
/// arguments: each heaviside(x - a) g(x) gives heaviside(x - a) (G(x) - G(a)),
/// in powers of (x - a) for a polynomial g; dirac^(k)(x - a) gives dirac^(k-1)
/// (heaviside for k = 0)
pub fn antiderivative(f: &Expr, x: &str) -> Option<Expr> {
    if !has_steps(f, Some(x)) {
        return None;
    }
    let g = calc::expand(&sift(&normalize(f, x)?));
    let g = sift(&g);
    let mut out = vec![];
    for t in terms(&g) {
        let fs = factors(&t);
        let mut hs: Vec<Expr> = vec![]; // roots a of heaviside(x - a)
        let mut imp: Option<(usize, Expr)> = None;
        let mut c = vec![];
        for f in fs {
            match &f {
                Expr::Apply(n, a) if a.len() == 1 && a[0].contains_sym(x) => {
                    let (_, r) = linear(&a[0], x)?;
                    if n == "heaviside" {
                        hs.push(r);
                    } else if let Some(k) = dirac_order(n) {
                        if imp.is_some() {
                            return None;
                        }
                        imp = Some((k, r));
                    } else {
                        c.push(f.clone());
                    }
                }
                Expr::Pow(b, q)
                    if matches!(&**b, Expr::Apply(n, a) if n == "heaviside" && a.len() == 1 && a[0].contains_sym(x))
                        && q.num().is_some_and(|n| n.to_f64() > 0.0) =>
                {
                    let Expr::Apply(_, a) = &**b else {
                        unreachable!()
                    };
                    hs.push(linear(&a[0], x)?.1);
                }
                _ => c.push(f.clone()),
            }
        }
        let c = mul(c);
        // heaviside(x - a) heaviside(x - b) = heaviside(x - max(a, b))
        let h = match hs.len() {
            0 => None,
            1 => Some(hs[0].clone()),
            _ => {
                let vs: Vec<f64> = hs.iter().map(crate::numeric::value).collect();
                if vs.iter().any(|v| !v.is_finite()) {
                    return None;
                }
                let i = (0..vs.len())
                    .max_by(|&i, &j| vs[i].partial_cmp(&vs[j]).unwrap())
                    .unwrap();
                Some(hs[i].clone())
            }
        };
        if let Some((k, a)) = imp {
            // a sifted impulse has a constant coefficient
            if c.contains_sym(x) || h.is_some() {
                return None;
            }
            let u = sub(Expr::sym(x), a);
            out.push(mul2(
                c,
                if k == 0 {
                    heaviside(u)
                } else {
                    dirac_app(k - 1, u)
                },
            ));
            continue;
        }
        match h {
            None => out.push(if c.contains_sym(x) {
                cas::antiderivative(&c, x)?
            } else {
                mul2(c, Expr::sym(x))
            }),
            Some(a) => {
                let u = sub(Expr::sym(x), a.clone());
                if let Some(tc) = taylor(&c, x, &a) {
                    let ic: Vec<(usize, Expr)> = tc
                        .into_iter()
                        .map(|(k, ck)| (k + 1, simplify(&div(ck, Expr::int(k as i128 + 1)))))
                        .collect();
                    out.extend(macaulay_terms(&ic, &u));
                } else {
                    let big = cas::antiderivative(&c, x)?;
                    let at = simplify(&calc::subst(&big, x, &a));
                    out.push(mul2(heaviside(u), sub(big, at)));
                }
            }
        }
    }
    Some(macaulay(&add(out)))
}

/// A forcing term split into its smooth part and its step and impulse parts:
/// g = smooth + sum c_i(x) heaviside(x - a_i) + sum c_j dirac(x - a_j), as
/// (smooth, [(a, c, impulse)]) with constant c for an impulse
pub fn step_parts(g: &Expr, x: &str) -> Option<(Expr, Vec<(Expr, Expr, bool)>)> {
    let g = sift(&calc::expand(&sift(&normalize(g, x)?)));
    let mut smooth = vec![];
    let mut parts: Vec<(Expr, Expr, bool)> = vec![];
    for t in terms(&g) {
        if !has_steps(&t, Some(x)) {
            smooth.push(t);
            continue;
        }
        let fs = factors(&t);
        let mut found: Option<(Expr, bool)> = None;
        let mut c = vec![];
        for f in fs {
            match &f {
                Expr::Apply(n, a)
                    if a.len() == 1
                        && a[0].contains_sym(x)
                        && (n == "heaviside" || n == "dirac") =>
                {
                    if found.is_some() {
                        return None;
                    }
                    found = Some((linear(&a[0], x)?.1, n == "dirac"));
                }
                _ => c.push(f.clone()),
            }
        }
        let (a, imp) = found?;
        let c = mul(c);
        if has_steps(&c, Some(x)) || imp && c.contains_sym(x) {
            return None;
        }
        match parts
            .iter_mut()
            .find(|(b, _, i)| *i == imp && cas::is_zero(&sub(b.clone(), a.clone())))
        {
            Some(p) => p.1 = add2(p.1.clone(), c),
            None => parts.push((a, c, imp)),
        }
    }
    Some((add(smooth), parts))
}

/// heaviside(x - a)
pub fn step_at(x: &str, a: &Expr) -> Expr {
    heaviside(sub(Expr::sym(x), a.clone()))
}
