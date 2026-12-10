//! Definite integrals, third batch:
//!
//! * piecewise integrands: abs(g), sign(g), max(p, q) and min(p, q) are split at the points
//!   where g (or p - q) changes sign, and each piece is integrated exactly;
//! * table entries on [0, pi], [0, pi/2] and [0, inf): log(A + B cos x), log(sin x)^2,
//!   sin(a x)/sinh(b x), cos(a x)/cosh(b x), exp(-A x^2 - B/x^2), (cos(a x) - e^(-b x))/x.
//!
//! Every table result is compared with the numeric value of the integral where there is one.

use crate::build::*;
use crate::calc::{self, simplify, subst};
use crate::cas;
use crate::cas_cmd::is_inf;
use crate::expr::{Const, Expr, Func};
use crate::numeric;

fn num(e: &Expr) -> Option<f64> {
    if !e.symbols().is_empty() {
        return None;
    }
    let v = numeric::value(e);
    v.is_finite().then_some(v)
}

fn at(e: &Expr, x: &str, v: f64) -> Option<f64> {
    num(&subst(e, x, &Expr::float(v)))
}

/// c with u = c x, c free of x
fn coeff(u: &Expr, x: &str) -> Option<Expr> {
    let c = simplify(&div(u.clone(), Expr::sym(x)));
    (!c.contains_sym(x)).then_some(c)
}

// ---------- piecewise integrands ----------

/// the expressions whose sign decides a branch
fn switches(e: &Expr, out: &mut Vec<Expr>) {
    match e {
        Expr::Func(Func::Abs, g) => out.push((**g).clone()),
        Expr::Apply(n, v) if n == "sign" && v.len() == 1 => out.push(v[0].clone()),
        Expr::Apply(n, v) if (n == "max" || n == "min") && v.len() == 2 => {
            out.push(sub(v[0].clone(), v[1].clone()))
        }
        // floor and ceil jump where the argument is a whole number: the zeros of sin(pi u)
        Expr::Apply(n, v) if (n == "floor" || n == "ceil") && v.len() == 1 => out.push(Expr::Func(
            Func::Sin,
            Box::new(mul2(Expr::Const(Const::Pi), v[0].clone())),
        )),
        _ => {}
    }
    e.map_children(&mut |c| {
        switches(c, out);
        c.clone()
    });
}

/// the same expression with every branch chosen by the signs at x = m
fn choose(e: &Expr, x: &str, m: f64) -> Option<Expr> {
    let mut ok = true;
    let r = choose_in(e, x, m, &mut ok);
    ok.then_some(r)
}

fn choose_in(e: &Expr, x: &str, m: f64, ok: &mut bool) -> Expr {
    let e = e.map_children(&mut |c| choose_in(c, x, m, ok));
    let mut sign = |g: &Expr| -> f64 {
        match at(g, x, m) {
            Some(v) if v != 0.0 => v.signum(),
            _ => {
                *ok = false;
                1.0
            }
        }
    };
    match &e {
        Expr::Func(Func::Abs, g) if g.contains_sym(x) => {
            if sign(g) > 0.0 {
                (**g).clone()
            } else {
                neg((**g).clone())
            }
        }
        Expr::Apply(n, v) if n == "sign" && v.len() == 1 && v[0].contains_sym(x) => {
            Expr::int(sign(&v[0]) as i128)
        }
        Expr::Apply(n, v)
            if (n == "max" || n == "min")
                && v.len() == 2
                && (v[0].contains_sym(x) || v[1].contains_sym(x)) =>
        {
            let first_larger = sign(&sub(v[0].clone(), v[1].clone())) > 0.0;
            if first_larger == (n == "max") {
                v[0].clone()
            } else {
                v[1].clone()
            }
        }
        Expr::Apply(n, v)
            if (n == "floor" || n == "ceil") && v.len() == 1 && v[0].contains_sym(x) =>
        {
            match at(&v[0], x, m) {
                Some(u) => Expr::int(if n == "floor" { u.floor() } else { u.ceil() } as i128),
                None => {
                    *ok = false;
                    e.clone()
                }
            }
        }
        _ => e,
    }
}

/// exact points in (lo, hi) where g is zero: roots of a polynomial, zeros of sin and cos of c x + d
fn zeros(g: &Expr, x: &str, lo: f64, hi: f64) -> Option<Vec<Expr>> {
    if !g.contains_sym(x) {
        return Some(vec![]);
    }
    let inside = |r: &Expr| num(r).is_some_and(|v| v > lo + 1e-12 && v < hi - 1e-12);
    if cas::poly_coeffs(&calc::expand(g), x).is_some() {
        let roots = cas::solve(g, x).ok()?;
        if roots.iter().any(calc::has_decimal) {
            return None;
        }
        return Some(roots.into_iter().filter(inside).collect());
    }
    if let Expr::Func(f @ (Func::Sin | Func::Cos), u) = g {
        let c = cas::poly_coeffs(&calc::expand(u), x).filter(|c| c.len() == 2)?;
        let (d, c1) = (c[0].clone(), c[1].clone());
        let cv = num(&c1)?;
        let dv = num(&d)?;
        let shift = if *f == Func::Sin { 0.0 } else { 0.5 };
        // c x + d = (k + shift) pi
        let (u0, u1) = (
            (cv * lo + dv) / std::f64::consts::PI - shift,
            (cv * hi + dv) / std::f64::consts::PI - shift,
        );
        let (k0, k1) = (u0.min(u1).floor() as i128, u0.max(u1).ceil() as i128);
        if k1 - k0 > 400 {
            return None;
        }
        let mut out = vec![];
        for k in k0..=k1 {
            let kk = if *f == Func::Sin {
                Expr::int(k)
            } else {
                add2(Expr::int(k), rat(1, 2))
            };
            let r = simplify(&div(
                sub(mul2(kk, Expr::Const(Const::Pi)), d.clone()),
                c1.clone(),
            ));
            if inside(&r) {
                out.push(r);
            }
        }
        return Some(out);
    }
    // a product: the zeros of each factor
    if let Expr::Mul(v) = g {
        let mut out = vec![];
        for f in v {
            out.extend(zeros(f, x, lo, hi)?);
        }
        return Some(out);
    }
    None
}

/// abs, sign, max, min in the integrand: split [a, b] where a branch changes
pub fn piecewise(
    fx: &Expr,
    x: &str,
    a: &Expr,
    b: &Expr,
    integ: &dyn Fn(&Expr, &Expr, &Expr) -> Option<Expr>,
) -> Option<Expr> {
    let mut sw = vec![];
    switches(fx, &mut sw);
    sw.retain(|g| g.contains_sym(x));
    if sw.is_empty() {
        return None;
    }
    let (lo, hi) = (num(a)?, num(b)?);
    if lo >= hi {
        return None;
    }
    let mut cuts: Vec<Expr> = vec![];
    for g in &sw {
        for z in zeros(g, x, lo, hi)? {
            let zv = num(&z)?;
            if !cuts
                .iter()
                .any(|c| num(c).is_some_and(|cv| (cv - zv).abs() < 1e-12))
            {
                cuts.push(z);
            }
        }
    }
    if cuts.len() > 400 {
        return None;
    }
    cuts.sort_by(|p, q| num(p).unwrap().total_cmp(&num(q).unwrap()));
    let mut ends = vec![a.clone()];
    ends.extend(cuts);
    ends.push(b.clone());
    let mut total = vec![];
    for w in ends.windows(2) {
        let m = (num(&w[0])? + num(&w[1])?) / 2.0;
        let piece = choose(fx, x, m)?;
        total.push(integ(&simplify(&piece), &w[0], &w[1])?);
    }
    Some(simplify(&add(total)))
}

// ---------- table entries ----------

/// log(A + B cos x) on [0, pi] = pi log((A + sqrt(A^2 - B^2))/2), for A >= |B|
fn log_cos(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    let Expr::Func(Func::Log, g) = fx else {
        return None;
    };
    if !a.is_zero() || *b != Expr::Const(Const::Pi) {
        return None;
    }
    let pi = Expr::Const(Const::Pi);
    let aa = simplify(&subst(g, x, &div(pi.clone(), Expr::int(2))));
    let bb = simplify(&sub(subst(g, x, &Expr::zero()), aa.clone()));
    let rest = sub(
        (**g).clone(),
        add2(aa.clone(), mul2(bb.clone(), func(Func::Cos, Expr::sym(x)))),
    );
    if !cas::is_zero(&simplify(&rest)) {
        return None;
    }
    let (av, bv) = (num(&aa)?, num(&bb)?);
    if av < bv.abs() || av <= 0.0 {
        return None;
    }
    let root = sqrt(sub(pow(aa.clone(), Expr::int(2)), pow(bb, Expr::int(2))));
    Some(mul2(pi, func(Func::Log, div(add2(aa, root), Expr::int(2)))))
}

/// log(sin x)^2 and log(cos x)^2 on [0, pi/2] = pi log(2)^2/2 + pi^3/24
fn log_sin_squared(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    let pi = Expr::Const(Const::Pi);
    if !a.is_zero() || *b != simplify(&div(pi.clone(), Expr::int(2))) {
        return None;
    }
    let Expr::Pow(base, p) = fx else { return None };
    if !p.num().is_some_and(|n| n.as_int() == Some(2)) {
        return None;
    }
    let Expr::Func(Func::Log, g) = &**base else {
        return None;
    };
    let Expr::Func(Func::Sin | Func::Cos, u) = &**g else {
        return None;
    };
    if !matches!(&**u, Expr::Sym(s) if s == x) {
        return None;
    }
    let l2 = func(Func::Log, Expr::int(2));
    Some(add2(
        div(mul2(pi.clone(), pow(l2, Expr::int(2))), Expr::int(2)),
        div(pow(pi, Expr::int(3)), Expr::int(24)),
    ))
}

/// sin(a x)/sinh(b x) = pi tanh(a pi/(2 b))/(2 b) and cos(a x)/cosh(b x) = pi/(2 b cosh(a pi/(2 b))) on [0, inf)
fn trig_over_hyperbolic(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let Expr::Mul(v) = fx else { return None };
    if v.len() != 2 {
        return None;
    }
    for (p, q) in [(&v[0], &v[1]), (&v[1], &v[0])] {
        let Expr::Func(t @ (Func::Sin | Func::Cos), u) = p else {
            continue;
        };
        let Expr::Pow(base, e) = q else { continue };
        if !e.num().is_some_and(|n| n.is_minus_one()) {
            continue;
        }
        let Expr::Func(h @ (Func::Sinh | Func::Cosh), w) = &**base else {
            continue;
        };
        if (*t == Func::Sin) != (*h == Func::Sinh) {
            continue;
        }
        let (ca, cb) = (coeff(u, x)?, coeff(w, x)?);
        if num(&cb)? <= 0.0 {
            return None;
        }
        let pi = Expr::Const(Const::Pi);
        let arg = div(mul2(ca, pi.clone()), mul2(Expr::int(2), cb.clone()));
        let front = div(pi, mul2(Expr::int(2), cb));
        return Some(if *t == Func::Sin {
            mul2(front, func(Func::Tanh, arg))
        } else {
            div(front, func(Func::Cosh, arg))
        });
    }
    None
}

/// exp(-A x^2 - B/x^2) on [0, inf) = sqrt(pi/A) exp(-2 sqrt(A B))/2, for A, B > 0
fn gauss_inverse(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let Expr::Pow(base, u) = fx else { return None };
    if **base != Expr::Const(Const::E) {
        return None;
    }
    let u1 = simplify(&subst(u, x, &Expr::int(1)));
    let u2 = simplify(&subst(u, x, &Expr::int(2)));
    // u(1) = -A - B, u(2) = -4 A - B/4
    let aa = simplify(&mul2(rat(-4, 15), sub(u2, div(u1.clone(), Expr::int(4)))));
    let bb = simplify(&sub(neg(u1), aa.clone()));
    let xv = Expr::sym(x);
    let model = add2(
        mul2(aa.clone(), pow(xv.clone(), Expr::int(2))),
        div(bb.clone(), pow(xv, Expr::int(2))),
    );
    if !cas::is_zero(&simplify(&add2((**u).clone(), model))) {
        return None;
    }
    if num(&aa)? <= 0.0 || num(&bb)? <= 0.0 {
        return None;
    }
    let pi = Expr::Const(Const::Pi);
    Some(div(
        mul2(
            sqrt(div(pi, aa.clone())),
            exp(mul2(Expr::int(-2), sqrt(mul2(aa, bb)))),
        ),
        Expr::int(2),
    ))
}

/// (cos(a x) - exp(-b x))/x on [0, inf) = log(b/a), for a, b > 0
fn cos_minus_exp(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let g = simplify(&calc::expand(&mul2(fx.clone(), Expr::sym(x))));
    let Expr::Add(ts) = &g else { return None };
    if ts.len() != 2 {
        return None;
    }
    for (p, q) in [(&ts[0], &ts[1]), (&ts[1], &ts[0])] {
        let Expr::Func(Func::Cos, u) = p else {
            continue;
        };
        let e = simplify(&neg(q.clone()));
        let Expr::Pow(base, w) = &e else { continue };
        if **base != Expr::Const(Const::E) {
            continue;
        }
        let (ca, cb) = (coeff(u, x)?, simplify(&neg(coeff(w, x)?)));
        if num(&ca)?.abs() == 0.0 || num(&cb)? <= 0.0 {
            return None;
        }
        return Some(func(Func::Log, div(cb, func(Func::Abs, ca))));
    }
    None
}

pub fn table(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    log_cos(fx, x, a, b)
        .or_else(|| log_sin_squared(fx, x, a, b))
        .or_else(|| trig_over_hyperbolic(fx, x, a, b))
        .or_else(|| gauss_inverse(fx, x, a, b))
        .or_else(|| cos_minus_exp(fx, x, a, b))
        .or_else(|| log_over_quadratic(fx, x, a, b))
}

/// log(x)/(c2 x^2 + c0) on [0, inf), c0 and c2 positive: pi log(r)/(2 r c2) with r = sqrt(c0/c2)
fn log_over_quadratic(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || crate::cas_cmd::is_inf(b) != 1 {
        return None;
    }
    let Expr::Mul(v) = fx else { return None };
    let [p, q] = &v[..] else { return None };
    for (lg, den) in [(p, q), (q, p)] {
        let (Expr::Func(Func::Log, u), Expr::Pow(d, e)) = (lg, den) else {
            continue;
        };
        if **u != Expr::sym(x) || !e.num().is_some_and(|n| n.is_minus_one()) {
            continue;
        }
        let c = cas::poly_coeffs(&calc::expand(d), x)?;
        if c.len() != 3 || !cas::is_zero(&c[1]) || num(&c[0])? <= 0.0 || num(&c[2])? <= 0.0 {
            return None;
        }
        let r = crate::build::sqrt(div(c[0].clone(), c[2].clone()));
        return Some(div(
            mul(vec![
                Expr::Const(Const::Pi),
                Expr::Func(Func::Log, Box::new(r.clone())),
            ]),
            mul(vec![Expr::int(2), r, c[2].clone()]),
        ));
    }
    None
}

/// the rules whose answers keep letters or are complex, so no numeric check applies:
/// x^p on [0, b] for a complex p with real part above -1, and exp(-a x^2) cos(b x) on [0, inf)
pub fn exact_forms(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if let Expr::Pow(base, p) = fx {
        if **base == Expr::sym(x) && a.is_zero() && p.contains_const_i() && !b.contains_const_i() {
            let (re, _) = crate::build::gauss(p)?;
            if re.to_f64() > -1.0 && num(b).is_some_and(|v| v > 0.0) {
                let p1 = add2((**p).clone(), Expr::one());
                return Some(simplify(&div(crate::build::pow(b.clone(), p1.clone()), p1)));
            }
        }
    }
    if a.is_zero() && crate::cas_cmd::is_inf(b) == 1 && !fx.symbols().iter().all(|s| s == x) {
        let Expr::Mul(v) = fx else { return None };
        let [p, q] = &v[..] else { return None };
        for (ex, cs) in [(p, q), (q, p)] {
            let (Expr::Pow(e, w), Expr::Func(Func::Cos, u)) = (ex, cs) else {
                continue;
            };
            if **e != Expr::Const(Const::E) {
                continue;
            }
            let cw = cas::poly_coeffs(&calc::expand(w), x)?;
            let cu = cas::poly_coeffs(&calc::expand(u), x)?;
            if cw.len() != 3
                || !cas::is_zero(&cw[0])
                || !cas::is_zero(&cw[1])
                || cu.len() != 2
                || !cas::is_zero(&cu[0])
            {
                return None;
            }
            let aa = simplify(&neg(cw[2].clone()));
            let pos = match num(&aa) {
                Some(v) => v > 0.0,
                None => crate::assume::sign(&aa) == Some(1),
            };
            if !pos {
                return None;
            }
            let bb = cu[1].clone();
            return Some(simplify(&mul(vec![
                crate::build::sqrt(div(Expr::Const(Const::Pi), aa.clone())),
                rat(1, 2),
                crate::build::exp(neg(div(
                    crate::build::pow(bb, Expr::int(2)),
                    mul2(Expr::int(4), aa),
                ))),
            ])));
        }
    }
    None
}
