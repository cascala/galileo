//! More ways to find an antiderivative, used by [`crate::cas::antiderivative`]
//! after the table, substitution and parts:
//!
//! * special-function answers: e^x/x (expint), sin(x)/x (sinint), cos(x)/x
//!   (cosint), sinh and cosh over x, 1/log(x) (logint), sin(x^2) and cos(x^2)
//!   (Fresnel), log(1 + k x)/x and log(x)/(1 + k x) (dilogarithm), 1/sqrt(1 - x^4)
//!   (elliptic F);
//! * substitutions that make an integrand rational: t = (a x + b)^(1/n) or
//!   t = ((a x + b)/(c x + d))^(1/n) for roots of one linear or Moebius base, and
//!   x = e^t when x appears only inside log(x) and in powers of x;
//! * a quadratic denominator with letters in its coefficients;
//! * an ansatz: the antiderivative as a combination of the functions the
//!   integrand is built from (and the logs and arctangents its denominators
//!   call for), over the integrand's denominator, with the coefficients found by
//!   linear algebra at sample points and then made exact. It finds answers such
//!   as x^2/(x sin x + cos x)^2 -> (sin x - x cos x)/(x sin x + cos x) and
//!   e^x (1 + x log x)/x -> e^x log x. Like every rule here, the answer is
//!   checked by differentiation before it is used.

use crate::build::*;
use crate::calc::{self, deriv, simplify, subst};
use crate::cas;
use crate::expr::{Const, Expr, Func};
use crate::num::Number;
use crate::numeric;
use Expr::*;

const T: &str = "\u{1d463}"; // a name the user can't type

fn int(n: i128) -> Expr {
    Expr::int(n)
}

fn is_x(e: &Expr, x: &str) -> bool {
    matches!(e, Sym(s) if s == x)
}

/// (a, b) when u = a x + b, a nonzero and free of x
fn linear(u: &Expr, x: &str) -> Option<(Expr, Expr)> {
    let c = cas::poly_coeffs(&calc::expand(u), x)?;
    if c.len() != 2 || cas::is_zero(&c[1]) {
        return None;
    }
    Some((c[1].clone(), c[0].clone()))
}

fn factors(e: &Expr) -> Vec<Expr> {
    match e {
        Mul(v) => v.clone(),
        o => vec![o.clone()],
    }
}

/// a positive real, by value or by the assumptions
fn positive(e: &Expr) -> bool {
    let v = numeric::value(e);
    if v.is_finite() {
        return v > 0.0;
    }
    crate::assume::sign(e) == Some(1)
}

// ---------- special-function answers ----------

pub fn special(e: &Expr, x: &str) -> Option<Expr> {
    let (c, v): (Vec<Expr>, Vec<Expr>) = factors(e).into_iter().partition(|f| !f.contains_sym(x));
    let c = mul(c);
    let r = special_core(&v, x)?;
    Some(mul2(c, r))
}

fn special_core(v: &[Expr], x: &str) -> Option<Expr> {
    let xv = Expr::sym(x);
    // 1/(a x + b) and the other factor
    let recip = |f: &Expr| -> Option<(Expr, Expr)> {
        match f {
            Pow(b, p) if p.num().is_some_and(|n| n.is_minus_one()) => linear(b, x),
            _ => None,
        }
    };
    // x/sinh(c x) = (u (log(1 - e^-u) - log(1 + e^-u)) + polylog(2, -e^-u) - polylog(2, e^-u))/c^2, u = c x
    if v.len() == 2 {
        for (p, q) in [(&v[0], &v[1]), (&v[1], &v[0])] {
            let Pow(b, e) = q else { continue };
            let (Func(Func::Sinh, u), true) = (&**b, e.num().is_some_and(|n| n.is_minus_one()))
            else {
                continue;
            };
            let Some((c, d)) = linear(u, x) else { continue };
            if !is_x(p, x) || !cas::is_zero(&d) {
                continue;
            }
            let u = (**u).clone();
            let em = exp(neg(u.clone()));
            let li = |z: Expr| crate::special::apply("polylog", vec![int(2), z]);
            let r = add(vec![
                mul2(
                    u,
                    sub(
                        func(Func::Log, sub(int(1), em.clone())),
                        func(Func::Log, add2(int(1), em.clone())),
                    ),
                ),
                li(neg(em.clone())),
                neg(li(em)),
            ]);
            return Some(div(r, pow(c, int(2))));
        }
    }
    if v.len() == 1 {
        let f = &v[0];
        // 1/log(x)
        if let Pow(b, p) = f {
            if p.num().is_some_and(|n| n.is_minus_one()) {
                if let Func(Func::Log, u) = &**b {
                    if is_x(u, x) {
                        return Some(crate::special::apply("logint", vec![xv]));
                    }
                }
            }
            // sqrt(sin u), sqrt(cos u) and their reciprocals, u = c x + d: elliptic integrals with
            // parameter m = 2. E(phi | 2) has derivative sqrt(1 - 2 sin(phi)^2) = sqrt(cos(2 phi)),
            // so phi = u/2 gives sqrt(cos u) and phi = pi/4 - u/2 gives sqrt(sin u)
            let half = p
                .num()
                .is_some_and(|n| n.cmp_value(Number::rat(1, 2).unwrap()).is_eq());
            let mhalf = p
                .num()
                .is_some_and(|n| n.cmp_value(Number::rat(-1, 2).unwrap()).is_eq());
            if half || mhalf {
                if let Func(h @ (Func::Sin | Func::Cos), u) = &**b {
                    if let Some((c, _)) = linear(u, x) {
                        let name = if half { "elliptice" } else { "ellipticf" };
                        let (phi, k) = if *h == Func::Cos {
                            (div((**u).clone(), int(2)), int(2))
                        } else {
                            (
                                sub(div(Const(Const::Pi), int(4)), div((**u).clone(), int(2))),
                                int(-2),
                            )
                        };
                        return Some(div(
                            mul2(k, crate::special::apply(name, vec![phi, int(2)])),
                            c,
                        ));
                    }
                }
            }
            // (1 - x^4)^(-1/2): elliptic F(asin x | -1)
            if p.num()
                .is_some_and(|n| n.cmp_value(Number::rat(-1, 2).unwrap()).is_eq())
            {
                let c = cas::poly_coeffs(&calc::expand(b), x)?;
                if c.len() == 5
                    && c[1..4].iter().all(cas::is_zero)
                    && c[0].is_one()
                    && positive(&neg(c[4].clone()))
                {
                    // 1 - k^4 x^4 with k = (-c4)^(1/4)
                    let k = pow(neg(c[4].clone()), rat(1, 4));
                    let u = mul2(k.clone(), xv.clone());
                    return Some(div(
                        crate::special::apply("ellipticf", vec![func(Func::Asin, u), int(-1)]),
                        k,
                    ));
                }
            }
        }
        // log(sin u), log(cos u) with u = b x + d: log|2 sin u| = Re log(1 - e^(2iu)), so
        // the antiderivative is (-u log 2 + i/4 (polylog(2, s e^(2iu)) - polylog(2, s e^(-2iu))))/b
        // with s = 1 for sin and -1 for cos, real for real x
        if let Func(Func::Log, g) = f {
            if let Func(h @ (Func::Sin | Func::Cos), u) = &**g {
                let (b, _) = linear(u, x)?;
                let sg = if *h == Func::Sin { int(1) } else { int(-1) };
                let e2 = |k: i128| {
                    mul2(
                        sg.clone(),
                        exp(mul(vec![int(k), Const(Const::I), (**u).clone()])),
                    )
                };
                let li = |z: Expr| crate::special::apply("polylog", vec![int(2), z]);
                let r = add2(
                    neg(mul2((**u).clone(), func(Func::Log, int(2)))),
                    mul2(div(Const(Const::I), int(4)), sub(li(e2(2)), li(e2(-2)))),
                );
                return Some(div(r, b));
            }
        }
        // sqrt(c0 + c1 cos(b x + d)) with c0 = +-c1 (a half angle): 2 c1 sin(u)/(b sqrt(base))
        if let Pow(base, p) = f {
            if p.num()
                .is_some_and(|n| n.cmp_value(Number::rat(1, 2).unwrap()).is_eq())
            {
                let parts = match &**base {
                    Add(t) if t.len() == 2 => Some((t[0].clone(), t[1].clone())),
                    _ => None,
                };
                if let Some((t0, t1)) = parts {
                    for (c0, ct) in [(&t0, &t1), (&t1, &t0)] {
                        if c0.contains_sym(x) {
                            continue;
                        }
                        let (c1, cosu): (Vec<Expr>, Vec<Expr>) =
                            factors(ct).into_iter().partition(|g| !g.contains_sym(x));
                        let c1 = mul(c1);
                        if cosu.len() != 1 {
                            continue;
                        }
                        let Func(Func::Cos, u) = &cosu[0] else {
                            continue;
                        };
                        let Some((b, _)) = linear(u, x) else { continue };
                        let s1 = simplify(&sub(c0.clone(), c1.clone()));
                        let s2 = simplify(&add2(c0.clone(), c1.clone()));
                        if cas::is_zero(&s1) || cas::is_zero(&s2) {
                            return Some(div(
                                mul(vec![int(2), c1, func(Func::Sin, (**u).clone())]),
                                mul2(b, f.clone()),
                            ));
                        }
                    }
                }
            }
        }
        // atan(x)/x and log(x)^n/(x + c) are handled with two factors below
        // lambertw(x) = x (W - 1 + 1/W)
        if let Apply(name, a) = f {
            if name == "lambertw" && a.len() == 1 && is_x(&a[0], x) {
                let w = f.clone();
                return Some(mul2(
                    xv.clone(),
                    add(vec![w.clone(), int(-1), pow(w, int(-1))]),
                ));
            }
            // besselj(1, x) = -besselj(0, x)' and besseli(1, x) = besseli(0, x)'
            if (name == "besselj" || name == "besseli")
                && a.len() == 2
                && a[0].is_one()
                && is_x(&a[1], x)
            {
                let b0 = crate::special::apply(name, vec![int(0), xv.clone()]);
                return Some(if name == "besselj" { neg(b0) } else { b0 });
            }
        }
        // sin(a x^2), cos(a x^2) with a > 0
        if let Func(g @ (Func::Sin | Func::Cos), u) = f {
            let c = cas::poly_coeffs(&calc::expand(u), x)?;
            if c.len() == 3 && cas::is_zero(&c[0]) && cas::is_zero(&c[1]) && positive(&c[2]) {
                let a = c[2].clone();
                let k = cas::rsqrt(&div(mul2(int(2), a.clone()), pi()));
                let name = if *g == Func::Sin {
                    "fresnels"
                } else {
                    "fresnelc"
                };
                return Some(mul2(
                    div(int(1), k.clone()),
                    crate::special::apply(name, vec![mul2(k, xv)]),
                ));
            }
        }
        return None;
    }
    if v.len() != 2 {
        return None;
    }
    // x^(n+1) J_n(x) = (x^(n+1) J_(n+1)(x))' and x^(1-n) J_n(x) = -(x^(1-n) J_(n-1)(x))'
    // (the same for I_n, with + in the second)
    for (f, g) in [(&v[0], &v[1]), (&v[1], &v[0])] {
        let Apply(name, a) = g else { continue };
        if !(name == "besselj" || name == "besseli")
            || a.len() != 2
            || !is_x(&a[1], x)
            || a[0].contains_sym(x)
        {
            continue;
        }
        let k = match f {
            Pow(b, p) if is_x(b, x) && !p.contains_sym(x) => (**p).clone(),
            _ if is_x(f, x) => int(1),
            _ => continue,
        };
        let n = a[0].clone();
        if cas::is_zero(&simplify(&sub(k.clone(), add2(n.clone(), int(1))))) {
            return Some(mul2(
                f.clone(),
                crate::special::apply(name, vec![simplify(&add2(n, int(1))), xv.clone()]),
            ));
        }
        if cas::is_zero(&simplify(&sub(k.clone(), sub(int(1), n.clone())))) {
            let lower = mul2(
                f.clone(),
                crate::special::apply(name, vec![simplify(&sub(n, int(1))), xv.clone()]),
            );
            return Some(if name == "besselj" { neg(lower) } else { lower });
        }
    }
    for (f, g) in [(&v[0], &v[1]), (&v[1], &v[0])] {
        let Some((a, b)) = recip(g) else { continue };
        // the root of a x + b, and 1/(a x + b) = (1/a) / (x - r)
        let r = simplify(&neg(div(b.clone(), a.clone())));
        let shifted = sub(xv.clone(), r.clone());
        match f {
            // e^(c x + d)/(x - r) = e^(c r + d) e^(c (x - r))/(x - r)
            Pow(base, q) if **base == Const(Const::E) => {
                let (cc, d) = linear(q, x)?;
                let k = exp(simplify(&add2(mul2(cc.clone(), r.clone()), d)));
                return Some(mul(vec![
                    k,
                    pow(a, int(-1)),
                    crate::special::apply("expint", vec![mul2(cc, shifted)]),
                ]));
            }
            // sin(c x + d)/(x - r) = (cos(p) sin(c s) + sin(p) cos(c s))/s with s = x - r, p = c r + d
            Func(h @ (Func::Sin | Func::Cos), u) if !cas::is_zero(&r) => {
                let (cc, d) = linear(u, x)?;
                let ph = simplify(&add2(mul2(cc.clone(), r.clone()), d));
                let cs = mul2(cc, shifted.clone());
                let si = crate::special::apply("sinint", vec![cs.clone()]);
                let ci = crate::special::apply("cosint", vec![cs]);
                let (sp, cp) = (func(Func::Sin, ph.clone()), func(Func::Cos, ph));
                let r = if *h == Func::Sin {
                    add2(mul2(cp, si), mul2(sp, ci))
                } else {
                    sub(mul2(cp, ci), mul2(sp, si))
                };
                return Some(div(r, a));
            }
            Func(h @ (Func::Sin | Func::Cos | Func::Sinh | Func::Cosh), u) if cas::is_zero(&r) => {
                let (cc, d) = linear(u, x)?;
                if !cas::is_zero(&d) {
                    return None;
                }
                let name = match h {
                    Func::Sin => "sinint",
                    Func::Cos => "cosint",
                    Func::Sinh => "sinhint",
                    _ => "coshint",
                };
                return Some(div(
                    crate::special::apply(name, vec![mul2(cc, xv.clone())]),
                    a,
                ));
            }
            // log(c x + d)/x = log(d) log(x) - polylog(2, -c x/d)
            Func(Func::Log, u) if cas::is_zero(&r) => {
                let (cc, d) = linear(u, x)?;
                if cas::is_zero(&d) {
                    return None;
                }
                let k = simplify(&div(cc, d.clone()));
                let r = sub(
                    mul2(func(Func::Log, d), func(Func::Log, xv.clone())),
                    crate::special::apply("polylog", vec![int(2), neg(mul2(k, xv.clone()))]),
                );
                return Some(div(r, a));
            }
            // log(x)^n/(a x + b), n >= 2: with c = b/a, L = log(x),
            // L^n log(1 + x/c) + sum_k (-1)^(k+1) n!/(n-k)! L^(n-k) polylog(k+1, -x/c), over a
            Pow(lg, nn)
                if !cas::is_zero(&b) && matches!(&**lg, Func(Func::Log, u) if is_x(u, x)) =>
            {
                let n = nn
                    .num()
                    .and_then(|n| n.as_int())
                    .filter(|n| (2..=8).contains(n))?;
                let k = simplify(&div(a.clone(), b.clone()));
                let kx = mul2(k, xv.clone());
                let l = (**lg).clone();
                let mut terms = vec![mul2(
                    pow(l.clone(), int(n)),
                    func(Func::Log, add2(int(1), kx.clone())),
                )];
                let mut coef: i128 = 1;
                for j in 1..=n {
                    coef *= n - j + 1;
                    let sgn = if j % 2 == 1 { 1 } else { -1 };
                    terms.push(mul(vec![
                        int(sgn * coef),
                        pow(l.clone(), int(n - j)),
                        crate::special::apply("polylog", vec![int(j + 1), neg(kx.clone())]),
                    ]));
                }
                return Some(div(add(terms), a));
            }
            // atan(c x)/x = (polylog(2, i c x) - polylog(2, -i c x))/(2 i)
            Func(Func::Atan, u) if cas::is_zero(&r) => {
                let (cc, d) = linear(u, x)?;
                if !cas::is_zero(&d) {
                    return None;
                }
                let icx = mul(vec![Const(Const::I), cc, xv.clone()]);
                let r = div(
                    sub(
                        crate::special::apply("polylog", vec![int(2), icx.clone()]),
                        crate::special::apply("polylog", vec![int(2), neg(icx)]),
                    ),
                    mul2(int(2), Const(Const::I)),
                );
                return Some(div(r, a));
            }
            // log(x)/(a x + b) = (log x log(1 + k x) + polylog(2, -k x))/a with k = a/b
            Func(Func::Log, u) if is_x(u, x) && !cas::is_zero(&b) => {
                let k = simplify(&div(a.clone(), b.clone()));
                let kx = mul2(k, xv.clone());
                let r = add2(
                    mul2(
                        func(Func::Log, xv.clone()),
                        func(Func::Log, add2(int(1), kx.clone())),
                    ),
                    crate::special::apply("polylog", vec![int(2), neg(kx)]),
                );
                return Some(div(r, a));
            }
            _ => {}
        }
    }
    None
}

/// g x^(-n) with g = e^(c x), sin, cos, sinh or cosh of c x and a whole n >= 2:
/// by parts down to n = 1, which is a special function
pub fn special_power(
    e: &Expr,
    x: &str,
    integ: &dyn Fn(&Expr, &str) -> Option<Expr>,
) -> Option<Expr> {
    let v = factors(e);
    let (c, v): (Vec<Expr>, Vec<Expr>) = v.into_iter().partition(|f| !f.contains_sym(x));
    if v.len() != 2 {
        return None;
    }
    for (g, p) in [(&v[0], &v[1]), (&v[1], &v[0])] {
        let Pow(b, q) = p else { continue };
        if !is_x(b, x) {
            continue;
        }
        let Some(n) = q.num().and_then(|n| n.as_int()).filter(|n| *n <= -2) else {
            continue;
        };
        let ok = match g {
            Pow(base, u) => **base == Const(Const::E) && linear(u, x).is_some(),
            Func(Func::Sin | Func::Cos | Func::Sinh | Func::Cosh, u) => linear(u, x).is_some(),
            _ => false,
        };
        if !ok {
            continue;
        }
        // int g x^n = g x^(n+1)/(n+1) - 1/(n+1) int g' x^(n+1)
        let m = n + 1;
        let xm = pow(Expr::sym(x), int(m));
        let rest = integ(&simplify(&mul2(deriv(g, x), xm.clone())), x)?;
        let r = sub(div(mul2(g.clone(), xm), int(m)), div(rest, int(m)));
        return Some(mul2(mul(c), r));
    }
    None
}

// ---------- substitutions ----------

/// every power b^(p/q) with b containing x and a fraction p/q: (b, q)
fn radicals(e: &Expr, x: &str, out: &mut Vec<(Expr, i128)>) {
    if let Pow(b, p) = e {
        if b.contains_sym(x) {
            if let Some(n) = p.num().filter(|n| n.is_exact() && !n.is_integer()) {
                if let Some(q) = n.denom() {
                    out.push((calc::expand(b), q));
                }
            }
        }
    }
    e.map_children(&mut |c| {
        radicals(c, x, out);
        c.clone()
    });
}

fn lcm(a: i128, b: i128) -> i128 {
    a / cas::gcd_int(a, b) * b
}

/// replace base^(m/q) by t^(m L/q) wherever base (after expansion) is B
fn replace_base(e: &Expr, base: &Expr, l: i128, t: &Expr) -> Expr {
    if let Pow(b, p) = e {
        if let Some(n) = p.num().filter(|n| n.is_exact()) {
            if cas::is_zero(&simplify(&sub(calc::expand(b), base.clone()))) {
                let k = n.mul(Number::int(l));
                if k.is_integer() {
                    return pow(t.clone(), Num(k));
                }
            }
        }
    }
    e.map_children(&mut |c| replace_base(c, base, l, t))
}

/// t = B^(1/L) for roots of one base B that is linear in x, or a quotient of two linears
pub fn rationalize(e: &Expr, x: &str, integ: &dyn Fn(&Expr, &str) -> Option<Expr>) -> Option<Expr> {
    let mut rs = vec![];
    radicals(e, x, &mut rs);
    if rs.is_empty() {
        return None;
    }
    let base = rs[0].0.clone();
    let same = |b: &Expr, c: &Expr| cas::is_zero(&simplify(&sub(b.clone(), c.clone())));
    // roots of one base; or, with nested roots like sqrt(1 + x^(1/3)), the innermost
    // roots of a linear base first (the rest is left for the next step)
    let base = if rs.iter().all(|(b, _)| same(b, &base)) {
        base
    } else {
        rs.iter()
            .map(|(b, _)| b.clone())
            .find(|b| linear(b, x).is_some())?
    };
    let rs: Vec<(Expr, i128)> = rs.into_iter().filter(|(b, _)| same(b, &base)).collect();
    let l = rs.iter().fold(1, |acc, (_, q)| lcm(acc, *q));
    if l > 12 {
        return None;
    }
    let tv = Expr::sym(T);
    let tl = pow(tv.clone(), int(l));
    // x as a function of t
    let xt = if let Some((a, b)) = linear(&base, x) {
        div(sub(tl.clone(), b), a)
    } else {
        let (n, d) = calc::num_den(&calc::together(&base));
        let (a, b) = linear(&n, x)?;
        let (c, dd) = linear(&d, x)?;
        // t^L = (a x + b)/(c x + dd)  =>  x = (b - dd t^L)/(c t^L - a)
        div(sub(b, mul2(dd, tl.clone())), sub(mul2(c, tl.clone()), a))
    };
    let dx = deriv(&xt, T);
    let body = replace_base(e, &base, l, &tv);
    let g = simplify(&mul2(subst(&body, x, &xt), dx));
    if g.contains_sym(x) {
        return None;
    }
    let r = integ(&g, T)?;
    let back = subst(&r, T, &pow(base, Num(Number::rat(1, l)?)));
    Some(back)
}

/// replace log(x) by t (x alone inside the log)
fn replace_logx(e: &Expr, x: &str, t: &Expr) -> Expr {
    if let Func(Func::Log, u) = e {
        if is_x(u, x) {
            return t.clone();
        }
    }
    e.map_children(&mut |c| replace_logx(c, x, t))
}

/// x = e^t when the integrand is built from log(x) and powers of x
pub fn log_sub(e: &Expr, x: &str, integ: &dyn Fn(&Expr, &str) -> Option<Expr>) -> Option<Expr> {
    fn has_logx(e: &Expr, x: &str) -> bool {
        match e {
            Func(Func::Log, u) if is_x(u, x) => true,
            Sym(_) | Num(_) | Const(_) => false,
            _ => {
                let mut f = false;
                e.map_children(&mut |c| {
                    f = f || has_logx(c, x);
                    c.clone()
                });
                f
            }
        }
    }
    if !has_logx(e, x) {
        return None;
    }
    // x may only appear as log(x) or as x^c with a number c (or plain x)
    fn ok(e: &Expr, x: &str) -> bool {
        match e {
            Func(Func::Log, u) if is_x(u, x) => true,
            Pow(b, p) if is_x(b, x) => !p.contains_sym(x),
            Sym(_) | Num(_) | Const(_) => true,
            Func(_, u) => ok(u, x) && !matches!(&**u, Sym(s) if s == x) || !u.contains_sym(x),
            _ => {
                let mut good = true;
                e.map_children(&mut |c| {
                    good = good && ok(c, x);
                    c.clone()
                });
                good
            }
        }
    }
    if !ok(e, x) {
        return None;
    }
    let tv = Expr::sym(T);
    let body = replace_logx(e, x, &tv);
    let g = simplify(&mul2(subst(&body, x, &exp(tv.clone())), exp(tv.clone())));
    if g.contains_sym(x) {
        return None;
    }
    let r = integ(&calc::expand(&g), T)?;
    Some(subst(&r, T, &func(Func::Log, Expr::sym(x))))
}

/// (B x + C)/(a x^2 + b x + c) with letters among the coefficients
pub fn sym_quadratic(e: &Expr, x: &str) -> Option<Expr> {
    let (n, d) = calc::num_den(&calc::together(e));
    // already split into linear factors: partial fractions do it better
    if factors(&d).iter().filter(|f| f.contains_sym(x)).count() > 1 {
        return None;
    }
    let dc = cas::poly_coeffs(&calc::expand(&d), x)?;
    let nc = cas::poly_coeffs(&calc::expand(&n), x)?;
    if dc.len() != 3 || nc.len() > 2 || cas::is_zero(&dc[2]) {
        return None;
    }
    if dc.iter().chain(nc.iter()).all(|c| c.symbols().is_empty()) {
        return None; // numbers: the rational integrator does these
    }
    let (c, b, a) = (dc[0].clone(), dc[1].clone(), dc[2].clone());
    let bb = nc.get(1).cloned().unwrap_or(Expr::zero());
    let cc = nc[0].clone();
    let xv = Expr::sym(x);
    let q = add(vec![
        mul2(a.clone(), pow(xv.clone(), int(2))),
        mul2(b.clone(), xv.clone()),
        c.clone(),
    ]);
    let mut out = vec![];
    if !cas::is_zero(&bb) {
        out.push(mul2(
            div(bb.clone(), mul2(int(2), a.clone())),
            func(Func::Log, q),
        ));
    }
    let k = simplify(&sub(cc, div(mul2(bb, b.clone()), mul2(int(2), a.clone()))));
    if !cas::is_zero(&k) {
        let disc = simplify(&sub(
            pow(b.clone(), int(2)),
            mul(vec![int(4), a.clone(), c]),
        ));
        let lin = add2(mul(vec![int(2), a, xv]), b);
        if disc.is_negative_term() {
            let s = simplify(&sqrt(neg(disc)));
            out.push(mul(vec![
                k,
                int(2),
                pow(s.clone(), int(-1)),
                func(Func::Atan, div(lin, s)),
            ]));
        } else {
            let s = simplify(&sqrt(disc));
            out.push(mul(vec![
                k,
                pow(s.clone(), int(-1)),
                func(Func::Log, div(sub(lin.clone(), s.clone()), add2(lin, s))),
            ]));
        }
    }
    Some(add(out))
}

// ---------- the ansatz ----------

/// the transcendental and algebraic building blocks of e that contain x
fn kernels(e: &Expr, x: &str, out: &mut Vec<Expr>) {
    match e {
        Func(f, u) if u.contains_sym(x) => {
            let k = match f {
                Func::Tan => None, // tan = sin/cos
                _ => Some(e.clone()),
            };
            if let Some(k) = k {
                if !out.contains(&k) {
                    out.push(k);
                }
            } else {
                for k in [
                    func(Func::Sin, (**u).clone()),
                    func(Func::Cos, (**u).clone()),
                ] {
                    if !out.contains(&k) {
                        out.push(k);
                    }
                }
            }
            kernels(u, x, out);
        }
        Pow(b, p) if p.contains_sym(x) => {
            // e^u, a^u, x^x
            let k = e.clone();
            if !out.contains(&k) {
                out.push(k);
            }
            kernels(b, x, out);
            kernels(p, x, out);
        }
        Pow(b, p) if b.contains_sym(x) => {
            if let Some(n) = p.num().filter(|n| !n.is_integer() && n.is_exact()) {
                let q = n.denom().unwrap_or(1);
                let k = pow(calc::expand(b), Num(Number::rat(1, q).unwrap()));
                if !out.contains(&k) {
                    out.push(k);
                }
            }
            kernels(b, x, out);
        }
        _ => {
            e.map_children(&mut |c| {
                kernels(c, x, out);
                c.clone()
            });
        }
    }
}

/// the factors q^m of a denominator that contain x
fn den_factors(d: &Expr, x: &str) -> Vec<(Expr, i128)> {
    factors(d)
        .into_iter()
        .filter(|f| f.contains_sym(x))
        .map(|f| match &f {
            Pow(b, p) => match p.num().and_then(|n| n.as_int()) {
                Some(m) if m > 0 => ((**b).clone(), m),
                _ => (f.clone(), 1),
            },
            _ => (f, 1),
        })
        .collect()
}

/// the highest power of k in e (0 if absent)
fn degree_in(e: &Expr, k: &Expr) -> i128 {
    if e == k {
        return 1;
    }
    match e {
        Pow(b, p) if **b == *k => p.num().and_then(|n| n.as_int()).map_or(1, |n| n.abs()),
        Mul(v) => v.iter().map(|f| degree_in(f, k)).sum(),
        _ => {
            let mut m = 0;
            e.map_children(&mut |c| {
                m = m.max(degree_in(c, k));
                c.clone()
            });
            m
        }
    }
}

/// nearest fraction with a denominator up to 5000, if v is that close
fn to_fraction(v: f64) -> Option<Number> {
    if v.abs() < 1e-9 {
        return Some(Number::zero());
    }
    // continued fraction
    let (mut h0, mut h1, mut k0, mut k1) = (0i128, 1i128, 1i128, 0i128);
    let mut r = v;
    for _ in 0..30 {
        let a = r.floor();
        if a.abs() > 1e12 {
            break;
        }
        let ai = a as i128;
        let (h2, k2) = (ai * h1 + h0, ai * k1 + k0);
        if k2 > 5000 {
            break;
        }
        h0 = h1;
        h1 = h2;
        k0 = k1;
        k1 = k2;
        let approx = h1 as f64 / k1 as f64;
        if (approx - v).abs() <= 1e-9 * v.abs().max(1.0) {
            return Number::rat(h1, k1);
        }
        let f = r - a;
        if f.abs() < 1e-15 {
            break;
        }
        r = 1.0 / f;
    }
    None
}

/// least squares by twice-run Gram-Schmidt: coefficients, residual and scale
fn lsq_raw(a: &[Vec<f64>], b: &[f64]) -> Option<(Vec<f64>, f64, f64)> {
    let (m, n) = (a.len(), a[0].len());
    // columns
    let mut q: Vec<Vec<f64>> = vec![];
    let mut keep: Vec<usize> = vec![];
    let mut r = vec![vec![0.0; n]; n];
    for j in 0..n {
        let mut v: Vec<f64> = (0..m).map(|i| a[i][j]).collect();
        let norm0 = v.iter().map(|t| t * t).sum::<f64>().sqrt();
        if norm0 == 0.0 {
            continue;
        }
        // Gram-Schmidt twice ("twice is enough") keeps q orthogonal
        for _ in 0..2 {
            for (qi, &kj) in q.iter().zip(&keep) {
                let d: f64 = qi.iter().zip(&v).map(|(p, s)| p * s).sum();
                r[kj][j] += d;
                for i in 0..m {
                    v[i] -= d * qi[i];
                }
            }
        }
        let norm = v.iter().map(|t| t * t).sum::<f64>().sqrt();
        if norm <= 1e-10 * norm0 {
            for &kj in &keep {
                r[kj][j] = 0.0;
            }
            continue;
        }
        r[j][j] = norm;
        q.push(v.iter().map(|t| t / norm).collect());
        keep.push(j);
    }
    // R c = Q^T b on the kept columns
    let qb: Vec<f64> = q
        .iter()
        .map(|qi| qi.iter().zip(b).map(|(p, s)| p * s).sum())
        .collect();
    let mut c = vec![0.0; n];
    for idx in (0..keep.len()).rev() {
        let j = keep[idx];
        let mut s = qb[idx];
        for &k in &keep[idx + 1..] {
            s -= r[j][k] * c[k];
        }
        c[j] = s / r[j][j];
    }
    // residual
    let res: f64 = (0..m)
        .map(|i| {
            let p: f64 = (0..n).map(|j| a[i][j] * c[j]).sum();
            (p - b[i]).powi(2)
        })
        .sum::<f64>()
        .sqrt();
    let scale = b.iter().map(|t| t * t).sum::<f64>().sqrt().max(1e-300);
    Some((c, res, scale))
}

/// the fewest columns that fit: orthogonal matching pursuit (pick the column
/// most aligned with what is left, refit, repeat), stopping at a near-exact fit
fn sparse_fit(a: &[Vec<f64>], b: &[f64]) -> Option<Vec<f64>> {
    let (m, n) = (a.len(), a[0].len());
    let norms: Vec<f64> = (0..n)
        .map(|j| (0..m).map(|i| a[i][j] * a[i][j]).sum::<f64>().sqrt())
        .collect();
    let scale = b.iter().map(|t| t * t).sum::<f64>().sqrt().max(1e-300);
    let mut chosen: Vec<usize> = vec![];
    let mut r = b.to_vec();
    for _ in 0..n.min(16) {
        let mut best = None;
        let mut bv = 0.0;
        for j in 0..n {
            if chosen.contains(&j) || norms[j] == 0.0 {
                continue;
            }
            let d = (0..m).map(|i| a[i][j] * r[i]).sum::<f64>().abs() / norms[j];
            if d > bv {
                bv = d;
                best = Some(j);
            }
        }
        chosen.push(best?);
        let sub: Vec<Vec<f64>> = a
            .iter()
            .map(|row| chosen.iter().map(|&j| row[j]).collect())
            .collect();
        let Some(c) = lsq_raw(&sub, b).map(|p| p.0) else {
            continue;
        };
        r = (0..m)
            .map(|i| {
                b[i] - chosen
                    .iter()
                    .zip(&c)
                    .map(|(&j, cj)| a[i][j] * cj)
                    .sum::<f64>()
            })
            .collect();
        let res = r.iter().map(|t| t * t).sum::<f64>().sqrt();
        if res <= 1e-11 * scale {
            let mut out = vec![0.0; n];
            for (&j, cj) in chosen.iter().zip(&c) {
                out[j] = *cj;
            }
            return Some(out);
        }
    }
    None
}

/// start from all columns and drop the least important one while the fit stays exact
fn backward_fit(a: &[Vec<f64>], b: &[f64]) -> Option<Vec<f64>> {
    let (m, n) = (a.len(), a[0].len());
    let mut active: Vec<usize> = (0..n).collect();
    let fit = |act: &[usize]| -> Option<(Vec<f64>, f64, f64)> {
        let sub: Vec<Vec<f64>> = a
            .iter()
            .map(|row| act.iter().map(|&j| row[j]).collect())
            .collect();
        lsq_raw(&sub, b)
    };
    let (mut c, res, scale) = fit(&active)?;
    if res > 1e-10 * scale {
        return None;
    }
    let norms: Vec<f64> = (0..n)
        .map(|j| (0..m).map(|i| a[i][j] * a[i][j]).sum::<f64>().sqrt())
        .collect();
    loop {
        let mut order: Vec<usize> = (0..active.len()).collect();
        order.sort_by(|&p, &q| {
            let wp = c[p].abs() * norms[active[p]];
            let wq = c[q].abs() * norms[active[q]];
            wp.partial_cmp(&wq).unwrap()
        });
        let mut removed = false;
        for &p in order.iter().take(12) {
            let mut trial = active.clone();
            trial.remove(p);
            if trial.is_empty() {
                continue;
            }
            if let Some((c2, r2, _)) = fit(&trial) {
                if r2 <= 1e-10 * scale {
                    active = trial;
                    c = c2;
                    removed = true;
                    break;
                }
            }
        }
        if !removed {
            break;
        }
    }
    let mut out = vec![0.0; n];
    for (&j, cj) in active.iter().zip(&c) {
        out[j] = *cj;
    }
    Some(out)
}

/// all monomials k1^e1 ... kn^en with e1 + ... + en <= deg (each ei <= its cap)
fn monomials(ks: &[Expr], caps: &[i128], deg: i128) -> Vec<Expr> {
    let mut out = vec![Expr::one()];
    for (k, &cap) in ks.iter().zip(caps) {
        let mut next = vec![];
        for m in &out {
            for e in 0..=cap.min(deg) {
                next.push(if e == 0 {
                    m.clone()
                } else {
                    mul2(m.clone(), pow(k.clone(), int(e)))
                });
            }
        }
        out = next;
    }
    out.into_iter()
        .filter(|m| {
            let total: i128 = ks.iter().map(|k| degree_in(m, k)).sum();
            total <= deg
        })
        .collect()
}

pub fn ansatz(f: &Expr, x: &str) -> Option<Expr> {
    if f.symbols().iter().any(|s| s != x) {
        return None;
    }
    let (n, d) = calc::num_den(&calc::together(f));
    let mut ks = vec![];
    kernels(f, x, &mut ks);
    // kernels of the kernels' derivatives (asin x brings sqrt(1 - x^2))
    let mut extra = vec![];
    for k in &ks {
        kernels(&deriv(k, x), x, &mut extra);
    }
    for k in extra {
        if !ks.contains(&k) {
            ks.push(k);
        }
    }
    // logs and arctangents for the denominators: of f, and of the kernels' derivatives
    let mut dens: Vec<Expr> = den_factors(&d, x).into_iter().map(|p| p.0).collect();
    for k in &ks {
        let (_, dk) = calc::num_den(&calc::together(&deriv(k, x)));
        for (q, _) in den_factors(&dk, x) {
            if !dens.contains(&q) {
                dens.push(q);
            }
        }
    }
    let mut logs: Vec<Expr> = vec![];
    for q in &dens {
        let qe = calc::expand(q);
        let lg = func(Func::Log, qe.clone());
        if !logs.contains(&lg) && !ks.contains(&lg) {
            logs.push(lg);
        }
        if let Some(c) = cas::poly_coeffs(&qe, x) {
            if c.len() == 3 && c.iter().all(|t| t.symbols().is_empty()) {
                let (c0, c1, c2) = (
                    numeric::value(&c[0]),
                    numeric::value(&c[1]),
                    numeric::value(&c[2]),
                );
                if c1 * c1 - 4.0 * c0 * c2 < 0.0 {
                    let disc = simplify(&sub(
                        mul(vec![int(4), c[0].clone(), c[2].clone()]),
                        pow(c[1].clone(), int(2)),
                    ));
                    let s = cas::rsqrt(&disc);
                    let at = func(
                        Func::Atan,
                        simplify(&div(
                            add2(mul(vec![int(2), c[2].clone(), Expr::sym(x)]), c[1].clone()),
                            s,
                        )),
                    );
                    if !logs.contains(&at) && !ks.contains(&at) {
                        logs.push(at);
                    }
                }
            }
        }
    }
    // e^(quadratic) brings erf or erfi
    for k in &ks {
        if let Expr::Pow(b, q) = k {
            if **b != Expr::Const(crate::expr::Const::E) {
                continue;
            }
            if let Some(c) = cas::poly_coeffs(&calc::expand(q), x) {
                if c.len() == 3 && c.iter().all(|t| t.symbols().is_empty()) {
                    let c2 = numeric::value(&c[2]);
                    let shift = add2(Expr::sym(x), div(c[1].clone(), mul2(int(2), c[2].clone())));
                    let (name, a) = if c2 > 0.0 {
                        ("erfi", c[2].clone())
                    } else {
                        ("erf", neg(c[2].clone()))
                    };
                    // scaled so that its derivative is e^q itself
                    let c0 = sub(
                        c[0].clone(),
                        div(pow(c[1].clone(), int(2)), mul2(int(4), c[2].clone())),
                    );
                    let scale = div(
                        mul2(cas::rsqrt(&Expr::Const(crate::expr::Const::Pi)), exp(c0)),
                        mul2(int(2), cas::rsqrt(&a)),
                    );
                    let t = simplify(&mul2(
                        scale,
                        Expr::Apply(name.into(), vec![simplify(&mul2(cas::rsqrt(&a), shift))]),
                    ));
                    if !logs.contains(&t) {
                        logs.push(t);
                    }
                }
            }
        }
    }
    if ks.len() > 4 {
        return None;
    }
    let xv = Expr::sym(x);
    // degree of x in the numerator and of each kernel in f
    let nx = cas::poly_coeffs(&calc::expand(&n), x).map_or(2, |c| c.len() as i128);
    let xdeg = (nx + 1).min(5);
    let caps: Vec<i128> = ks
        .iter()
        .map(|k| (degree_in(f, k) + 1).clamp(1, 3))
        .collect();
    let kdeg = caps.iter().copied().max().unwrap_or(1).min(3);
    let kmons = monomials(&ks, &caps, kdeg);
    let dfs = den_factors(&d, x);
    let dens_try: Vec<Expr> = {
        let lower = mul(dfs
            .iter()
            .filter(|(_, m)| *m > 1)
            .map(|(q, m)| pow(q.clone(), int(m - 1)))
            .collect());
        let full = mul(dfs.iter().map(|(q, m)| pow(q.clone(), int(*m))).collect());
        if lower == full {
            vec![lower]
        } else {
            vec![lower, full]
        }
    };
    for den in dens_try {
        let mut basis: Vec<Expr> = vec![];
        for i in 0..=xdeg {
            for km in &kmons {
                basis.push(div(mul2(pow(xv.clone(), int(i)), km.clone()), den.clone()));
            }
        }
        for lg in &logs {
            basis.push(lg.clone());
        }
        if basis.len() > 120 {
            continue;
        }
        if let Some(r) = solve_ansatz(f, x, &basis) {
            return Some(r);
        }
    }
    None
}

fn solve_ansatz(f: &Expr, x: &str, basis: &[Expr]) -> Option<Expr> {
    let codes: Vec<numeric::Code> = basis
        .iter()
        .map(|b| numeric::compile(&deriv(b, x), &[x]))
        .collect();
    let cf = numeric::compile(f, &[x]);
    let need = basis.len() + 16;
    let (mut rows, mut rhs) = (vec![], vec![]);
    let mut k = 0;
    while rows.len() < need && k < 4 * need + 40 {
        k += 1;
        // points spread over [0.2, 2.2], in an order that fills the interval evenly
        let t = 0.2 + 2.0 * ((k as f64 * 0.618_033_988_749_895) % 1.0);
        let fv = numeric::run(&cf, &[t]);
        if !fv.is_finite() || fv.abs() > 1e8 {
            continue;
        }
        let row: Vec<f64> = codes.iter().map(|c| numeric::run(c, &[t])).collect();
        if row.iter().any(|v| !v.is_finite() || v.abs() > 1e10) {
            continue;
        }
        // rows scaled so that every point counts the same
        let w = 1.0 / (1.0 + fv.abs());
        rows.push(row.iter().map(|v| v * w).collect());
        rhs.push(fv * w);
    }
    if rows.len() < need {
        return None;
    }
    let c = sparse_fit(&rows, &rhs)
        .filter(|c| c.iter().all(|v| to_fraction(*v).is_some()))
        .or_else(|| backward_fit(&rows, &rhs));
    let c = c?;
    let mut terms = vec![];
    for (ci, b) in c.iter().zip(basis) {
        let q = to_fraction(*ci)?;
        if !q.is_zero() {
            terms.push(mul2(Num(q), b.clone()));
        }
    }
    if terms.is_empty() {
        return None;
    }
    Some(simplify(&add(terms)))
}

/// x^x and other u^v with x in both: e^(v log u), so the substitution finds them
pub fn exp_form(e: &Expr, x: &str) -> Expr {
    let e = e.map_children(&mut |c| exp_form(c, x));
    if let Pow(b, p) = &e {
        if **b != Const(Const::E) && b.contains_sym(x) && p.contains_sym(x) {
            return exp(mul2((**p).clone(), func(Func::Log, (**b).clone())));
        }
    }
    e
}

/// (e^w)^k with k a fraction, as e^(k w), for the integrator. The two agree for real w;
/// for complex w they differ by a constant factor e^(2 pi i k n), so the antiderivative is
/// put back in terms of (e^w)^k (see exp_power_back), where differentiating it is exact.
pub fn exp_power_form(e: &Expr, x: &str, seen: &mut Vec<(Expr, Expr)>) -> Expr {
    let e = e.map_children(&mut |c| exp_power_form(c, x, seen));
    // (c e^w)^k = c^k (e^w)^k for a positive number c: c moves the argument of nothing
    if let Pow(b, k) = &e {
        if let Mul(v) = &**b {
            let positive = |f: &Expr| match f {
                Num(n) => n.is_exact() && !n.is_negative() && !n.is_zero(),
                Const(c) => matches!(c, Const::Pi | Const::E),
                _ => false,
            };
            let is_exp =
                |f: &Expr| matches!(f, Pow(c, w) if **c == Const(Const::E) && w.contains_sym(x));
            if v.iter().filter(|f| is_exp(f)).count() == 1
                && v.iter().all(|f| is_exp(f) || positive(f))
                && !k.contains_sym(x)
            {
                let parts: Vec<Expr> = v.iter().map(|f| pow(f.clone(), (**k).clone())).collect();
                return exp_power_form(&mul(parts), x, seen);
            }
        }
    }
    if let Pow(b, k) = &e {
        if let Pow(c, w) = &**b {
            if **c == Const(Const::E)
                && w.contains_sym(x)
                && !k.contains_sym(x)
                && !k.num().is_some_and(|n| n.is_integer())
            {
                let kw = simplify(&mul2((**k).clone(), (**w).clone()));
                if !seen.iter().any(|(a, _)| *a == kw) {
                    seen.push((kw.clone(), e.clone()));
                }
                return exp(kw);
            }
        }
    }
    e
}

/// e^m back to ((e^w)^k)^r when m = r k w for a rational r (the pairs exp_power_form saw)
pub fn exp_power_back(e: &Expr, seen: &[(Expr, Expr)]) -> Expr {
    let e = e.map_children(&mut |c| exp_power_back(c, seen));
    if let Pow(b, m) = &e {
        if **b == Const(Const::E) {
            for (kw, orig) in seen {
                let r = simplify(&div((**m).clone(), kw.clone()));
                if let Some(n) = r.num() {
                    return pow(orig.clone(), Expr::Num(n));
                }
            }
        }
    }
    e
}

/// e^(v log u) back to u^v
pub fn exp_form_back(e: &Expr) -> Expr {
    let e = e.map_children(&mut |c| exp_form_back(c));
    if let Pow(b, p) = &e {
        if **b == Const(Const::E) {
            if let Mul(v) = &**p {
                if v.len() == 2 {
                    for (a, l) in [(&v[0], &v[1]), (&v[1], &v[0])] {
                        if let Func(Func::Log, u) = l {
                            return pow((**u).clone(), a.clone());
                        }
                    }
                }
            }
        }
    }
    e
}

/// a function of tan(x) with roots tan(x)^(p/q): t = tan(x)^(1/q), x = atan(t^q),
/// dx = q t^(q-1)/(1 + t^(2q)) dt, a rational function of t
pub fn tan_root(e: &Expr, x: &str, integ: &dyn Fn(&Expr, &str) -> Option<Expr>) -> Option<Expr> {
    // pass 1: q = lcm of the denominators of the powers of tan(x); pass 2: tan(x)^n -> s^(n q)
    fn go(e: &Expr, x: &str, q: Option<i128>, acc: &mut i128) -> Option<Expr> {
        let tan_x = |u: &Expr| matches!(u, Expr::Func(Func::Tan, a) if matches!(&**a, Expr::Sym(s) if s == x));
        let s = || Expr::sym("s__");
        match e {
            Expr::Pow(b, k) if tan_x(b) => {
                let n = k.num()?;
                *acc = lcm(*acc, n.denom()?);
                Some(match q {
                    Some(q) => pow(s(), Expr::Num(n.mul(crate::num::Number::int(q)))),
                    None => Expr::zero(),
                })
            }
            _ if tan_x(e) => Some(match q {
                Some(q) => pow(s(), int(q)),
                None => Expr::zero(),
            }),
            Expr::Sym(v) if v == x => None,
            Expr::Add(v) => Some(add(v
                .iter()
                .map(|c| go(c, x, q, acc))
                .collect::<Option<_>>()?)),
            Expr::Mul(v) => Some(mul(v
                .iter()
                .map(|c| go(c, x, q, acc))
                .collect::<Option<_>>()?)),
            Expr::Pow(b, k) => Some(pow(go(b, x, q, acc)?, go(k, x, q, acc)?)),
            Expr::Func(f, a) => Some(func(*f, go(a, x, q, acc)?)),
            o if !o.contains_sym(x) => Some(o.clone()),
            _ => None,
        }
    }
    let mut q = 1;
    go(e, x, None, &mut q)?;
    if q < 2 || q > 8 {
        return None;
    }
    let g = go(e, x, Some(q), &mut 1)?;
    let ts = Expr::sym("s__");
    let jac = div(
        mul2(int(q), pow(ts.clone(), int(q - 1))),
        add2(Expr::one(), pow(ts.clone(), int(2 * q))),
    );
    let h = simplify(&mul2(g, jac));
    let r = integ(&h, "s__")?;
    let back = pow(func(Func::Tan, Expr::sym(x)), rat(1, q));
    Some(subst(&r, "s__", &back))
}

/// R(x)/sqrt(P(x)) with P a palindromic quartic (p_k = p_(4-k)) or an antipalindromic one
/// (p_k = (-1)^k p_(4-k)): u = x + 1/x or x - 1/x gives P = x^2 Q(u), and the integral
/// turns into one of S(u)/sqrt(Q(u)) when R x/(x^2 -+ 1) is a rational function S of u
pub fn reciprocal_sub(
    e: &Expr,
    x: &str,
    integ: &dyn Fn(&Expr, &str) -> Option<Expr>,
) -> Option<Expr> {
    let fs = match e {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    };
    let i = fs.iter().position(|f| matches!(f, Expr::Pow(b, k) if b.contains_sym(x) && k.num().is_some_and(|n| n == crate::num::Number::int(-1).div(crate::num::Number::int(2)).unwrap())))?;
    let Expr::Pow(pb, _) = &fs[i] else {
        return None;
    };
    let pc = cas::poly_coeffs(&calc::expand(pb), x)?;
    if pc.len() != 5 || pc.iter().any(|c| !c.symbols().is_empty()) {
        return None;
    }
    let r = mul(fs
        .iter()
        .enumerate()
        .filter(|(j, _)| *j != i)
        .map(|(_, f)| f.clone())
        .collect());
    if matches!(&r, Expr::Pow(_, k) if k.num().is_some_and(|n| !n.is_integer())) {
        return None;
    }
    let xs = Expr::sym(x);
    let us = Expr::sym("u__");
    for sigma in [1i128, -1] {
        let mirrored = (0..5).all(|k| {
            let s = if sigma == -1 && k % 2 == 1 { -1 } else { 1 };
            cas::is_zero(&sub(pc[k].clone(), mul2(int(s), pc[4 - k].clone())))
        });
        if !mirrored {
            continue;
        }
        // Q(u) = p4 (x^2 + 1/x^2) + p3 (x +- 1/x) + p2, x^2 + 1/x^2 = u^2 - 2 sigma
        let q = add(vec![
            mul2(pc[4].clone(), sub(pow(us.clone(), int(2)), int(2 * sigma))),
            mul2(pc[3].clone(), us.clone()),
            pc[2].clone(),
        ]);
        let t = simplify(&div(
            mul2(r.clone(), xs.clone()),
            sub(pow(xs.clone(), int(2)), int(sigma)),
        ));
        // S(u) = A(u)/B(u) from exact values at x = 2, 5/2, 3, ...
        let pts: Vec<(Expr, Expr)> = (0..12)
            .map(|j| {
                let xv = rat(4 + j, 2);
                let uv = simplify(&add2(xv.clone(), div(int(sigma), xv.clone())));
                (uv, simplify(&calc::subst(&t, x, &xv)))
            })
            .collect();
        if pts.iter().any(|(_, v)| v.num().is_none()) {
            continue;
        }
        let mut found = None;
        'deg: for total in 0..=6usize {
            for da in 0..=total.min(4) {
                let db = total - da;
                if db > 4 {
                    continue;
                }
                let names: Vec<String> = (0..=da)
                    .map(|k| format!("a__{}", k))
                    .chain((0..db).map(|k| format!("b__{}", k)))
                    .collect();
                let poly = |c: &str, d: usize, u: &Expr, lead: bool| -> Expr {
                    let mut ts: Vec<Expr> = (0..d + if lead { 0 } else { 1 })
                        .map(|k| {
                            mul2(
                                Expr::sym(&format!("{}__{}", c, k)),
                                pow(u.clone(), int(k as i128)),
                            )
                        })
                        .collect();
                    if lead {
                        ts.push(pow(u.clone(), int(d as i128)));
                    }
                    add(ts)
                };
                let eqs: Vec<Expr> = pts
                    .iter()
                    .take(names.len() + 3)
                    .map(|(u, v)| {
                        sub(
                            poly("a", da, u, false),
                            mul2(v.clone(), poly("b", db, u, true)),
                        )
                    })
                    .collect();
                let Ok(vals) = cas::solve_linear(&eqs, &names) else {
                    continue;
                };
                if vals.iter().any(|v| !v.symbols().is_empty()) {
                    continue;
                }
                let mut sfun = div(poly("a", da, &us, false), poly("b", db, &us, true));
                for (n, v) in names.iter().zip(&vals) {
                    sfun = calc::subst(&sfun, n, v);
                }
                let sfun = simplify(&sfun);
                let back =
                    calc::subst(&sfun, "u__", &add2(xs.clone(), div(int(sigma), xs.clone())));
                if crate::ode1::vanishes(&sub(back, t.clone())) {
                    found = Some(sfun);
                    break 'deg;
                }
            }
        }
        let Some(sfun) = found else { continue };
        let h = simplify(&div(sfun, sqrt(q.clone())));
        // a fresh start: the u-integral may need substitutions of its own
        let Some(res) = cas::antiderivative(&h, "u__").or_else(|| integ(&h, "u__")) else {
            continue;
        };
        // sqrt(Q(u)) is sqrt(P)/x on both sides of 0 (|x| would only be right for x > 0)
        let qe = calc::expand(&q);
        let w = div(sqrt((**pb).clone()), xs.clone());
        fn put_w(e: &Expr, qe: &Expr, w: &Expr) -> Expr {
            match e {
                Expr::Pow(b, k)
                    if calc::expand(b) == *qe && k.num().is_some_and(|n| n.denom() == Some(2)) =>
                {
                    pow(
                        w.clone(),
                        Expr::Num(k.num().unwrap().mul(crate::num::Number::int(2))),
                    )
                }
                o => o.map_children(&mut |c| put_w(c, qe, w)),
            }
        }
        let res = put_w(&res, &qe, &w);
        return Some(calc::subst(
            &res,
            "u__",
            &add2(xs.clone(), div(int(sigma), xs.clone())),
        ));
    }
    None
}

/// e^(c x + d) R(x) with R rational: R = polynomial + sum of B/(x - r)^m over the roots r
/// of its denominator (radicals allowed), and e^(c x)/(x - r)^m lowered to
/// e^(c r) expint(c (x - r)) by parts
pub fn exp_rational(
    e: &Expr,
    x: &str,
    integ: &dyn Fn(&Expr, &str) -> Option<Expr>,
) -> Option<Expr> {
    let v = factors(e);
    let pos = v
        .iter()
        .position(|f| matches!(f, Pow(b, _) if **b == Const(Const::E)))?;
    let Pow(_, arg) = &v[pos] else { return None };
    let (c, _) = linear(arg, x)?;
    let ex = v[pos].clone();
    let rest = mul(v
        .iter()
        .enumerate()
        .filter(|(j, _)| *j != pos)
        .map(|(_, f)| f.clone())
        .collect());
    let (q, pieces) = crate::laplace::partial_fractions(&rest, x).ok()?;
    if pieces.is_empty() {
        return None;
    }
    let xv = Expr::sym(x);
    let mut out = vec![];
    let qe = add(q
        .iter()
        .enumerate()
        .map(|(k, a)| mul2(Num(a.clone()), pow(xv.clone(), int(k as i128))))
        .collect());
    if !cas::is_zero(&qe) {
        out.push(integ(&calc::expand(&mul2(ex.clone(), qe)), x)?);
    }
    // the Laurent coefficients at each root of each factor
    let mut factors_seen: Vec<(Vec<Number>, u32)> = vec![];
    for p in &pieces {
        match factors_seen.iter_mut().find(|(f, _)| *f == p.factor) {
            Some(fm) => fm.1 = fm.1.max(p.power),
            None => factors_seen.push((p.factor.clone(), p.power)),
        }
    }
    let (n, d) = calc::num_den(&calc::together(&rest));
    for (fp, m) in factors_seen {
        if fp.len() > 5 {
            return None;
        }
        let co: Vec<Expr> = fp.iter().cloned().map(Num).collect();
        let roots = cas::poly_roots(&co).ok()?;
        if roots.len() + 1 != fp.len() || roots.iter().any(calc::has_decimal) {
            return None;
        }
        for r in roots {
            // G = (x - r)^m R: the denominator divided by (x - r)^m, synthetically
            let mut dc: Vec<Expr> = cas::poly_coeffs(&calc::expand(&d), x)?;
            for _ in 0..m {
                let k = dc.len() - 1;
                let mut quo = vec![Expr::zero(); k];
                let mut carry = Expr::zero();
                for i in (0..k).rev() {
                    carry = simplify(&add2(dc[i + 1].clone(), mul2(carry, r.clone())));
                    quo[i] = carry.clone();
                }
                let rem = simplify(&add2(dc[0].clone(), mul2(carry, r.clone())));
                if !cas::is_zero(&rem) {
                    return None;
                }
                dc = quo;
            }
            let qx = add(dc
                .iter()
                .enumerate()
                .map(|(k, a)| mul2(a.clone(), pow(xv.clone(), int(k as i128))))
                .collect());
            let mut g = div(n.clone(), qx);
            let mut fact = Number::one();
            for s in 0..m {
                // coefficient of 1/(x - r)^(m - s)
                let b = simplify(&div(subst(&g, x, &r), Num(fact.clone())));
                if !cas::is_zero(&b) {
                    out.push(mul2(b, exp_over_power(&ex, &c, &r, m - s, x)));
                }
                g = deriv(&g, x);
                fact = fact.mul(Number::int(s as i128 + 1));
            }
        }
    }
    Some(add(out))
}

/// antiderivative of e^u/(x - r)^m, u = c x + d:
/// -e^u/((m - 1)(x - r)^(m - 1)) + c/(m - 1) of the next lower power; m = 1: e^(u(r)) expint(c (x - r))
fn exp_over_power(ex: &Expr, c: &Expr, r: &Expr, m: u32, x: &str) -> Expr {
    let xr = sub(Expr::sym(x), r.clone());
    if m == 1 {
        let Pow(_, u) = ex else { unreachable!() };
        return mul2(
            exp(simplify(&subst(u, x, r))),
            crate::special::apply("expint", vec![simplify(&mul2(c.clone(), xr))]),
        );
    }
    let k = int(m as i128 - 1);
    add2(
        neg(div(ex.clone(), mul2(k.clone(), pow(xr, k.clone())))),
        mul2(div(c.clone(), k), exp_over_power(ex, c, r, m - 1, x)),
    )
}
