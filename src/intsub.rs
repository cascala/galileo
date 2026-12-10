//! The substitutions of a calculus course that turn an integrand into a
//! rational function or a trigonometric polynomial:
//!
//! * rational functions of sin and cos of one angle: u = sin (odd in cos),
//!   u = cos (odd in sin), u = tan (even in both), so sec(x)^3 and
//!   1/(sin(x) cos(x)) are found;
//! * square roots of a quadratic, after completing the square: x = s sin t
//!   for sqrt(k - (x+h)^2), x = s sinh t for sqrt((x+h)^2 + k) and
//!   x = s cosh t for sqrt((x+h)^2 - k), back-substituted to x.
//!
//! Every result is checked by differentiation in [`crate::cas`].

use crate::build::*;
use crate::calc::{self, simplify, subst};
use crate::cas;
use crate::expr::{Expr, Func};
use crate::numeric;
use Expr::*;

const U: &str = "\u{1d462}"; // names the user can't type
const SS: &str = "\u{1d460}";
const CC: &str = "\u{1d450}";

/// the common argument of every sin, cos and tan in e, if x only appears there
fn trig_arg(e: &Expr, x: &str, arg: &mut Option<Expr>) -> bool {
    match e {
        Func(Func::Sin | Func::Cos | Func::Tan, a) if a.contains_sym(x) => match arg {
            Some(b) if b != &**a => false,
            _ => {
                *arg = Some((**a).clone());
                true
            }
        },
        Sym(s) if s == x => false,
        _ => {
            let mut ok = true;
            e.map_children(&mut |c| {
                if ok && !trig_arg(c, x, arg) {
                    ok = false;
                }
                c.clone()
            });
            ok
        }
    }
}

/// sin(u) -> s, cos(u) -> c, tan(u) -> s/c
fn to_sc(e: &Expr, u: &Expr) -> Expr {
    match e {
        Func(f, a) if **a == *u => match f {
            Func::Sin => Expr::sym(SS),
            Func::Cos => Expr::sym(CC),
            Func::Tan => div(Expr::sym(SS), Expr::sym(CC)),
            _ => e.map_children(&mut |c| to_sc(c, u)),
        },
        _ => e.map_children(&mut |c| to_sc(c, u)),
    }
}

fn odd_in(f: &Expr, v: &str) -> bool {
    let flipped = subst(f, v, &neg(Expr::sym(v)));
    cas::is_zero(&simplify(&add2(flipped, f.clone())))
}

fn even_in(f: &Expr, v: &str) -> bool {
    let flipped = subst(f, v, &neg(Expr::sym(v)));
    cas::is_zero(&simplify(&sub(flipped, f.clone())))
}

/// rational functions of sin and cos of one angle a x + b
pub fn trig_rational(
    e: &Expr,
    x: &str,
    integ: &dyn Fn(&Expr, &str) -> Option<Expr>,
) -> Option<Expr> {
    let mut arg = None;
    if !trig_arg(e, x, &mut arg) {
        return None;
    }
    let u = arg?;
    let c = cas::poly_coeffs(&u, x)?;
    if c.len() != 2 {
        return None;
    }
    let a = c[1].clone();
    let f = simplify(&to_sc(e, &u));
    if f.contains_sym(x) {
        return None;
    }
    let t = Expr::sym(U);
    let one = Expr::one();
    // (integrand in t, back substitution for t)
    let (g, back) = if odd_in(&f, SS) {
        let h = div(f.clone(), Expr::sym(SS));
        let h = subst(
            &subst(&h, CC, &t),
            SS,
            &sqrt(sub(one.clone(), pow(t.clone(), Expr::int(2)))),
        );
        (neg(div(h, a.clone())), func(Func::Cos, u.clone()))
    } else if odd_in(&f, CC) {
        let h = div(f.clone(), Expr::sym(CC));
        let h = subst(
            &subst(&h, SS, &t),
            CC,
            &sqrt(sub(one.clone(), pow(t.clone(), Expr::int(2)))),
        );
        (div(h, a.clone()), func(Func::Sin, u.clone()))
    } else if even_in(&f, SS) && even_in(&f, CC) {
        let r = sqrt(add2(one.clone(), pow(t.clone(), Expr::int(2))));
        let h = subst(
            &subst(&f, SS, &div(t.clone(), r.clone())),
            CC,
            &div(one.clone(), r),
        );
        (
            div(h, mul2(a.clone(), add2(one, pow(t.clone(), Expr::int(2))))),
            func(Func::Tan, u.clone()),
        )
    } else {
        // t = tan(u/2): sin = 2t/(1+t^2), cos = (1-t^2)/(1+t^2), du = 2 dt/(1+t^2)
        let d = add2(one.clone(), pow(t.clone(), Expr::int(2)));
        let h = subst(
            &subst(&f, SS, &div(mul2(Expr::int(2), t.clone()), d.clone())),
            CC,
            &div(sub(one, pow(t.clone(), Expr::int(2))), d.clone()),
        );
        (
            div(mul2(Expr::int(2), h), mul2(a.clone(), d)),
            func(Func::Tan, div(u.clone(), Expr::int(2))),
        )
    };
    let g = simplify(&calc::together(&simplify(&g)));
    if g.contains_sym(x) || has_sqrt_of(&g, U) {
        return None;
    }
    let r = integ(&g, U)?;
    Some(positive_logs(&subst(&r, U, &back), x))
}

fn has_sqrt_of(e: &Expr, v: &str) -> bool {
    let mut found = false;
    fn walk(e: &Expr, v: &str, found: &mut bool) {
        if let Pow(b, p) = e {
            if b.contains_sym(v) && p.num().is_some_and(|n| !n.is_integer()) {
                *found = true;
            }
        }
        e.map_children(&mut |c| {
            walk(c, v, found);
            c.clone()
        });
    }
    walk(e, v, &mut found);
    found
}

/// log(w) with w < 0 wherever it is defined becomes log(-w): the same
/// derivative, and real where the integrand is
pub fn positive_logs(e: &Expr, x: &str) -> Expr {
    let e = e.map_children(&mut |c| positive_logs(c, x));
    if let Func(Func::Log, w) = &e {
        let c = numeric::compile(w, &[x]);
        let mut neg_seen = 0;
        let mut pos_seen = 0;
        for k in 0..40 {
            let xv = -3.9 + 0.2 * k as f64 + 0.013;
            let v = numeric::run(&c, &[xv]);
            if v.is_finite() {
                if v < 0.0 {
                    neg_seen += 1;
                } else if v > 0.0 {
                    pos_seen += 1;
                }
            }
        }
        if neg_seen > 0 && pos_seen == 0 {
            return func(Func::Log, calc::expand(&neg((**w).clone())));
        }
    }
    e
}

/// sinh(m t), cosh(m t) with a whole m >= 2 in terms of sinh(t), cosh(t)
fn hyp_expand(e: &Expr, t: &str) -> Expr {
    let e = e.map_children(&mut |c| hyp_expand(c, t));
    if let Func(f @ (Func::Sinh | Func::Cosh), a) = &e {
        if let Some(c) = cas::poly_coeffs(a, t) {
            if c.len() == 2 && cas::is_zero(&c[0]) {
                if let Some(m) = c[1].num().and_then(|n| n.as_int()).filter(|m| *m >= 2) {
                    let tv = Expr::sym(t);
                    let (s1, c1) = (func(Func::Sinh, tv.clone()), func(Func::Cosh, tv.clone()));
                    let (mut s, mut cc) = (s1.clone(), c1.clone());
                    for _ in 1..m {
                        let ns = add2(mul2(s.clone(), c1.clone()), mul2(cc.clone(), s1.clone()));
                        let nc = add2(mul2(cc.clone(), c1.clone()), mul2(s.clone(), s1.clone()));
                        s = calc::expand(&ns);
                        cc = calc::expand(&nc);
                    }
                    return if *f == Func::Sinh { s } else { cc };
                }
            }
        }
    }
    e
}

/// the quadratic q under every half-integer power in e (all the same one)
fn root_quadratic(e: &Expr, x: &str, q: &mut Option<Expr>) -> bool {
    match e {
        Pow(b, p)
            if b.contains_sym(x) && p.num().is_some_and(|n| n.is_exact() && !n.is_integer()) =>
        {
            let n = p.num().unwrap();
            if n.mul(crate::num::Number::int(2)).as_int().is_none() {
                return false;
            }
            let bx = calc::expand(b);
            match cas::poly_coeffs(&bx, x) {
                Some(c) if c.len() == 3 => {}
                _ => return false,
            }
            match q {
                Some(other) if !cas::is_zero(&sub(other.clone(), bx.clone())) => false,
                _ => {
                    *q = Some(bx);
                    true
                }
            }
        }
        _ => {
            let mut ok = true;
            e.map_children(&mut |c| {
                if ok && !root_quadratic(c, x, q) {
                    ok = false;
                }
                c.clone()
            });
            ok
        }
    }
}

/// replace q^(m/2) by w^m in e (q compared after expansion)
fn replace_root(e: &Expr, q: &Expr, w: &Expr) -> Expr {
    if let Pow(b, p) = e {
        if let Some(n) = p.num().filter(|n| !n.is_integer()) {
            if cas::is_zero(&sub(calc::expand(b), q.clone())) {
                let m = n.mul(crate::num::Number::int(2));
                return pow(w.clone(), Num(m));
            }
        }
    }
    e.map_children(&mut |c| replace_root(c, q, w))
}

/// integrands with sqrt(c2 x^2 + c1 x + c0): trigonometric or hyperbolic substitution
pub fn root_quadratic_sub(
    e: &Expr,
    x: &str,
    integ: &dyn Fn(&Expr, &str) -> Option<Expr>,
) -> Option<Expr> {
    let mut q = None;
    if !root_quadratic(e, x, &mut q) {
        return None;
    }
    let q = q?;
    let c = cas::poly_coeffs(&q, x)?;
    let (c0, c1, c2) = (c[0].clone(), c[1].clone(), c[2].clone());
    let v2 = numeric::value(&c2);
    // q = c2 (x + h)^2 + k
    let h = simplify(&div(c1.clone(), mul2(Expr::int(2), c2.clone())));
    let k = simplify(&sub(
        c0,
        div(pow(c1, Expr::int(2)), mul2(Expr::int(4), c2.clone())),
    ));
    // a symbolic coefficient decides its sign by the assumptions: with assume(a > 0),
    // 1/(u^2 + a^2)^(3/2) is integrated by u = a sinh t
    let by_sign = |e: &Expr, v: f64| {
        if v.is_finite() {
            v
        } else {
            crate::assume::sign(e).map_or(f64::NAN, |s| s as f64)
        }
    };
    let v2 = by_sign(&c2, v2);
    let kv = by_sign(&k, numeric::value(&k));
    if !v2.is_finite() || !kv.is_finite() || v2 == 0.0 || kv == 0.0 {
        return None;
    }
    let tv = Expr::sym(U);
    let xv = Expr::sym(x);
    let shifted = add2(xv.clone(), h.clone());
    // (x + h = s * f(t), sqrt(q) = r * g(t), dx = s f'(t) dt, (f, g, inverse))
    let (f, g, inv) = if v2 < 0.0 && kv > 0.0 {
        (Func::Sin, Func::Cos, Func::Asin)
    } else if v2 > 0.0 && kv > 0.0 {
        (Func::Sinh, Func::Cosh, Func::Asinh)
    } else if v2 > 0.0 && kv < 0.0 {
        (Func::Cosh, Func::Sinh, Func::Acosh)
    } else {
        return None;
    };
    let ratio = simplify(&div(k.clone(), c2.clone()));
    let s = cas::rsqrt(&if kv * v2 < 0.0 {
        simplify(&neg(ratio))
    } else {
        ratio
    });
    let r = cas::rsqrt(&simplify(&if kv > 0.0 {
        k.clone()
    } else {
        neg(k.clone())
    }));
    let r_back = r.clone();
    let ft = func(f, tv.clone());
    let gt = func(g, tv.clone());
    let xt = sub(mul2(s.clone(), ft.clone()), h.clone());
    let body = replace_root(e, &q, &mul2(r.clone(), gt.clone()));
    let body = subst(&body, x, &xt);
    let dx = mul2(s.clone(), calc::deriv(&ft, U));
    let g_int = simplify(&mul2(body, dx));
    if g_int.contains_sym(x) {
        return None;
    }
    let tan_half = || {
        // a rational function of sin t and cos t that the plain rules miss
        let tt = "\u{1d461}";
        let r = trig_rational(&subst(&g_int, U, &Expr::sym(tt)), tt, integ)?;
        Some(subst(&r, tt, &tv))
    };
    let res = match integ(&g_int, U).or_else(|| if f == Func::Sin { tan_half() } else { None }) {
        Some(r) => r,
        None if f != Func::Sin => {
            // a rational function of sinh t and cosh t: w = e^t, and e^t = f(t) + g(t)
            let tt = "\u{1d461}";
            let r = exp_rational(&subst(&g_int, U, &Expr::sym(tt)), tt, integ)?;
            let et = add2(
                div(shifted.clone(), s.clone()),
                div(sqrt(q.clone()), r_back.clone()),
            );
            let r = replace_exp(&r, tt, &et);
            if r.contains_sym(tt) {
                return None;
            }
            return Some(positive_logs(&r, x));
        }
        None => return None,
    };
    // back to x: expand multiple angles, then f(t) = (x+h)/s, g(t) = sqrt(q)/r, t = inverse
    let res = if f == Func::Sin {
        crate::extra_cmd::trig_expand(&res)
    } else {
        hyp_expand(&res, U)
    };
    let root = sqrt(q.clone());
    let fx = div(shifted.clone(), s.clone());
    let gx = div(root, r);
    let back = replace_fn(&res, f, &tv, &fx);
    let back = replace_fn(&back, g, &tv, &gx);
    let back = if f == Func::Sin {
        replace_fn(&back, Func::Tan, &tv, &div(fx.clone(), gx.clone()))
    } else {
        replace_fn(&back, Func::Tanh, &tv, &div(fx.clone(), gx.clone()))
    };
    let back = subst(&back, U, &func(inv, fx));
    if back.contains_sym(U) {
        return None;
    }
    Some(positive_logs(&back, x))
}

fn replace_fn(e: &Expr, f: Func, t: &Expr, by: &Expr) -> Expr {
    if let Func(g, a) = e {
        if *g == f && **a == *t {
            return by.clone();
        }
    }
    e.map_children(&mut |c| replace_fn(c, f, t, by))
}

/// x-coefficients of every exp and hyperbolic argument; false if x appears elsewhere
fn exp_coeffs(e: &Expr, x: &str, out: &mut Vec<crate::num::Number>) -> bool {
    let lin = |a: &Expr, out: &mut Vec<crate::num::Number>| -> bool {
        match cas::poly_coeffs(a, x) {
            Some(c) if c.len() == 2 && !c[0].contains_sym(x) => {
                match c[1].num().filter(|n| n.is_exact()) {
                    Some(n) => {
                        out.push(n.clone());
                        true
                    }
                    None => false,
                }
            }
            _ => false,
        }
    };
    match e {
        Pow(b, p) if **b == Const(crate::expr::Const::E) && p.contains_sym(x) => lin(p, out),
        Func(Func::Sinh | Func::Cosh | Func::Tanh, a) if a.contains_sym(x) => lin(a, out),
        Sym(s) if s == x => false,
        _ => {
            let mut ok = true;
            e.map_children(&mut |c| {
                if ok && !exp_coeffs(c, x, out) {
                    ok = false;
                }
                c.clone()
            });
            ok
        }
    }
}

fn to_w(e: &Expr, x: &str, a0: &crate::num::Number, w: &Expr) -> Expr {
    let ew = |a: &Expr, sign: i128| -> Expr {
        // e^(sign (c x + d)) = e^(sign d) w^(sign c/a0)
        let c = cas::poly_coeffs(a, x).unwrap();
        let m = c[1]
            .num()
            .unwrap()
            .div(a0)
            .unwrap()
            .mul(crate::num::Number::int(sign));
        mul2(
            exp(mul2(Expr::int(sign), c[0].clone())),
            pow(w.clone(), Num(m)),
        )
    };
    match e {
        Pow(b, p) if **b == Const(crate::expr::Const::E) && p.contains_sym(x) => ew(p, 1),
        Func(f @ (Func::Sinh | Func::Cosh | Func::Tanh), a) if a.contains_sym(x) => {
            let (p, m) = (ew(a, 1), ew(a, -1));
            match f {
                Func::Sinh => div(sub(p, m), Expr::int(2)),
                Func::Cosh => div(add2(p, m), Expr::int(2)),
                _ => div(sub(p.clone(), m.clone()), add2(p, m)),
            }
        }
        _ => e.map_children(&mut |c| to_w(c, x, a0, w)),
    }
}

/// rational functions of e^(a x) (sinh, cosh and tanh included): w = e^(a x)
pub fn exp_rational(
    e: &Expr,
    x: &str,
    integ: &dyn Fn(&Expr, &str) -> Option<Expr>,
) -> Option<Expr> {
    use crate::num::Number;
    let mut cs = vec![];
    if !exp_coeffs(e, x, &mut cs) || cs.is_empty() {
        return None;
    }
    // a0 = gcd of the coefficients (as rationals)
    let mut num = 0i128;
    let mut den = 1i128;
    for c in &cs {
        let (p, q) = (c.numer()?.abs(), c.denom()?);
        num = gcd(num, p);
        den = den / gcd(den, q) * q;
    }
    if num == 0 {
        return None;
    }
    let a0 = Number::rat(num, den)?;
    let w = Expr::sym(U);
    let body = to_w(e, x, &a0, &w);
    if body.contains_sym(x) {
        return None;
    }
    let g = simplify(&calc::together(&simplify(&div(
        body,
        mul2(Num(a0.clone()), w.clone()),
    ))));
    let r = integ(&g, U)?;
    Some(positive_logs(
        &subst(&r, U, &exp(mul2(Num(a0), Expr::sym(x)))),
        x,
    ))
}

fn gcd(a: i128, b: i128) -> i128 {
    let (mut a, mut b) = (a.abs(), b.abs());
    while b != 0 {
        let t = a % b;
        a = b;
        b = t;
    }
    a
}

/// e^(m t) -> et^m
fn replace_exp(e: &Expr, t: &str, et: &Expr) -> Expr {
    if let Pow(b, p) = e {
        if **b == Const(crate::expr::Const::E) && p.contains_sym(t) {
            if let Some(c) = cas::poly_coeffs(p, t) {
                if c.len() == 2 && !c[0].contains_sym(t) {
                    return mul2(exp(c[0].clone()), pow(et.clone(), c[1].clone()));
                }
            }
        }
    }
    e.map_children(&mut |c| replace_exp(c, t, et))
}

/// explain = "teach": which of these substitutions fits e, in words
pub fn explain(e: &Expr, x: &str) -> Option<String> {
    use crate::print::show;
    let mut arg = None;
    if trig_arg(e, x, &mut arg) {
        if let Some(u) = arg {
            let f = simplify(&to_sc(e, &u));
            if !f.contains_sym(x) {
                let u_s = show(&u);
                return Some(if odd_in(&f, SS) {
                    format!(
                        "a rational function of sin({u_s}) and cos({u_s}) that is odd in sin: substitute t = cos({u_s}), so dt = −sin({u_s}) d{x} and sin^2 = 1 − t^2; what is left is a rational function of t, split into partial fractions, then t = cos({u_s}) is put back."
                    )
                } else if odd_in(&f, CC) {
                    format!(
                        "a rational function of sin({u_s}) and cos({u_s}) that is odd in cos: substitute t = sin({u_s}), so dt = cos({u_s}) d{x} and cos^2 = 1 − t^2; what is left is a rational function of t, split into partial fractions, then t = sin({u_s}) is put back."
                    )
                } else if even_in(&f, SS) && even_in(&f, CC) {
                    format!(
                        "a rational function of sin({u_s}) and cos({u_s}) that is even in both: substitute t = tan({u_s}), with sin^2 = t^2/(1 + t^2), cos^2 = 1/(1 + t^2) and d{x} = dt/(1 + t^2); integrate the rational function of t and put t = tan({u_s}) back."
                    )
                } else {
                    format!(
                        "a rational function of sin({u_s}) and cos({u_s}): the half-angle substitution t = tan({u_s}/2) gives sin = 2t/(1 + t^2), cos = (1 − t^2)/(1 + t^2) and d{x} = 2 dt/(1 + t^2), a rational function of t; integrate it and put t = tan({u_s}/2) back."
                    )
                });
            }
        }
    }
    let mut cs = vec![];
    if exp_coeffs(e, x, &mut cs) && !cs.is_empty() {
        return Some(format!(
            "a rational function of e^(k·{x}) (sinh and cosh are sums of exponentials): substitute w = e^(k·{x}), so d{x} = dw/(k·w), integrate the rational function of w by partial fractions, and put w back."
        ));
    }
    let mut q = None;
    if root_quadratic(e, x, &mut q) {
        let q = q?;
        let c = cas::poly_coeffs(&q, x)?;
        let v2 = numeric::value(&c[2]);
        let h = simplify(&div(c[1].clone(), mul2(Expr::int(2), c[2].clone())));
        let k = simplify(&sub(
            c[0].clone(),
            div(
                pow(c[1].clone(), Expr::int(2)),
                mul2(Expr::int(4), c[2].clone()),
            ),
        ));
        let kv = numeric::value(&k);
        let shift = if cas::is_zero(&h) {
            x.to_string()
        } else {
            show(&add2(Expr::sym(x), h))
        };
        let square = if cas::is_zero(&c[1]) {
            String::new()
        } else {
            format!(
                "Complete the square: {} = {}·({shift})^2 + {}. ",
                show(&q),
                show(&c[2]),
                show(&k)
            )
        };
        let (sub_s, id) = if v2 < 0.0 && kv > 0.0 {
            (
                "s·sin(t)",
                "1 − sin^2 = cos^2, so the root becomes a multiple of cos(t)",
            )
        } else if v2 > 0.0 && kv > 0.0 {
            (
                "s·sinh(t)",
                "1 + sinh^2 = cosh^2, so the root becomes a multiple of cosh(t)",
            )
        } else {
            (
                "s·cosh(t)",
                "cosh^2 − 1 = sinh^2, so the root becomes a multiple of sinh(t)",
            )
        };
        return Some(format!(
            "a square root of a quadratic: trigonometric substitution. {square}Put {shift} = {sub_s} with s chosen so that {id}. The integral in t is a trigonometric (or hyperbolic) one; after it, write sin(2t) = 2 sin(t) cos(t) and the like, and put t back with the inverse function."
        ));
    }
    None
}

/// a square root of an exact rational, if it is one (sqrt(9/4) = 3/2)
fn exact_sqrt(e: &Expr) -> Option<Expr> {
    let n = e.num().filter(|n| n.is_exact() && !n.is_negative())?;
    let (p, q) = (n.numer()?, n.denom()?);
    let r = |v: i128| -> Option<i128> {
        let s = (v as f64).sqrt().round() as i128;
        (s - 1..=s + 1).find(|t| *t >= 0 && t * t == v)
    };
    Some(div(Expr::int(r(p)?), Expr::int(r(q)?)))
}

/// Euler's substitutions for R(x, sqrt(c2 x^2 + c1 x + c0)): the integrand becomes a
/// rational function of t.
///
/// * c2 > 0: sqrt(q) = t - sqrt(c2) x
/// * c0 > 0: sqrt(q) = x t + sqrt(c0)
/// * q = c2 (x - a)(x - b) with real roots: sqrt(q) = t (x - a)
///
/// The first one whose square roots are rational is taken, so that the rational
/// integral in t has rational coefficients.
pub fn euler_sub(e: &Expr, x: &str, integ: &dyn Fn(&Expr, &str) -> Option<Expr>) -> Option<Expr> {
    let mut q = None;
    if !root_quadratic(e, x, &mut q) {
        return None;
    }
    let q = q?;
    let c = cas::poly_coeffs(&q, x)?;
    let (c0, c1, c2) = (c[0].clone(), c[1].clone(), c[2].clone());
    if [&c0, &c1, &c2]
        .iter()
        .any(|v| !v.num().is_some_and(|n| n.is_exact()))
    {
        return None;
    }
    let t = Expr::sym(U);
    let xv = Expr::sym(x);
    let two = Expr::int(2);
    let t2 = pow(t.clone(), two.clone());
    let root = sqrt(q.clone());
    // (x(t), sqrt(q) as a function of t, t back in terms of x)
    let mut cands: Vec<(Expr, Expr, Expr)> = vec![];
    let v2 = numeric::value(&c2);
    let v0 = numeric::value(&c0);
    if v2 > 0.0 {
        if let Some(s) = exact_sqrt(&c2) {
            let xt = div(
                sub(t2.clone(), c0.clone()),
                add2(c1.clone(), mul(vec![two.clone(), s.clone(), t.clone()])),
            );
            let w = sub(t.clone(), mul2(s.clone(), xt.clone()));
            cands.push((xt, w, add2(root.clone(), mul2(s, xv.clone()))));
        }
    }
    if v0 > 0.0 {
        if let Some(r) = exact_sqrt(&c0) {
            let xt = div(
                sub(mul(vec![two.clone(), r.clone(), t.clone()]), c1.clone()),
                sub(c2.clone(), t2.clone()),
            );
            let w = add2(mul2(xt.clone(), t.clone()), r.clone());
            cands.push((xt, w, div(sub(root.clone(), r), xv.clone())));
        }
    }
    let disc = simplify(&sub(
        pow(c1.clone(), two.clone()),
        mul(vec![Expr::int(4), c2.clone(), c0.clone()]),
    ));
    if numeric::value(&disc) > 0.0 {
        if let Some(sd) = exact_sqrt(&disc) {
            // roots a, b of q
            let a = simplify(&div(
                sub(neg(c1.clone()), sd.clone()),
                mul2(two.clone(), c2.clone()),
            ));
            let b = simplify(&div(
                add2(neg(c1.clone()), sd),
                mul2(two.clone(), c2.clone()),
            ));
            let xt = div(
                sub(mul2(c2.clone(), b), mul2(a.clone(), t2.clone())),
                sub(c2.clone(), t2.clone()),
            );
            let w = mul2(t.clone(), sub(xt.clone(), a.clone()));
            cands.push((xt, w, div(root.clone(), sub(xv.clone(), a))));
        }
    }
    for (xt, w, back) in cands {
        let body = replace_root(e, &q, &w);
        let body = subst(&body, x, &xt);
        let dx = calc::deriv(&xt, U);
        let g = simplify(&calc::together(&simplify(&mul2(body, dx))));
        if g.contains_sym(x) || has_sqrt_of(&g, U) {
            continue;
        }
        if let Some(r) = integ(&g, U) {
            let r = subst(&r, U, &back);
            if !r.contains_sym(U) {
                return Some(positive_logs(&r, x));
            }
        }
    }
    None
}
