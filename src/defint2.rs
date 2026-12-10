//! More definite integrals that have no usable antiderivative:
//!
//! * Frullani: (f(a x) - f(b x))/x on [0, inf) is (f(0) - f(inf)) log(b/a);
//! * parameters under the integral: (x^a - x^b)/log(x) on [0, 1] is log((a+1)/(b+1));
//! * powers of -log(x) times x^q on [0, 1] (Gamma) and x^p (1 - x^n)^s on [0, 1] (Beta);
//! * Laplace transforms on [0, inf): e^(-s x) J0(b x) and e^(-s x) sin(b x)/x;
//! * the inverse substitutions x = sin t and x = tan t for asin(x) and atan(x);
//! * an even integrand on [0, inf) as half of the integral over the whole line;
//! * tan, cot, sec and csc written with sin and cos, and powers of sin and cos reduced
//!   to multiple angles, before the other rules are tried again.
//!
//! Every result is compared with the numeric value of the integral where there is one.

use crate::build::*;
use crate::calc::{self, simplify, subst};
use crate::cas;
use crate::cas_cmd::{definite, is_inf};
use crate::expr::{Const, Expr, Func};
use crate::numeric;

fn factors(e: &Expr) -> Vec<Expr> {
    match e {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    }
}

fn is_x(e: &Expr, x: &str) -> bool {
    matches!(e, Expr::Sym(s) if s == x)
}

fn number(e: &Expr) -> Option<f64> {
    if !e.symbols().is_empty() {
        return None;
    }
    let v = numeric::value(e);
    v.is_finite().then_some(v)
}

fn close(r: &Expr, q: &dyn Fn() -> Option<f64>) -> bool {
    let v = numeric::value(r);
    if !v.is_finite() {
        return false;
    }
    let Some(q) = q() else { return true };
    (v - q).abs() <= 1e-7 * (1.0 + q.abs())
}

/// the rules that need no recursion
pub fn rules(fx: &Expr, x: &str, a: &Expr, b: &Expr, q: &dyn Fn() -> Option<f64>) -> Option<Expr> {
    let r = frullani(fx, x, a, b)
        .or_else(|| log_parameter(fx, x, a, b))
        .or_else(|| log_gamma(fx, x, a, b))
        .or_else(|| beta_n(fx, x, a, b))
        .or_else(|| crate::defint3::table(fx, x, a, b))?;
    let r = simplify(&r);
    close(&r, q).then_some(r)
}

/// the rules that call the integrator again
pub fn rewrites(
    fx: &Expr,
    x: &str,
    a: &Expr,
    b: &Expr,
    depth: usize,
    q: &dyn Fn() -> Option<f64>,
) -> Option<Expr> {
    // long integrands only grow under these rewrites, and each one integrates again
    if depth >= 3 || crate::print::show(fx).len() > 120 {
        return None;
    }
    let tries: [&dyn Fn() -> Option<Expr>; 5] = [
        &|| reciprocal_tail(fx, x, a, b, depth),
        &|| inverse_sub(fx, x, a, b, depth),
        &|| even_half(fx, x, a, b, depth),
        &|| sin_cos_form(fx, x, a, b, depth),
        &|| reduce_powers(fx, x, a, b, depth),
    ];
    for t in tries {
        if let Some(r) = t() {
            let r = simplify(&r);
            if !crate::print::show(&r).contains('.') && close(&r, q) {
                return Some(r);
            }
        }
    }
    None
}

/// the coefficient c of the first c*x (no constant term) inside a function or power
fn scale_of(e: &Expr, x: &str) -> Option<Expr> {
    let mut found = None;
    fn walk(e: &Expr, x: &str, found: &mut Option<Expr>) {
        if found.is_some() {
            return;
        }
        let args: Vec<&Expr> = match e {
            Expr::Func(_, u) => vec![&**u],
            Expr::Apply(_, v) => v.iter().collect(),
            Expr::Pow(b, p) => vec![&**b, &**p],
            _ => vec![],
        };
        for u in &args {
            if let Some(c) = cas::poly_coeffs(u, x) {
                if c.len() == 2 && cas::is_zero(&c[0]) {
                    *found = Some(c[1].clone());
                    return;
                }
            }
        }
        e.map_children(&mut |c| {
            walk(c, x, found);
            c.clone()
        });
    }
    walk(e, x, &mut found);
    found
}

/// (f(a x) - f(b x))/x on [0, inf) = (f(0) - f(inf)) log(b/a)
fn frullani(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let g = simplify(&calc::expand(&mul2(fx.clone(), Expr::sym(x))));
    let Expr::Add(ts) = &g else { return None };
    if ts.len() != 2 {
        return None;
    }
    let (t1, t2) = (&ts[0], &ts[1]);
    let c1 = scale_of(t1, x)?;
    let c2 = scale_of(t2, x)?;
    let k = simplify(&div(c2.clone(), c1.clone()));
    if number(&k)? <= 0.0 || k.is_one() {
        return None;
    }
    // t1 at k x is -t2
    let moved = subst(t1, x, &mul2(k.clone(), Expr::sym(x)));
    if !cas::is_zero(&simplify(&add2(moved, t2.clone()))) {
        return None;
    }
    let f0 = cas::limit(t1, x, &cas::Point::At(Expr::zero(), cas::Side::Right)).ok()?;
    let finf = cas::limit(t1, x, &cas::Point::PosInf).ok()?;
    if is_inf(&f0) != 0
        || is_inf(&finf) != 0
        || !f0.symbols().is_empty()
        || !finf.symbols().is_empty()
    {
        return None;
    }
    Some(mul2(sub(f0, finf), func(Func::Log, k)))
}

/// (sum c_i x^(a_i))/log(x) on [0, 1] with sum c_i = 0: sum c_i log(a_i + 1)
fn log_parameter(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || !b.is_one() {
        return None;
    }
    let mut num = vec![];
    let mut has_log = false;
    for f in factors(fx) {
        match &f {
            Expr::Pow(l, p)
                if p.num().is_some_and(|n| n.is_minus_one())
                    && matches!(&**l, Expr::Func(Func::Log, u) if is_x(u, x)) =>
            {
                if has_log {
                    return None;
                }
                has_log = true;
            }
            _ => num.push(f),
        }
    }
    if !has_log {
        return None;
    }
    let n = calc::expand(&mul(num));
    let terms = match &n {
        Expr::Add(v) => v.clone(),
        o => vec![o.clone()],
    };
    let mut total = vec![];
    let mut csum = Expr::zero();
    for t in terms {
        let (c, v): (Vec<Expr>, Vec<Expr>) =
            factors(&t).into_iter().partition(|f| !f.contains_sym(x));
        let c = mul(c);
        let p = match v.len() {
            0 => Expr::zero(),
            1 => match &v[0] {
                f if is_x(f, x) => Expr::one(),
                Expr::Pow(bb, p) if is_x(bb, x) && !p.contains_sym(x) => (**p).clone(),
                _ => return None,
            },
            _ => return None,
        };
        if number(&p)? <= -1.0 {
            return None;
        }
        csum = add2(csum, c.clone());
        total.push(mul2(c, func(Func::Log, add2(p, Expr::one()))));
    }
    if !cas::is_zero(&simplify(&csum)) {
        return None;
    }
    Some(add(total))
}

/// (-log x)^p x^q on [0, 1] = Gamma(p+1)/(q+1)^(p+1)
fn log_gamma(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || !b.is_one() {
        return None;
    }
    let (mut p, mut q) = (None, Expr::zero());
    let mut c = vec![];
    for f in factors(fx) {
        let (base, e) = match &f {
            Expr::Pow(base, e) if !e.contains_sym(x) => ((**base).clone(), (**e).clone()),
            o => (o.clone(), Expr::one()),
        };
        if is_x(&base, x) {
            q = add2(q, e);
        } else if !base.contains_sym(x) {
            c.push(f);
        } else if cas::is_zero(&simplify(&add2(
            base.clone(),
            func(Func::Log, Expr::sym(x)),
        ))) && p.is_none()
        {
            p = Some(e);
        } else {
            return None;
        }
    }
    let p = simplify(&p?);
    let q = simplify(&q);
    if number(&p)?.fract() == 0.0 || number(&p)? <= -1.0 || number(&q)? <= -1.0 {
        return None;
    }
    let p1 = add2(p, Expr::one());
    Some(mul(vec![
        mul(c),
        crate::special::apply("gamma", vec![simplify(&p1)]),
        pow(add2(q, Expr::one()), neg(p1)),
    ]))
}

/// x^p (1 - x^n)^s on [0, 1] = Beta((p+1)/n, s+1)/n
fn beta_n(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || !b.is_one() {
        return None;
    }
    let (mut p, mut s, mut n) = (Expr::zero(), None, None);
    let mut c = vec![];
    for f in factors(fx) {
        let (base, e) = match &f {
            Expr::Pow(base, e) if !e.contains_sym(x) => ((**base).clone(), (**e).clone()),
            o => (o.clone(), Expr::one()),
        };
        if is_x(&base, x) {
            p = add2(p, e);
            continue;
        }
        if !base.contains_sym(x) {
            c.push(f);
            continue;
        }
        let co = cas::poly_coeffs(&calc::expand(&base), x)?;
        let deg = co.len() - 1;
        if deg < 3
            || !co[0].is_one()
            || !cas::is_zero(&add2(co[deg].clone(), Expr::one()))
            || co[1..deg].iter().any(|k| !cas::is_zero(k))
        {
            return None;
        }
        if s.is_some() {
            return None;
        }
        s = Some(e);
        n = Some(Expr::int(deg as i128));
    }
    let (s, n) = (simplify(&s?), n?);
    let p = simplify(&p);
    if number(&s)? <= -1.0 || number(&p)? <= -1.0 {
        return None;
    }
    let u = simplify(&div(add2(p, Expr::one()), n.clone()));
    let v = simplify(&add2(s, Expr::one()));
    let g = |e: Expr| crate::special::apply("gamma", vec![simplify(&e)]);
    Some(div(
        mul2(g(u.clone()), g(v.clone())),
        mul2(n, g(add2(u, v))),
    ))
}

/// e^(-s x) J0(b x) and e^(-s x) sin(b x)/x on [0, inf): exact table entries, tried
/// before any numeric work (the oscillating tail of J0 is slow to integrate numerically)
pub fn laplace_table(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let mut s = Expr::zero();
    let mut c = vec![];
    let mut kernel = None;
    let mut inv_x = false;
    for f in factors(fx) {
        match &f {
            Expr::Pow(e, p) if **e == Expr::Const(Const::E) && p.contains_sym(x) => {
                let co = cas::poly_coeffs(p, x)?;
                if co.len() != 2 || !cas::is_zero(&co[0]) {
                    return None;
                }
                s = add2(s, neg(co[1].clone()));
            }
            Expr::Pow(bb, p) if is_x(bb, x) && p.num().is_some_and(|n| n.is_minus_one()) => {
                inv_x = true
            }
            _ if !f.contains_sym(x) => c.push(f),
            _ if kernel.is_none() => kernel = Some(f.clone()),
            _ => return None,
        }
    }
    let s = simplify(&s);
    let sv = number(&s)?;
    let kern = kernel?;
    let arg_scale = |u: &Expr| -> Option<Expr> {
        let co = cas::poly_coeffs(u, x)?;
        (co.len() == 2 && cas::is_zero(&co[0])).then(|| co[1].clone())
    };
    let r = match (&kern, inv_x) {
        (Expr::Apply(name, v), false)
            if name == "besselj" && v.len() == 2 && v[0].is_zero() && sv >= 0.0 =>
        {
            let k = arg_scale(&v[1])?;
            pow(add2(pow(s, Expr::int(2)), pow(k, Expr::int(2))), rat(-1, 2))
        }
        (Expr::Func(Func::Sin, u), true) if sv > 0.0 => {
            let k = arg_scale(u)?;
            func(Func::Atan, div(k, s))
        }
        _ => return None,
    };
    Some(mul2(mul(c), r))
}

/// asin(x) or acos(x) in the integrand: x = sin t; atan(x): x = tan t
fn inverse_sub(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    let mut which = None;
    fn find(e: &Expr, x: &str, w: &mut Option<Func>) {
        if let Expr::Func(f @ (Func::Asin | Func::Atan), u) = e {
            if is_x(u, x) && w.is_none() {
                *w = Some(*f);
            }
        }
        e.map_children(&mut |c| {
            find(c, x, w);
            c.clone()
        });
    }
    find(fx, x, &mut which);
    let f = which?;
    let t = "\u{1d70f}";
    let tv = Expr::sym(t);
    let g = if f == Func::Asin {
        Func::Sin
    } else {
        Func::Tan
    };
    let xt = func(g, tv.clone());
    fn swap(e: &Expr, f: Func, x: &str, t: &Expr) -> Expr {
        if let Expr::Func(g, u) = e {
            if *g == f && is_x(u, x) {
                return t.clone();
            }
        }
        e.map_children(&mut |c| swap(c, f, x, t))
    }
    let body = subst(&swap(fx, f, x, &tv), x, &xt);
    let h = simplify(&mul2(body, calc::deriv(&xt, t)));
    if h.contains_sym(x) {
        return None;
    }
    let (ta, tb) = (simplify(&func(f, a.clone())), simplify(&func(f, b.clone())));
    let r = definite(&h, t, &ta, &tb, depth + 1).ok()?;
    (!r.contains_sym(t)).then_some(r)
}

/// an even integrand on [0, inf): half the integral over the whole line
fn even_half(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let m = subst(fx, x, &neg(Expr::sym(x)));
    if !cas::is_zero(&simplify(&sub(m, fx.clone()))) {
        return None;
    }
    let ninf = neg(Expr::sym("inf"));
    let whole = definite(fx, x, &ninf, b, depth + 1).ok()?;
    if crate::print::show(&whole).contains('.') {
        return None;
    }
    Some(div(whole, Expr::int(2)))
}

/// a log integrand on [1, inf): x -> 1/x brings it to [0, 1], where the series rules apply
fn reciprocal_tail(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    // only for the integral as typed: other rules map [0, 1] to [1, inf), and the two would alternate
    if depth != 0 || !a.is_one() || is_inf(b) != 1 || !fx.contains_func(Func::Log) {
        return None;
    }
    let xv = Expr::sym(x);
    let g = simplify(&div(
        subst(fx, x, &div(Expr::one(), xv.clone())),
        crate::build::pow(xv, Expr::int(2)),
    ));
    let r = definite(&g, x, &Expr::zero(), &Expr::one(), depth + 1).ok()?;
    (!crate::print::show(&r).contains('.')).then_some(r)
}

/// tan, cot, sec, csc as quotients of sin and cos
fn sin_cos_form(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    fn has_tan(e: &Expr) -> bool {
        let mut f = false;
        fn walk(e: &Expr, f: &mut bool) {
            if matches!(e, Expr::Func(Func::Tan, _)) {
                *f = true;
            }
            e.map_children(&mut |c| {
                walk(c, f);
                c.clone()
            });
        }
        walk(e, &mut f);
        f
    }
    if !has_tan(fx) {
        return None;
    }
    fn rw(e: &Expr) -> Expr {
        let e = e.map_children(&mut |c| rw(c));
        if let Expr::Func(Func::Tan, u) = &e {
            return div(
                func(Func::Sin, (**u).clone()),
                func(Func::Cos, (**u).clone()),
            );
        }
        e
    }
    let g = rw(fx);
    definite(&g, x, a, b, depth + 1).ok()
}

/// cos(x)^2/(1 + x^2) = (1 + cos(2 x))/(2 (1 + x^2)): powers of sin and cos as multiple
/// angles, then term by term
fn reduce_powers(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    let g = calc::expand(&crate::extra_cmd::trig_reduce(fx));
    if g == *fx || !matches!(g, Expr::Add(_)) {
        return None;
    }
    let Expr::Add(ts) = &g else { return None };
    let mut out = vec![];
    for t in ts {
        let r = definite(t, x, a, b, depth + 1).ok()?;
        if crate::print::show(&r).contains('.') {
            return None;
        }
        out.push(r);
    }
    Some(add(out))
}
