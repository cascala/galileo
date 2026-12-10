//! Definite integrals with no elementary antiderivative, or whose antiderivative is
//! awkward at the ends: Beta and Gamma integrals (with powers of log x), log sin and
//! log cos over a quarter period, the Gaussian times a cosine, x^p/(x^q + d) over
//! [0, inf), and the transformations x = tan t, x -> 1/x and integration by parts.
//! Every result is checked against the numeric value of the integral.

use crate::build::*;
use crate::calc::{self, deriv, simplify, subst};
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

fn pi() -> Expr {
    Expr::Const(Const::Pi)
}

fn gamma(e: Expr) -> Expr {
    crate::special::apply("gamma", vec![simplify(&e)])
}

fn number(e: &Expr) -> Option<f64> {
    if !e.symbols().is_empty() {
        return None;
    }
    let v = numeric::value(e);
    v.is_finite().then_some(v)
}

/// x^p as (p) for a factor x or x^p
fn x_power(f: &Expr, x: &str) -> Option<Expr> {
    match f {
        _ if is_x(f, x) => Some(Expr::one()),
        Expr::Pow(b, p) if is_x(b, x) && !p.contains_sym(x) => Some((**p).clone()),
        _ => None,
    }
}

fn close(r: &Expr, q: &dyn Fn() -> Option<f64>) -> bool {
    let Some(q) = q() else { return true };
    let v = numeric::value(r);
    v.is_finite() && (v - q).abs() <= 1e-8 * (1.0 + q.abs())
}

/// The pattern rules: Some(value) when the integrand has one of the shapes
pub fn patterns(
    fx: &Expr,
    x: &str,
    a: &Expr,
    b: &Expr,
    q: &dyn Fn() -> Option<f64>,
) -> Option<Expr> {
    let r = beta(fx, x, a, b)
        .or_else(|| trig_beta(fx, x, a, b))
        .or_else(|| mellin(fx, x, a, b))
        .or_else(|| log_trig(fx, x, a, b))
        .or_else(|| gauss_cos(fx, x, a, b))
        .or_else(|| power_over_power(fx, x, a, b))
        .or_else(|| exp_series(fx, x, a, b))?;
    let r = simplify(&r);
    close(&r, q).then_some(r)
}

/// x^p (b - x)^s on [0, b]: b^(p+s+1) Gamma(p+1) Gamma(s+1) / Gamma(p+s+2)
fn beta(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 0 || b.contains_sym(x) {
        return None;
    }
    let (mut p, mut s) = (Expr::zero(), Expr::zero());
    let mut c = vec![];
    for f in factors(fx) {
        if let Some(e) = x_power(&f, x) {
            p = add2(p, e);
            continue;
        }
        let (base, e) = match &f {
            Expr::Pow(base, e) if !e.contains_sym(x) => ((**base).clone(), (**e).clone()),
            o => (o.clone(), Expr::one()),
        };
        if !base.contains_sym(x) {
            c.push(f);
            continue;
        }
        let co = cas::poly_coeffs(&calc::expand(&base), x)?;
        if co.len() != 2
            || !cas::is_zero(&add2(co[1].clone(), Expr::one()))
            || !cas::is_zero(&sub(co[0].clone(), b.clone()))
        {
            return None;
        }
        s = add2(s, e);
    }
    let (p, s) = (simplify(&p), simplify(&s));
    if cas::is_zero(&s) {
        return None;
    }
    if number(&p)? <= -1.0 || number(&s)? <= -1.0 {
        return None;
    }
    // whole powers: the polynomial antiderivative is just as good
    if number(&p)?.fract() == 0.0 && number(&s)?.fract() == 0.0 {
        return None;
    }
    let p1 = add2(p.clone(), Expr::one());
    let s1 = add2(s.clone(), Expr::one());
    Some(mul(vec![
        mul(c),
        pow(b.clone(), add2(p1.clone(), s.clone())),
        gamma(p1.clone()),
        gamma(s1.clone()),
        pow(gamma(add2(p1, s1)), Expr::int(-1)),
    ]))
}

/// sin(x)^p cos(x)^s on [0, pi/2]: Gamma((p+1)/2) Gamma((s+1)/2) / (2 Gamma((p+s)/2 + 1))
fn trig_beta(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || !cas::is_zero(&sub(b.clone(), div(pi(), Expr::int(2)))) {
        return None;
    }
    let (mut p, mut s) = (Expr::zero(), Expr::zero());
    let mut c = vec![];
    for f in factors(fx) {
        let (base, e) = match &f {
            Expr::Pow(base, e) if !e.contains_sym(x) => ((**base).clone(), (**e).clone()),
            o => (o.clone(), Expr::one()),
        };
        match &base {
            Expr::Func(Func::Sin, u) if is_x(u, x) => p = add2(p, e),
            Expr::Func(Func::Cos, u) if is_x(u, x) => s = add2(s, e),
            Expr::Func(Func::Tan, u) if is_x(u, x) => {
                p = add2(p, e.clone());
                s = sub(s, e);
            }
            _ if !base.contains_sym(x) => c.push(f),
            _ => return None,
        }
    }
    let (p, s) = (simplify(&p), simplify(&s));
    let (pv, sv) = (number(&p)?, number(&s)?);
    if pv <= -1.0 || sv <= -1.0 || (pv.fract() == 0.0 && sv.fract() == 0.0) {
        return None;
    }
    let h = |e: &Expr| div(add2(e.clone(), Expr::one()), Expr::int(2));
    Some(mul(vec![
        mul(c),
        gamma(h(&p)),
        gamma(h(&s)),
        pow(
            mul2(
                Expr::int(2),
                gamma(add2(div(add2(p, s), Expr::int(2)), Expr::one())),
            ),
            Expr::int(-1),
        ),
    ]))
}

/// x^p e^(-k x^q) log(x)^m on [0, inf): the m-th derivative in p of Gamma((p+1)/q)/(q k^((p+1)/q))
fn mellin(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let mut p = Expr::zero();
    let mut m = 0i128;
    let mut kq: Option<(Expr, Expr)> = None;
    let mut c = vec![];
    let logx = func(Func::Log, Expr::sym(x));
    for f in factors(fx) {
        if let Some(e) = x_power(&f, x) {
            p = add2(p, e);
            continue;
        }
        match &f {
            _ if f == logx => m += 1,
            Expr::Pow(base, e) if **base == logx => m += e.num()?.as_int()?,
            Expr::Pow(base, arg)
                if **base == Expr::Const(Const::E) && arg.contains_sym(x) && kq.is_none() =>
            {
                let q = simplify(&div(mul2(Expr::sym(x), deriv(arg, x)), (**arg).clone()));
                if q.contains_sym(x) || number(&q)? <= 0.0 {
                    return None;
                }
                let k = simplify(&neg(div((**arg).clone(), pow(Expr::sym(x), q.clone()))));
                if k.contains_sym(x) || number(&k).is_some_and(|v| v <= 0.0) {
                    return None;
                }
                kq = Some((k, q));
            }
            _ if !f.contains_sym(x) => c.push(f),
            _ => return None,
        }
    }
    let (k, q) = kq?;
    if m == 0 && q.is_one() || !(0..=4).contains(&m) {
        return None;
    }
    if number(&simplify(&p)).is_some_and(|v| v <= -1.0) {
        return None;
    }
    let s = "s__";
    let ss = Expr::sym(s);
    let arg = div(add2(ss.clone(), Expr::one()), q.clone());
    let mut g = div(gamma(arg.clone()), mul2(q, pow(k, arg)));
    for _ in 0..m {
        g = deriv(&g, s);
    }
    Some(mul2(mul(c), simplify(&subst(&g, s, &simplify(&p)))))
}

/// log(sin x), log(cos x) over [0, pi/2], and log(sin x) over [0, pi]
fn log_trig(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() {
        return None;
    }
    let mut c = vec![];
    let mut which = None;
    for f in factors(fx) {
        match &f {
            Expr::Func(Func::Log, u) if which.is_none() => match &**u {
                Expr::Func(g @ (Func::Sin | Func::Cos), v) if is_x(v, x) => which = Some(*g),
                _ => return None,
            },
            _ if !f.contains_sym(x) => c.push(f),
            _ => return None,
        }
    }
    let half = cas::is_zero(&sub(b.clone(), div(pi(), Expr::int(2))));
    let full = cas::is_zero(&sub(b.clone(), pi()));
    let v = match (which?, half, full) {
        (_, true, _) => div(mul2(pi(), func(Func::Log, Expr::int(2))), Expr::int(-2)),
        (Func::Sin, _, true) => neg(mul2(pi(), func(Func::Log, Expr::int(2)))),
        _ => return None,
    };
    Some(mul2(mul(c), v))
}

/// e^(-al x^2) cos(be x) over the whole line: sqrt(pi/al) e^(-be^2/(4 al)); sin gives 0
fn gauss_cos(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if is_inf(a) != -1 || is_inf(b) != 1 {
        return None;
    }
    let mut c = vec![];
    let mut al = None;
    let mut trig = None;
    for f in factors(fx) {
        match &f {
            Expr::Pow(base, arg)
                if **base == Expr::Const(Const::E) && arg.contains_sym(x) && al.is_none() =>
            {
                let co = cas::poly_coeffs(&calc::expand(arg), x)?;
                if co.len() != 3 || !cas::is_zero(&co[1]) {
                    return None;
                }
                c.push(exp(co[0].clone()));
                al = Some(simplify(&neg(co[2].clone())));
            }
            Expr::Func(g @ (Func::Sin | Func::Cos), u) if trig.is_none() => {
                let co = cas::poly_coeffs(&calc::expand(u), x)?;
                if co.len() != 2 || !cas::is_zero(&co[0]) {
                    return None;
                }
                trig = Some((*g, co[1].clone()));
            }
            _ if !f.contains_sym(x) => c.push(f),
            _ => return None,
        }
    }
    let al = al?;
    if number(&al).is_none_or(|v| v <= 0.0) {
        return None;
    }
    let (g, be) = trig?;
    if g == Func::Sin {
        return Some(Expr::zero());
    }
    Some(mul(vec![
        mul(c),
        sqrt(div(pi(), al.clone())),
        exp(neg(div(pow(be, Expr::int(2)), mul2(Expr::int(4), al)))),
    ]))
}

/// x^p / (x^q + d) on [0, inf), d > 0: pi d^((p+1)/q - 1) / (q sin(pi (p+1)/q))
fn power_over_power(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let mut p = Expr::zero();
    let mut c = vec![];
    let mut den = None;
    for f in factors(fx) {
        if let Some(e) = x_power(&f, x) {
            p = add2(p, e);
            continue;
        }
        match &f {
            Expr::Pow(base, e) if e.num().is_some_and(|n| n.is_minus_one()) && den.is_none() => {
                let t = match calc::expand(base) {
                    Expr::Add(v) => v,
                    _ => return None,
                };
                if t.len() != 2 {
                    return None;
                }
                let (cst, var): (Vec<Expr>, Vec<Expr>) =
                    t.into_iter().partition(|u| !u.contains_sym(x));
                let (d, xq) = (cst.first()?.clone(), var.first()?.clone());
                let qq = x_power(&xq, x)?;
                den = Some((d, qq));
            }
            _ if !f.contains_sym(x) => c.push(f),
            _ => return None,
        }
    }
    let (d, qq) = den?;
    let (pv, qv, dv) = (number(&simplify(&p))?, number(&qq)?, number(&d)?);
    if dv <= 0.0 || pv <= -1.0 || qv <= pv + 1.0 {
        return None;
    }
    let r = simplify(&div(add2(p, Expr::one()), qq.clone()));
    Some(mul(vec![
        mul(c),
        pi(),
        pow(d, sub(r.clone(), Expr::one())),
        pow(mul2(qq, func(Func::Sin, mul2(pi(), r))), Expr::int(-1)),
    ]))
}

/// x^p e^(be x) / (d1 e^(ga x) + d0) on [0, inf) with d0/d1 = -+1, sinh and cosh
/// written with exponentials: a geometric series in e^(-ga x), term by term Gamma
fn exp_series(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    if !fx.contains_func(Func::Sinh)
        && !fx.contains_func(Func::Cosh)
        && !fx.contains_func(Func::Tanh)
        && !matches!(calc::num_den(&calc::together(fx)).1, ref d if d.contains_sym(x))
    {
        return None;
    }
    let e = simplify(&crate::rewrite::rewrite(
        fx,
        crate::rewrite::target(&["exp".to_string()]).ok()?,
    ));
    let (n, d) = calc::num_den(&calc::together(&e));
    // n = C x^p e^(be x)
    let mut p = 0i128;
    let mut be = Expr::zero();
    let mut cc = vec![];
    for f in factors(&calc::expand(&n)) {
        if let Some(e) = x_power(&f, x) {
            p += e.num()?.as_int()?;
            continue;
        }
        match &f {
            Expr::Pow(base, arg) if **base == Expr::Const(Const::E) => {
                be = add2(be, simplify(&div((**arg).clone(), Expr::sym(x))));
            }
            _ if !f.contains_sym(x) => cc.push(f),
            _ => return None,
        }
    }
    let be = simplify(&be);
    let terms = match calc::expand(&d) {
        Expr::Add(v) if v.len() == 2 => v,
        _ => return None,
    };
    // d = c_lo e^(g_lo x) + c_hi e^(g_hi x)
    let mut parts: Vec<(Expr, Expr, f64)> = vec![];
    for t in &terms {
        let (ex, co): (Vec<Expr>, Vec<Expr>) =
            factors(t).into_iter().partition(|f| f.contains_sym(x));
        let g = match &ex[..] {
            [] => Expr::zero(),
            [Expr::Pow(base, arg)] if **base == Expr::Const(Const::E) => {
                simplify(&div((**arg).clone(), Expr::sym(x)))
            }
            _ => return None,
        };
        if g.contains_sym(x) {
            return None;
        }
        let gv = number(&g)?;
        parts.push((mul(co), g, gv));
    }
    parts.sort_by(|p, q| p.2.partial_cmp(&q.2).unwrap());
    let (c_lo, g_lo, _) = parts[0].clone();
    let (c_hi, g_hi, _) = parts[1].clone();
    let be = simplify(&sub(be, g_lo.clone()));
    let (d0, d1, ga) = (Some(c_lo), Some(c_hi), Some(simplify(&sub(g_hi, g_lo))));
    let (d0, d1, ga) = (d0?, d1?, ga?);
    if be.contains_sym(x) || ga.contains_sym(x) || number(&ga)? <= 0.0 {
        return None;
    }
    let bb = simplify(&sub(ga.clone(), be));
    if number(&bb)? <= 0.0 || p < 0 {
        return None;
    }
    let s = simplify(&neg(div(d0, d1.clone())));
    let k = "k__";
    let kv = Expr::sym(k);
    let sign = match s.num().and_then(|n| n.as_int()) {
        Some(1) => Expr::one(),
        Some(-1) => pow(Expr::int(-1), kv.clone()),
        _ => return None,
    };
    let fact = gamma(Expr::int(p + 1));
    let term = mul(vec![
        mul(cc),
        div(fact, d1),
        sign,
        pow(add2(bb, mul2(ga, kv)), Expr::int(-(p + 1))),
    ]);
    crate::summation::rational_series(&simplify(&term), k, 0).ok()?
}

/// Transformations that turn the integral into one the rules know
pub fn transforms(
    fx: &Expr,
    x: &str,
    a: &Expr,
    b: &Expr,
    depth: usize,
    q: &dyn Fn() -> Option<f64>,
) -> Option<Expr> {
    if depth >= 3 {
        return None;
    }
    let tries: [&dyn Fn() -> Option<Expr>; 4] = [
        &|| tan_sub(fx, x, a, b, depth),
        &|| from_tan(fx, x, a, b, depth),
        &|| fold(fx, x, a, b, depth),
        &|| by_parts(fx, x, a, b, depth),
    ];
    for t in tries {
        if let Some(r) = t() {
            let r = simplify(&r);
            if r.symbols().is_empty() && !crate::cas_cmd::has_float_num(&r) && close(&r, q) {
                return Some(r);
            }
        }
    }
    None
}

fn exact(r: crate::eval::R<Expr>) -> Option<Expr> {
    let v = r.ok()?;
    (v.symbols().is_empty() && !crate::cas_cmd::has_float_num(&v)).then_some(v)
}

/// [0, inf) with atan(x) or 1 + x^2: x = tan t over [0, pi/2]
fn tan_sub(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let one_x2 = calc::expand(&add2(pow(Expr::sym(x), Expr::int(2)), Expr::one()));
    let t = "t__";
    let ts = Expr::sym(t);
    let mut hit = false;
    fn go(e: &Expr, x: &str, one_x2: &Expr, ts: &Expr, hit: &mut bool) -> Expr {
        match e {
            Expr::Func(Func::Atan, u) if matches!(&**u, Expr::Sym(s) if s == x) => {
                *hit = true;
                ts.clone()
            }
            Expr::Func(Func::Log, u) if calc::expand(u) == *one_x2 => {
                *hit = true;
                mul2(Expr::int(-2), func(Func::Log, func(Func::Cos, ts.clone())))
            }
            Expr::Pow(base, k) if calc::expand(base) == *one_x2 && !k.contains_sym(x) => {
                *hit = true;
                pow(
                    func(Func::Cos, ts.clone()),
                    mul2(Expr::int(-2), (**k).clone()),
                )
            }
            _ if calc::expand(e) == *one_x2 => {
                *hit = true;
                pow(func(Func::Cos, ts.clone()), Expr::int(-2))
            }
            o => o.map_children(&mut |c| go(c, x, one_x2, ts, hit)),
        }
    }
    let g = go(fx, x, &one_x2, &ts, &mut hit);
    if !hit {
        return None;
    }
    let g = subst(&g, x, &func(Func::Tan, ts.clone()));
    let g = mul2(g, pow(func(Func::Cos, ts.clone()), Expr::int(-2)));
    let g = simplify(&subst(&g, t, &Expr::sym(x)));
    let g = simplify(&crate::rewrite::rewrite(
        &g,
        crate::rewrite::target(&["sin".to_string()]).ok()?,
    ));
    exact(definite(
        &g,
        x,
        &Expr::zero(),
        &div(pi(), Expr::int(2)),
        depth + 1,
    ))
}

/// a function of tan x over [0, pi/2]: u = tan x over [0, inf)
fn from_tan(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    if !a.is_zero() || !cas::is_zero(&sub(b.clone(), div(pi(), Expr::int(2)))) {
        return None;
    }
    let u = "u__";
    fn go(e: &Expr, x: &str, u: &Expr) -> Expr {
        match e {
            Expr::Func(Func::Tan, v) if matches!(&**v, Expr::Sym(s) if s == x) => u.clone(),
            o => o.map_children(&mut |c| go(c, x, u)),
        }
    }
    let g = go(fx, x, &Expr::sym(u));
    if g.contains_sym(x) || !g.contains_sym(u) {
        return None;
    }
    let g = simplify(&div(
        subst(&g, u, &Expr::sym(x)),
        add2(Expr::one(), pow(Expr::sym(x), Expr::int(2))),
    ));
    exact(definite(&g, x, &Expr::zero(), &Expr::sym("inf"), depth + 1))
}

/// [0, inf) -> [0, 1]: f(x) + f(1/x)/x^2
fn fold(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let xs = Expr::sym(x);
    fn fix(e: &Expr, x: &str) -> Expr {
        let e = e.map_children(&mut |c| fix(c, x));
        let inv = |u: &Expr| matches!(u, Expr::Pow(b, k) if matches!(&**b, Expr::Sym(s) if s == x) && k.num().is_some_and(|n| n.is_minus_one()));
        match &e {
            // x > 0 on the interval
            Expr::Func(Func::Log, u) if inv(u) => neg(func(Func::Log, Expr::sym(x))),
            Expr::Func(Func::Atan, u) if inv(u) => sub(
                div(Expr::Const(Const::Pi), Expr::int(2)),
                func(Func::Atan, Expr::sym(x)),
            ),
            _ => e,
        }
    }
    let flipped = fix(&subst(fx, x, &pow(xs.clone(), Expr::int(-1))), x);
    let g = simplify(&add2(fx.clone(), div(flipped, pow(xs, Expr::int(2)))));
    if g.size() > 4 * fx.size() + 30 {
        return None;
    }
    exact(definite(&g, x, &Expr::zero(), &Expr::one(), depth + 1))
}

/// x^n g(x) on a finite interval: [x^n G] - integral of n x^(n-1) G
fn by_parts(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<Expr> {
    if is_inf(a) != 0 || is_inf(b) != 0 {
        return None;
    }
    let mut n = 0i128;
    let mut rest = vec![];
    for f in factors(fx) {
        match x_power(&f, x)
            .and_then(|e| e.num())
            .and_then(|e| e.as_int())
        {
            Some(k) if k > 0 => n += k,
            _ => rest.push(f),
        }
    }
    if n == 0 {
        return None;
    }
    let g = mul(rest);
    let big_g = cas::antiderivative(&g, x)?;
    let pg = mul2(pow(Expr::sym(x), Expr::int(n)), big_g.clone());
    let at = |e: &Expr, side| cas::limit(&pg, x, &crate::cas_cmd::point_at(e, side)).ok();
    let hi = at(b, crate::cas::Side::Left)?;
    let lo = at(a, crate::cas::Side::Right)?;
    if is_inf(&hi) != 0 || is_inf(&lo) != 0 {
        return None;
    }
    let inner = simplify(&mul(vec![
        Expr::int(n),
        pow(Expr::sym(x), Expr::int(n - 1)),
        big_g,
    ]));
    let rest = exact(definite(&inner, x, a, b, depth + 1))?;
    Some(sub(sub(hi, lo), rest))
}
