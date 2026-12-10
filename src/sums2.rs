//! More closed forms for sums: telescoping (also with roots and logs), finite sums of
//! cos(k t) and sin(k t), binomial(n, k) z^k/(k + 1), generating functions of harmonic
//! numbers, central binomial coefficients, P(k) z^k/k!, z^(qk+r)/(qk+r), Fourier series
//! sum of cos(k t)/k^p and sin(k t)/k^p, and rational series with letters by digamma.

use crate::build::*;
use crate::calc::{deriv, expand, num_den, simplify, subst, together};
use crate::cas;
use crate::expr::{Const, Expr, Func};
use crate::numeric;
use crate::ode1::vanishes;

fn factors(e: &Expr) -> Vec<Expr> {
    match e {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    }
}

fn terms(e: &Expr) -> Vec<Expr> {
    match e {
        Expr::Add(v) => v.clone(),
        o => vec![o.clone()],
    }
}

fn at(f: &Expr, k: &str, v: Expr) -> Expr {
    simplify(&subst(f, k, &v))
}

fn shift(f: &Expr, k: &str, by: i128) -> Expr {
    subst(f, k, &add2(Expr::sym(k), Expr::int(by)))
}

fn pi() -> Expr {
    Expr::Const(Const::Pi)
}

fn number(e: &Expr) -> Option<f64> {
    if !e.symbols().is_empty() {
        return None;
    }
    let v = numeric::value(e);
    v.is_finite().then_some(v)
}

/// The closed form of the sum of f for k = a .. b (b = inf when b_inf), or None
pub fn more(f: &Expr, k: &str, a: &Expr, b: &Expr, b_inf: bool) -> Option<Expr> {
    let a0 = a.num().and_then(|n| n.as_int());
    let r = if b_inf {
        let a0 = a0?;
        telescoping(f, k, a, b, true)
            .or_else(|| harmonic_series(f, k, a0))
            .or_else(|| central_binomial(f, k, a0))
            .or_else(|| fourier(f, k, a0))
            .or_else(|| poly_exp(f, k, a0))
            .or_else(|| log_series(f, k, a0))
            .or_else(|| digamma_series(f, k, a0))
    } else {
        trig_finite(f, k, a, b)
            .or_else(|| binomial_over(f, k, a, b))
            .or_else(|| telescoping(f, k, a, b, false))
    }?;
    Some(simplify(&r))
}

// ---------- telescoping ----------

/// 1/(A + B) with A, B carrying roots: (A - B)/(A^2 - B^2); log(p/q) = log(p) - log(q)
fn prepare(f: &Expr, k: &str) -> Expr {
    let (n, d) = num_den(&together(f));
    let ts = match terms(&d) {
        t if t.len() == 2 => t,
        _ => terms(&expand(&d)),
    };
    let rooty = |t: &Expr| {
        let mut found = false;
        fn walk(e: &Expr, found: &mut bool) {
            if let Expr::Pow(_, q) = e {
                if q.num().is_some_and(|n| !n.is_integer()) {
                    *found = true;
                }
            }
            match e {
                Expr::Add(v) | Expr::Mul(v) => v.iter().for_each(|c| walk(c, found)),
                Expr::Pow(a, b) => {
                    walk(a, found);
                    walk(b, found)
                }
                _ => {}
            }
        }
        walk(t, &mut found);
        found
    };
    let f = if ts.len() == 2 && ts.iter().all(rooty) {
        let conj = sub(ts[0].clone(), ts[1].clone());
        let den = simplify(&expand(&sub(
            pow(ts[0].clone(), Expr::int(2)),
            pow(ts[1].clone(), Expr::int(2)),
        )));
        if !rooty(&den) && !den.is_zero() {
            let num = expand(&mul2(n, conj));
            add(terms(&num)
                .into_iter()
                .map(|t| simplify(&div(t, den.clone())))
                .collect())
        } else {
            f.clone()
        }
    } else {
        f.clone()
    };
    // log of a quotient of polynomials in k: a difference of logs
    fn logs(e: &Expr, k: &str) -> Expr {
        let e = e.map_children(&mut |c| logs(c, k));
        if let Expr::Func(Func::Log, u) = &e {
            let (p, q) = num_den(&together(u));
            if q.contains_sym(k) {
                return sub(func(Func::Log, p), func(Func::Log, q));
            }
        }
        e
    }
    expand(&logs(&f, k))
}

/// f(k) = g(k + 1) - g(k): the sum is g(b + 1) - g(a)
fn telescoping(f: &Expr, k: &str, a: &Expr, b: &Expr, b_inf: bool) -> Option<Expr> {
    let g = prepare(f, k);
    let ts = terms(&g);
    if ts.len() < 2 {
        return None;
    }
    for t in &ts {
        for cand in [neg(t.clone()), shift(t, k, -1)] {
            let cand = simplify(&cand);
            if !cand.contains_sym(k) {
                continue;
            }
            let diff = sub(g.clone(), sub(shift(&cand, k, 1), cand.clone()));
            if !vanishes(&diff) {
                continue;
            }
            let lo = at(&cand, k, a.clone());
            let hi = if b_inf {
                cas::limit(&cand, k, &cas::Point::PosInf).ok()?
            } else {
                at(&cand, k, add2(b.clone(), Expr::one()))
            };
            if b_inf && number(&hi).is_none() && !hi.is_zero() {
                return None;
            }
            return Some(sub(hi, lo));
        }
    }
    None
}

// ---------- finite trigonometric sums ----------

/// cos(t k + p), sin(t k + p) for k = a .. b
fn trig_finite(f: &Expr, k: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    let mut c = vec![];
    let mut trig = None;
    for g in factors(f) {
        match &g {
            Expr::Func(h @ (Func::Sin | Func::Cos), u) if u.contains_sym(k) && trig.is_none() => {
                let co = cas::poly_coeffs(&expand(u), k)?;
                if co.len() != 2 {
                    return None;
                }
                trig = Some((*h, co[1].clone(), co[0].clone()));
            }
            _ if !g.contains_sym(k) => c.push(g),
            _ => return None,
        }
    }
    let (h, t, p) = trig?;
    let half = |m: Expr| add2(mul2(t.clone(), m), p.clone());
    let hi = half(add2(b.clone(), rat(1, 2)));
    let lo = half(sub(a.clone(), rat(1, 2)));
    let den = mul2(Expr::int(2), func(Func::Sin, div(t.clone(), Expr::int(2))));
    let num = match h {
        Func::Cos => sub(func(Func::Sin, hi), func(Func::Sin, lo)),
        _ => sub(func(Func::Cos, lo), func(Func::Cos, hi)),
    };
    Some(mul2(mul(c), div(num, den)))
}

/// binomial(n, k) z^k / (k + 1) for k = 0 .. n: ((1 + z)^(n+1) - 1)/((n + 1) z)
fn binomial_over(f: &Expr, k: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() {
        return None;
    }
    let fs = factors(f);
    let i = fs.iter().position(|g| matches!(g, Expr::Apply(h, v) if h == "binomial" && v.len() == 2 && v[1] == Expr::sym(k) && v[0] == *b))?;
    let rest = mul(fs
        .iter()
        .enumerate()
        .filter(|(j, _)| *j != i)
        .map(|(_, g)| g.clone())
        .collect());
    let r = simplify(&mul2(rest, add2(Expr::sym(k), Expr::one())));
    let z = simplify(&div(shift(&r, k, 1), r.clone()));
    if z.contains_sym(k) {
        return None;
    }
    let c = at(&r, k, Expr::zero());
    let n1 = add2(b.clone(), Expr::one());
    Some(mul2(
        c,
        div(
            sub(pow(add2(Expr::one(), z.clone()), n1.clone()), Expr::one()),
            mul2(n1, z),
        ),
    ))
}

// ---------- series ----------

/// harmonic(k) times z^k, z^k/k, or a telescoping g(k) - g(k + 1)
fn harmonic_series(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    let hk = Expr::Apply("harmonic".into(), vec![Expr::sym(k)]);
    let fs = factors(f);
    let i = fs.iter().position(|g| *g == hk)?;
    let r = simplify(&mul(fs
        .iter()
        .enumerate()
        .filter(|(j, _)| *j != i)
        .map(|(_, g)| g.clone())
        .collect()));
    if r.contains_sym("harmonic") || a0 > 1 || a0 < 0 {
        return None;
    }
    let ks = Expr::sym(k);
    // r(k) = c z^k or c z^k/k, tested at k = 1 .. 5
    let geo = |h: &dyn Fn(i128) -> Expr| -> Option<(Expr, Expr)> {
        let vals: Vec<Expr> = (1..=5).map(|i| simplify(&h(i))).collect();
        if vals.iter().any(|v| v.is_zero()) {
            return None;
        }
        let z = simplify(&div(vals[1].clone(), vals[0].clone()));
        for p in vals.windows(2) {
            if !cas::is_zero(&sub(simplify(&div(p[1].clone(), p[0].clone())), z.clone())) {
                return None;
            }
        }
        Some((simplify(&div(vals[0].clone(), z.clone())), z))
    };
    let polylog = |z: Expr| crate::special::apply("polylog", vec![Expr::int(2), z]);
    if let Some((c, z)) = geo(&|i| subst(&r, k, &Expr::int(i))) {
        // c z^k: -log(1 - z)/(1 - z)
        let om = sub(Expr::one(), z);
        return Some(mul2(c, div(neg(func(Func::Log, om.clone())), om)));
    }
    if let Some((c, z)) = geo(&|i| mul2(subst(&r, k, &Expr::int(i)), Expr::int(i))) {
        // c z^k / k: polylog(2, z) + log(1 - z)^2/2
        let l = func(Func::Log, sub(Expr::one(), z.clone()));
        return Some(mul2(
            c,
            add2(polylog(z), div(pow(l, Expr::int(2)), Expr::int(2))),
        ));
    }
    // r(k) = g(k) - g(k + 1), g = sum of r from k on: sum H_k r(k) = sum g(k)/k
    let j = "j__";
    let g = crate::summation::gosper_sum(
        &subst(&r, k, &Expr::sym(j)),
        j,
        &ks,
        &Expr::sym("inf"),
        true,
    )
    .ok()??;
    let g = simplify(&g);
    if !vanishes(&sub(r.clone(), sub(g.clone(), shift(&g, k, 1)))) {
        return None;
    }
    crate::summation::rational_series(&simplify(&div(g, ks)), k, 1).ok()?
}

/// c w^k / (k^m binomial(2k, k)) (m = 0, 1, 2) and c w^k binomial(2k, k)
fn central_binomial(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if !f.symbols().iter().all(|s| s == k) {
        return None;
    }
    let cb = |i: i128| crate::special::apply("binomial", vec![Expr::int(2 * i), Expr::int(i)]);
    // geometric check of h(k) at k = 1 .. 6
    let geo = |h: &dyn Fn(i128) -> Expr| -> Option<(Expr, Expr)> {
        let vals: Vec<Expr> = (1..=6).map(|i| simplify(&h(i))).collect();
        if vals.iter().any(|v| v.num().is_none() || v.is_zero()) {
            return None;
        }
        let w = simplify(&div(vals[1].clone(), vals[0].clone()));
        for p in vals.windows(2) {
            if simplify(&div(p[1].clone(), p[0].clone())) != w {
                return None;
            }
        }
        Some((simplify(&div(vals[0].clone(), w.clone())), w))
    };
    let fk = |i: i128| subst(f, k, &Expr::int(i));
    for m in 0..=2i128 {
        let Some((c, w)) = geo(&|i| mul(vec![fk(i), cb(i), pow(Expr::int(i), Expr::int(m))]))
        else {
            continue;
        };
        let wv = number(&w)?;
        if wv.abs() > 4.0 || (wv == 4.0 && m == 0) || wv == -4.0 && m == 0 {
            return None;
        }
        let start = if m == 0 { 0 } else { 1 };
        if a0 < start {
            return None;
        }
        // x = sqrt(w)/2; for w < 0, x = i y and asin(i y) = i asinh(y)
        let full = if wv >= 0.0 {
            let x = div(sqrt(w.clone()), Expr::int(2));
            let s = func(Func::Asin, x.clone());
            let om = sub(Expr::one(), pow(x.clone(), Expr::int(2)));
            match m {
                0 => add2(
                    div(Expr::one(), om.clone()),
                    div(mul2(x, s), pow(om, rat(3, 2))),
                ),
                1 => div(mul(vec![Expr::int(2), x, s]), sqrt(om)),
                _ => mul2(Expr::int(2), pow(s, Expr::int(2))),
            }
        } else {
            let y = div(sqrt(neg(w.clone())), Expr::int(2));
            let s = func(Func::Asinh, y.clone());
            let op = add2(Expr::one(), pow(y.clone(), Expr::int(2)));
            match m {
                0 => sub(
                    div(Expr::one(), op.clone()),
                    div(mul2(y, s), pow(op, rat(3, 2))),
                ),
                1 => neg(div(mul(vec![Expr::int(2), y, s]), sqrt(op))),
                _ => neg(mul2(Expr::int(2), pow(s, Expr::int(2)))),
            }
        };
        let before: Vec<Expr> = (start..a0)
            .map(|i| {
                div(
                    pow(w.clone(), Expr::int(i)),
                    mul2(pow(Expr::int(i), Expr::int(m)), cb(i)),
                )
            })
            .collect();
        return Some(mul2(c, sub(full, add(before))));
    }
    // c w^k binomial(2k, k): 1/sqrt(1 - 4 w)
    let (c, w) = geo(&|i| div(fk(i), cb(i)))?;
    if number(&w)?.abs() >= 0.25 {
        return None;
    }
    let full = pow(sub(Expr::one(), mul2(Expr::int(4), w.clone())), rat(-1, 2));
    let before: Vec<Expr> = (0..a0)
        .map(|i| mul2(pow(w.clone(), Expr::int(i)), cb(i)))
        .collect();
    Some(mul2(c, sub(full, add(before))))
}

/// cos(t k)/k^p and sin(t k)/k^p from k = 1, for 0 < t < 2 pi: Bernoulli polynomials in t,
/// and -log(2 sin(t/2)) for cos(t k)/k
fn fourier(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if a0 < 1 {
        return None;
    }
    let mut c = vec![];
    let mut trig = None;
    let mut p = 0i128;
    for g in factors(f) {
        match &g {
            Expr::Func(h @ (Func::Sin | Func::Cos), u) if u.contains_sym(k) && trig.is_none() => {
                let t = simplify(&div((**u).clone(), Expr::sym(k)));
                if t.contains_sym(k) {
                    return None;
                }
                trig = Some((*h, t));
            }
            Expr::Sym(s) if s == k => p -= 1,
            Expr::Pow(b, e) if matches!(&**b, Expr::Sym(s) if s == k) => p += e.num()?.as_int()?,
            _ if !g.contains_sym(k) => c.push(g),
            _ => return None,
        }
    }
    let (h, t) = trig?;
    let p = -p;
    // t into (0, 2 pi)
    let tv = number(&t)?;
    let two_pi = 2.0 * std::f64::consts::PI;
    let m = (tv / two_pi).floor();
    let t0 = simplify(&sub(
        t.clone(),
        mul2(Expr::int(m as i128), mul2(Expr::int(2), pi())),
    ));
    let t0v = tv - m * two_pi;
    if t0v.abs() < 1e-12 || (two_pi - t0v).abs() < 1e-12 {
        return None;
    }
    let tt = t0.clone();
    let q = |e: i128| pow(tt.clone(), Expr::int(e));
    let pp = |e: i128| pow(pi(), Expr::int(e));
    let full = match (h, p) {
        (Func::Sin, 1) => div(sub(pi(), tt.clone()), Expr::int(2)),
        (Func::Cos, 1) => neg(func(
            Func::Log,
            mul2(Expr::int(2), func(Func::Sin, div(tt.clone(), Expr::int(2)))),
        )),
        (Func::Cos, 2) => add(vec![
            div(pp(2), Expr::int(6)),
            neg(div(mul2(pi(), tt.clone()), Expr::int(2))),
            div(q(2), Expr::int(4)),
        ]),
        (Func::Sin, 3) => add(vec![
            div(mul2(pp(2), tt.clone()), Expr::int(6)),
            neg(div(mul2(pi(), q(2)), Expr::int(4))),
            div(q(3), Expr::int(12)),
        ]),
        (Func::Cos, 4) => add(vec![
            div(pp(4), Expr::int(90)),
            neg(div(mul2(pp(2), q(2)), Expr::int(12))),
            div(mul2(pi(), q(3)), Expr::int(12)),
            neg(div(q(4), Expr::int(48))),
        ]),
        _ => return None,
    };
    let before: Vec<Expr> = (1..a0)
        .map(|i| {
            div(
                func(h, mul2(t.clone(), Expr::int(i))),
                pow(Expr::int(i), Expr::int(p)),
            )
        })
        .collect();
    Some(mul2(mul(c), sub(full, add(before))))
}

/// P(k) z^k / k!: e^z times the sum of the differences D^j P(0) z^j / j!
fn poly_exp(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if a0 < 0 {
        return None;
    }
    let fact = Expr::Apply("factorial".into(), vec![Expr::sym(k)]);
    let g = simplify(&mul2(f.clone(), fact.clone()));
    if g.contains_sym("factorial") {
        return None;
    }
    // g = P(k) z^k
    let mut z = Expr::one();
    let mut rest = vec![];
    for h in factors(&g) {
        match &h {
            Expr::Pow(b, e) if !b.contains_sym(k) && *e.as_ref() == Expr::sym(k) => {
                z = mul2(z, (**b).clone())
            }
            _ => rest.push(h),
        }
    }
    let pk = mul(rest);
    let co = cas::poly_coeffs(&expand(&pk), k)?;
    if co.len() < 2 || co.len() > 9 {
        return None;
    }
    let deg = co.len() - 1;
    // forward differences at 0
    let mut vals: Vec<Expr> = (0..=deg as i128)
        .map(|i| at(&pk, k, Expr::int(i)))
        .collect();
    let mut diffs = vec![];
    for _ in 0..=deg {
        diffs.push(vals[0].clone());
        vals = vals
            .windows(2)
            .map(|w| simplify(&sub(w[1].clone(), w[0].clone())))
            .collect();
    }
    let s: Vec<Expr> = diffs
        .iter()
        .enumerate()
        .map(|(j, d)| {
            div(
                mul2(d.clone(), pow(z.clone(), Expr::int(j as i128))),
                crate::special::apply("factorial", vec![Expr::int(j as i128)]),
            )
        })
        .collect();
    let full = mul2(exp(z.clone()), add(s));
    let before: Vec<Expr> = (0..a0).map(|i| at(f, k, Expr::int(i))).collect();
    Some(sub(full, add(before)))
}

/// A t^k/(q k + r): logs, atanh and atan
fn log_series(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    let (n, d) = num_den(&together(f));
    let dc = cas::poly_coeffs(&expand(&d), k)?;
    if dc.len() != 2 || dc.iter().any(|c| c.contains_sym(k)) {
        return None;
    }
    let t = simplify(&div(shift(&n, k, 1), n.clone()));
    if t.contains_sym(k) || n.symbols().iter().all(|s| s == k) {
        return None;
    }
    let (r, q) = (simplify(&div(dc[0].clone(), dc[1].clone())), dc[1].clone());
    let a = simplify(&div(at(&n, k, Expr::zero()), q));
    let ks = Expr::sym(k);
    // sum from k0 of A t^k/(k + r)
    let (full, k0) = if r.is_zero() {
        (neg(func(Func::Log, sub(Expr::one(), t.clone()))), 1)
    } else if r.is_one() {
        (
            div(neg(func(Func::Log, sub(Expr::one(), t.clone()))), t.clone()),
            0,
        )
    } else if r == rat(1, 2) {
        // sum t^k/(k + 1/2) = 2 atanh(sqrt t)/sqrt t, and 2 atan(sqrt(-t))/sqrt(-t) when -t is a square
        let nt = simplify(&neg(t.clone()));
        let root = |e: &Expr| simplify(&sqrt(e.clone()));
        let square = |e: &Expr| !matches!(root(e), Expr::Pow(_, ref q) if q.num().is_some_and(|n| !n.is_integer()));
        if number(&t).is_some_and(|v| v < 0.0)
            || (number(&t).is_none() && square(&nt) && !square(&t))
        {
            let sn = root(&nt);
            (div(mul2(Expr::int(2), func(Func::Atan, sn.clone())), sn), 0)
        } else {
            let s = root(&t);
            (div(mul2(Expr::int(2), func(Func::Atanh, s.clone())), s), 0)
        }
    } else {
        return None;
    };
    if a0 < k0 {
        return None;
    }
    let _ = ks;
    let before: Vec<Expr> = (k0..a0).map(|i| at(f, k, Expr::int(i))).collect();
    Some(sub(mul2(a, full), add(before)))
}

/// sum of c_i/(k + a_i) with sum c_i = 0: -sum c_i digamma(k0 + a_i)
fn digamma_series(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if f.symbols().iter().all(|s| s == k) {
        return None;
    }
    let (n, d) = num_den(&together(f));
    let nc = cas::poly_coeffs(&expand(&n), k)?;
    let dc = cas::poly_coeffs(&expand(&d), k)?;
    if dc.len() < 3 || nc.len() + 1 >= dc.len() {
        return None;
    }
    let roots = cas::solve(&d, k).ok()?;
    if roots.len() != dc.len() - 1 {
        return None;
    }
    let dd = deriv(&d, k);
    let mut out = vec![];
    let mut total = vec![];
    for root in &roots {
        let c = simplify(&div(subst(&n, k, root), subst(&dd, k, root)));
        if cas::is_zero(&subst(&dd, k, root)) {
            return None;
        }
        total.push(c.clone());
        out.push(mul2(
            c,
            crate::special::apply("digamma", vec![simplify(&sub(Expr::int(a0), root.clone()))]),
        ));
    }
    if !cas::is_zero(&add(total)) {
        return None;
    }
    Some(neg(add(out)))
}
