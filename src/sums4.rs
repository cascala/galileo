//! Sums, fourth batch.
//!
//! Series: a numeric base as a letter (1/((k + 1) 2^k) through the power series in z),
//! Catalan-type central binomial sums and k, k^2 over binomial(2k, k), telescoping
//! arctangents, zeta(c k + d) - 1 by exchanging the order of summation, and powers of sin and
//! cos reduced to multiple angles. Finite sums: Vandermonde's convolution and other
//! binomial identities, harmonic(k)^2, and k sin(k x), k cos(k x) as derivatives.
//!
//! Every series result is compared with the numeric value of the series.

use crate::build::*;
use crate::calc::{self, expand, simplify, subst};
use crate::cas;
use crate::expr::{Expr, Func};

fn factors(e: &Expr) -> Vec<Expr> {
    match e {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    }
}

fn has_name(e: &Expr, name: &str) -> bool {
    if matches!(e, Expr::Apply(n, _) if n == name) {
        return true;
    }
    let mut found = false;
    e.map_children(&mut |c| {
        found = found || has_name(c, name);
        c.clone()
    });
    found
}

fn inf() -> Expr {
    Expr::sym("inf")
}

fn binom(n: Expr, k: Expr) -> Expr {
    crate::special::apply("binomial", vec![n, k])
}

fn is_binomial(e: &Expr) -> Option<(&Expr, &Expr)> {
    match e {
        Expr::Apply(h, v) if h == "binomial" && v.len() == 2 => Some((&v[0], &v[1])),
        _ => None,
    }
}

pub fn more(f: &Expr, k: &str, a: &Expr, b: &Expr, b_inf: bool) -> Option<Expr> {
    if !b_inf {
        return finite(f, k, a, b);
    }
    let a0 = a
        .num()
        .filter(|n| n.is_integer())
        .and_then(|n| n.as_int())?;
    // an exact identity once the term matches, and too slow at |w| = 1/4 for a numeric check
    if let Some(r) = catalan_type(f, k, a0) {
        let r = simplify(&r);
        if !has_name(&r, "sum") {
            return Some(r);
        }
    }
    let r = lattice_sums(f, k, a0)
        .or_else(|| over_central(f, k, a0))
        .or_else(|| atan_telescope(f, k, a0))
        .or_else(|| zeta_minus_one(f, k, a0))
        .or_else(|| base_as_letter(f, k, a0))
        .or_else(|| power_reduced(f, k, a0))?;
    let r = simplify(&r);
    if has_name(&r, "sum") {
        return None;
    }
    if !f.symbols().iter().all(|s| s == k) {
        return Some(r);
    }
    let v = crate::numeric::value(&r);
    let q = crate::nsum::nsum(f, k, a0, 15)
        .ok()
        .and_then(|q| num_traits::ToPrimitive::to_f64(&q))
        .or_else(|| crate::summation::numeric_series(f, k, a0))?;
    (v.is_finite() && (v - q).abs() <= 1e-7 * (1.0 + q.abs())).then_some(r)
}

// ---------- series ----------

/// classical sums over e^(2 pi k), from the modular behaviour of the Eisenstein series:
/// k/(e^(2 pi k) - 1) = 1/24 - 1/(8 pi), k^5, k^9, k^13 over the same denominator
/// (1/504, 1/264, 1/24) and 1/sinh(pi k)^2 = 1/6 - 1/(2 pi), all from k = 1
fn lattice_sums(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if a0 != 1 || !f.symbols().iter().all(|s| s == k) {
        return None;
    }
    let ks = Expr::sym(k);
    let pi = Expr::Const(crate::expr::Const::Pi);
    let den = sub(
        crate::build::exp(mul(vec![Expr::int(2), pi.clone(), ks.clone()])),
        Expr::one(),
    );
    let pk = mul2(pi.clone(), ks.clone());
    let mut table = vec![
        (
            div(ks.clone(), den.clone()),
            sub(
                crate::build::rat(1, 24),
                div(Expr::one(), mul2(Expr::int(8), pi.clone())),
            ),
        ),
        (
            pow(
                crate::build::func(crate::expr::Func::Sinh, pk),
                Expr::int(-2),
            ),
            sub(
                crate::build::rat(1, 6),
                div(Expr::one(), mul2(Expr::int(2), pi)),
            ),
        ),
    ];
    for (p, d) in [(5, 504), (9, 264), (13, 24)] {
        table.push((
            div(pow(ks.clone(), Expr::int(p)), den.clone()),
            crate::build::rat(1, d),
        ));
    }
    let code = crate::numeric::compile(f, &[k]);
    for (term, value) in table {
        let ct = crate::numeric::compile(&term, &[k]);
        // the same term at a few k, then exactly
        if [1.0, 2.0, 3.0].iter().all(|&v| {
            let (p, q) = (
                crate::numeric::run(&code, &[v]),
                crate::numeric::run(&ct, &[v]),
            );
            p.is_finite() && (p - q).abs() <= 1e-12 * q.abs()
        }) {
            return Some(value);
        }
    }
    None
}

/// c w^k binomial(2k, k)/(k + 1) from k = 0: c (1 - sqrt(1 - 4 w))/(2 w), the generating
/// function of the Catalan numbers, for |w| <= 1/4
fn catalan_type(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if a0 < 0 {
        return None;
    }
    let ks = Expr::sym(k);
    let cb = binom(mul2(Expr::int(2), ks.clone()), ks.clone());
    let g = simplify(&div(mul2(f.clone(), add2(ks.clone(), Expr::one())), cb));
    let g1 = subst(&g, k, &add2(ks, Expr::one()));
    let w = simplify(&div(g1, g.clone()));
    if w.contains_sym(k) || has_name(&g, "binomial") {
        return None;
    }
    if w.symbols().is_empty() && crate::numeric::value(&w).abs() > 0.25 {
        return None;
    }
    let c = simplify(&subst(&g, k, &Expr::zero()));
    let full = div(
        sub(
            Expr::one(),
            sqrt(sub(Expr::one(), mul2(Expr::int(4), w.clone()))),
        ),
        mul2(Expr::int(2), w.clone()),
    );
    let before: Vec<Expr> = (0..a0)
        .map(|i| {
            div(
                mul2(
                    pow(w.clone(), Expr::int(i)),
                    binom(Expr::int(2 * i), Expr::int(i)),
                ),
                Expr::int(i + 1),
            )
        })
        .collect();
    Some(mul2(c, sub(full, add(before))))
}

/// c k^m w^k / binomial(2k, k) for m = 1, 2: w d/dw applied to the series with m = 0,
/// 1/(1 - x^2) + x asin(x)/(1 - x^2)^(3/2) with x = sqrt(w)/2
fn over_central(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if a0 < 0 || !f.symbols().iter().all(|s| s == k) {
        return None;
    }
    let cb = |i: i128| binom(Expr::int(2 * i), Expr::int(i));
    let fk = |i: i128| subst(f, k, &Expr::int(i));
    for m in 1..=3i128 {
        let vals: Vec<Expr> = (1..=6)
            .map(|i| simplify(&div(mul2(fk(i), cb(i)), pow(Expr::int(i), Expr::int(m)))))
            .collect();
        if vals.iter().any(|v| v.num().is_none() || v.is_zero()) {
            continue;
        }
        let w = simplify(&div(vals[1].clone(), vals[0].clone()));
        if vals
            .windows(2)
            .any(|p| simplify(&div(p[1].clone(), p[0].clone())) != w)
        {
            continue;
        }
        let wv = crate::numeric::value(&w);
        if !(wv > 0.0 && wv < 4.0) {
            return None;
        }
        let c = simplify(&div(vals[0].clone(), w.clone()));
        let ws = Expr::sym("w__");
        let x = div(sqrt(ws.clone()), Expr::int(2));
        let om = sub(Expr::one(), pow(x.clone(), Expr::int(2)));
        let mut g = add2(
            div(Expr::one(), om.clone()),
            div(mul2(x.clone(), func(Func::Asin, x)), pow(om, rat(3, 2))),
        );
        for _ in 0..m {
            g = mul2(ws.clone(), calc::deriv(&g, "w__"));
        }
        let full = simplify(&subst(&g, "w__", &w));
        let before: Vec<Expr> = (0..a0)
            .map(|i| {
                div(
                    mul2(
                        pow(Expr::int(i), Expr::int(m)),
                        pow(w.clone(), Expr::int(i)),
                    ),
                    cb(i),
                )
            })
            .collect();
        return Some(mul2(c, sub(full, add(before))));
    }
    None
}

/// atan(d/(1 + (k + s)(k + s + d))) = atan(k + s + d) - atan(k + s), d = 1, 2, 3
fn atan_telescope(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    let fs = factors(f);
    let i = fs
        .iter()
        .position(|g| matches!(g, Expr::Func(Func::Atan, _)))?;
    let Expr::Func(Func::Atan, u) = &fs[i] else {
        return None;
    };
    let c = mul(fs
        .iter()
        .enumerate()
        .filter(|(j, _)| *j != i)
        .map(|(_, g)| g.clone())
        .collect());
    if c.contains_sym(k) {
        return None;
    }
    for d in 1..=3i128 {
        // d/u - 1 = (k + s)(k + s + d) = k^2 + (2 s + d) k + s (s + d)
        let q = cas::poly_coeffs(
            &expand(&simplify(&sub(
                div(Expr::int(d), (**u).clone()),
                Expr::one(),
            ))),
            k,
        );
        let Some(q) = q.filter(|q| q.len() == 3 && q[2].is_one()) else {
            continue;
        };
        let s = simplify(&div(sub(q[1].clone(), Expr::int(d)), Expr::int(2)));
        if !cas::is_zero(&simplify(&sub(
            q[0].clone(),
            mul2(s.clone(), add2(s.clone(), Expr::int(d))),
        ))) {
            continue;
        }
        // terms must stay on one branch: k + s >= 0 from the start
        if crate::numeric::value(&add2(Expr::int(a0), s.clone())) < 0.0 {
            return None;
        }
        let half_pi = div(Expr::Const(crate::expr::Const::Pi), Expr::int(2));
        let parts: Vec<Expr> = (0..d)
            .map(|j| {
                sub(
                    half_pi.clone(),
                    func(Func::Atan, add(vec![Expr::int(a0 + j), s.clone()])),
                )
            })
            .collect();
        return Some(mul2(c, add(parts)));
    }
    None
}

/// c (zeta(p k + q) - 1): the sum over n >= 2 of the geometric series in n^(-p)
fn zeta_minus_one(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    let g = expand(f);
    let Expr::Add(ts) = &g else { return None };
    if ts.len() != 2 {
        return None;
    }
    for (z, other) in [(&ts[0], &ts[1]), (&ts[1], &ts[0])] {
        let zf = factors(z);
        let Some(i) = zf
            .iter()
            .position(|h| matches!(h, Expr::Apply(n, v) if n == "zeta" && v.len() == 1))
        else {
            continue;
        };
        let Expr::Apply(_, v) = &zf[i] else { continue };
        let c = mul(zf
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, h)| h.clone())
            .collect());
        if c.contains_sym(k) || !cas::is_zero(&simplify(&add2(c.clone(), other.clone()))) {
            continue;
        }
        let co = cas::poly_coeffs(&expand(&v[0]), k).filter(|c| c.len() == 2)?;
        let p = co[1].num().and_then(|n| n.as_int()).filter(|p| *p >= 1)?;
        let first = simplify(&add2(mul2(Expr::int(p), Expr::int(a0)), co[0].clone()));
        if crate::numeric::value(&first) < 2.0 {
            return None;
        }
        // sum over k >= a0 of n^-(p k + q) = n^(p - first)/(n^p - 1)
        let n = Expr::sym("n__");
        let term = div(
            pow(n.clone(), sub(Expr::int(p), first)),
            sub(pow(n, Expr::int(p)), Expr::one()),
        );
        let s =
            crate::extra_cmd::symbolic_sum(&simplify(&term), "n__", &Expr::int(2), &inf(), true)
                .ok()?;
        return Some(mul2(c, s));
    }
    None
}

/// q^(c k + d) with a number q: sum the power series in a letter z, then put z = q back
fn base_as_letter(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if !f.symbols().iter().all(|s| s == k) {
        return None;
    }
    let mut base: Option<Expr> = None;
    let mut ok = true;
    let g = swap_base(f, k, &mut base, &mut ok);
    let q = base?;
    if !ok || crate::numeric::value(&q).abs() >= 1.0 {
        return None;
    }
    let r = crate::extra_cmd::symbolic_sum(&simplify(&g), k, &Expr::int(a0), &inf(), true).ok()?;
    if has_name(&r, "sum") {
        return None;
    }
    Some(subst(&r, "z__", &q))
}

fn swap_base(e: &Expr, k: &str, base: &mut Option<Expr>, ok: &mut bool) -> Expr {
    if let Expr::Pow(b, p) = e {
        if b.num().is_some() && p.contains_sym(k) {
            let co = cas::poly_coeffs(&expand(p), k)
                .filter(|c| c.len() == 2 && c[1].num().is_some_and(|n| n.is_integer()));
            let Some(co) = co else {
                *ok = false;
                return e.clone();
            };
            // (b^sign)^(|c| k + sign d): a base below 1 in size
            let neg_c = co[1].num().is_some_and(|n| n.is_negative());
            let (q, p2) = if neg_c {
                (
                    simplify(&div(Expr::one(), (**b).clone())),
                    simplify(&neg((**p).clone())),
                )
            } else {
                ((**b).clone(), (**p).clone())
            };
            match base {
                Some(q0) if *q0 != q => *ok = false,
                _ => *base = Some(q),
            }
            return pow(Expr::sym("z__"), p2);
        }
    }
    e.map_children(&mut |c| swap_base(c, k, base, ok))
}

/// sin(k)^2/k^2 = (1 - cos(2 k))/(2 k^2): powers as multiple angles, then term by term
fn power_reduced(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    let g = expand(&crate::extra_cmd::trig_reduce(f));
    let Expr::Add(ts) = &g else { return None };
    if g == expand(f) {
        return None;
    }
    let mut out = vec![];
    for t in ts {
        let s = crate::extra_cmd::symbolic_sum(t, k, &Expr::int(a0), &inf(), true).ok()?;
        out.push(s);
    }
    Some(add(out))
}

// ---------- finite sums ----------

fn finite(f: &Expr, k: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    let ks = Expr::sym(k);
    let fs = factors(f);
    let bins: Vec<usize> = (0..fs.len())
        .filter(|i| is_binomial(&fs[*i]).is_some())
        .collect();
    let rest_of = |skip: &[usize]| {
        mul(fs
            .iter()
            .enumerate()
            .filter(|(j, _)| !skip.contains(j))
            .map(|(_, g)| g.clone())
            .collect())
    };
    if a.is_zero() && bins.len() == 2 {
        let (n1, k1) = is_binomial(&fs[bins[0]])?;
        let (n2, k2) = is_binomial(&fs[bins[1]])?;
        let c = rest_of(&bins);
        if !c.contains_sym(k) {
            let same = |p: &Expr, q: &Expr| cas::is_zero(&simplify(&sub(p.clone(), q.clone())));
            for ((na, ka), (nb, kb)) in [((n1, k1), (n2, k2)), ((n2, k2), (n1, k1))] {
                // Vandermonde: binomial(n, k) binomial(m, r - k), k = 0 .. r
                if *ka == ks
                    && same(kb, &sub(b.clone(), ks.clone()))
                    && !na.contains_sym(k)
                    && !nb.contains_sym(k)
                {
                    return Some(mul2(
                        c,
                        binom(simplify(&add2(na.clone(), nb.clone())), b.clone()),
                    ));
                }
                // binomial(2k, k) binomial(2n - 2k, n - k), k = 0 .. n: 4^n
                if *ka == ks
                    && same(na, &mul2(Expr::int(2), ks.clone()))
                    && same(kb, &sub(b.clone(), ks.clone()))
                    && same(nb, &mul2(Expr::int(2), sub(b.clone(), ks.clone())))
                {
                    return Some(mul2(c, pow(Expr::int(4), b.clone())));
                }
            }
        }
    }
    // powers of binomial(n, k) with k = 0 .. n
    if a.is_zero() {
        for (i, g) in fs.iter().enumerate() {
            let Expr::Pow(base, p) = g else { continue };
            let Some((n, kk)) = is_binomial(base) else {
                continue;
            };
            if *kk != ks || *n != *b || !p.num().is_some_and(|q| q.as_int() == Some(2)) {
                continue;
            }
            let r = rest_of(&[i]);
            let n = n.clone();
            let two_n = mul2(Expr::int(2), n.clone());
            // k binomial(n, k)^2 = n binomial(2n - 1, n - 1); k^2 binomial(n, k)^2 = n^2 binomial(2n - 2, n - 1)
            if r == ks {
                return Some(mul2(
                    n.clone(),
                    binom(sub(two_n, Expr::one()), sub(n, Expr::one())),
                ));
            }
            if r == pow(ks.clone(), Expr::int(2)) {
                return Some(mul2(
                    pow(n.clone(), Expr::int(2)),
                    binom(sub(two_n, Expr::int(2)), sub(n, Expr::one())),
                ));
            }
            // (-1)^k binomial(2m, k)^2 = (-1)^m binomial(2m, m)
            if r == pow(Expr::int(-1), ks.clone()) {
                let m = simplify(&div(n.clone(), Expr::int(2)));
                let whole = cas::poly_coeffs(
                    &expand(&m),
                    &m.symbols().first().cloned().unwrap_or_default(),
                )
                .is_some_and(|c| c.iter().all(|x| x.num().is_some_and(|q| q.is_integer())));
                if whole {
                    return Some(mul2(pow(Expr::int(-1), m.clone()), binom(n, m)));
                }
            }
        }
    }
    // harmonic(k)^2, k = 1 .. n
    if a.is_one()
        && *f
            == pow(
                crate::special::apply("harmonic", vec![ks.clone()]),
                Expr::int(2),
            )
    {
        let h = crate::special::apply("harmonic", vec![b.clone()]);
        let n = b.clone();
        return Some(add(vec![
            mul2(add2(n.clone(), Expr::one()), pow(h.clone(), Expr::int(2))),
            neg(mul2(add2(mul2(Expr::int(2), n.clone()), Expr::one()), h)),
            mul2(Expr::int(2), n),
        ]));
    }
    // k sin(k t) = -d/dt cos(k t), k cos(k t) = d/dt sin(k t), t a letter
    if fs.len() == 2 {
        for (p, q) in [(&fs[0], &fs[1]), (&fs[1], &fs[0])] {
            let Expr::Func(h @ (Func::Sin | Func::Cos), u) = q else {
                continue;
            };
            if *p != ks {
                continue;
            }
            let t = simplify(&div((**u).clone(), ks.clone()));
            let Expr::Sym(tn) = &t else { continue };
            if tn == k || a.contains_sym(tn) || b.contains_sym(tn) {
                continue;
            }
            let (other, sign) = if *h == Func::Sin {
                (Func::Cos, -1)
            } else {
                (Func::Sin, 1)
            };
            let s =
                crate::extra_cmd::symbolic_sum(&func(other, (**u).clone()), k, a, b, false).ok()?;
            if has_name(&s, "sum") {
                return None;
            }
            return Some(mul2(Expr::int(sign), calc::deriv(&s, tn)));
        }
    }
    None
}
