//! More closed-form sums:
//!
//! * finite sums of a polynomial times harmonic(k), by summation by parts;
//! * series of A(k) (zeta(k) - 1), by writing zeta(k) - 1 as the sum of m^(-k) over
//!   m >= 2 and summing over k first;
//! * series of logarithms of rational functions (also alternating ones, paired), as the
//!   logarithm of an infinite product, which is a quotient of Gamma values.
//!
//! Every infinite result is compared with the numeric value of the series.

use crate::build::*;
use crate::calc::{self, expand, simplify, subst};
use crate::cas;
use crate::expr::{Expr, Func};

fn int_value(e: &Expr) -> Option<i128> {
    e.num()
        .filter(|n| n.is_exact() && n.is_integer())
        .and_then(|n| n.as_int())
}

/// the sum by any route, numeric value checked for a series
pub fn more(f: &Expr, k: &str, a: &Expr, b: &Expr, b_inf: bool) -> Option<Expr> {
    if !b_inf {
        return harmonic_parts(f, k, a, b);
    }
    let a0 = int_value(a)?;
    let r = zeta_swap(f, k, a0)
        .or_else(|| log_product(f, k, a0))
        .or_else(|| digamma_roots(f, k, a0))?;
    let r = simplify(&r);
    let mut v = crate::numeric::value(&r);
    if !v.is_finite() {
        let c = crate::cnum::ceval(&r, &[])?;
        if c.im.abs() > 1e-9 * (1.0 + c.re.abs()) {
            return None;
        }
        v = c.re;
    }
    let q = crate::nsum::nsum(f, k, a0, 15)
        .ok()
        .and_then(|q| num_traits::ToPrimitive::to_f64(&q))
        .or_else(|| crate::summation::numeric_series(f, k, a0))?;
    (v.is_finite() && (v - q).abs() <= 1e-7 * (1.0 + q.abs())).then_some(r)
}

/// sum over k = a .. b of P(k) harmonic(k): with S(k) = sum of P(j) for j = a .. k,
/// S(b) harmonic(b) - sum over k = a .. b - 1 of S(k)/(k + 1)
fn harmonic_parts(f: &Expr, k: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    let ks = Expr::sym(k);
    let h = Expr::Apply("harmonic".into(), vec![ks.clone()]);
    let p = simplify(&div(f.clone(), h.clone()));
    if has_name(&p, "harmonic") || cas::poly_coeffs(&expand(&p), k).is_none() {
        return None;
    }
    let j = "j__";
    let s = crate::extra_cmd::symbolic_sum(&subst(&p, k, &Expr::sym(j)), j, a, &ks, false).ok()?;
    let inner = simplify(&div(s.clone(), add2(ks.clone(), Expr::one())));
    let rest =
        crate::extra_cmd::symbolic_sum(&inner, k, a, &sub(b.clone(), Expr::one()), false).ok()?;
    let r = sub(
        mul2(
            subst(&s, k, b),
            Expr::Apply("harmonic".into(), vec![b.clone()]),
        ),
        rest,
    );
    Some(simplify(&r))
}

/// sum over k >= a0 of A(k) (zeta(k) - 1) = sum over m >= 2 of (sum over k of A(k) m^(-k))
fn zeta_swap(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if a0 < 2 {
        return None;
    }
    let ks = Expr::sym(k);
    let z = Expr::Apply("zeta".into(), vec![ks.clone()]);
    let zn = "z__";
    let g = expand(&subst_expr(f, &z, &Expr::sym(zn)));
    let co = cas::poly_coeffs(&g, zn)?;
    if co.len() != 2 || !cas::is_zero(&simplify(&add2(co[0].clone(), co[1].clone()))) {
        return None;
    }
    let amp = co[1].clone();
    let m = "m__";
    let ms = Expr::sym(m);
    let inner = crate::extra_cmd::symbolic_sum(
        &simplify(&mul2(amp, pow(ms, neg(ks)))),
        k,
        &Expr::int(a0),
        &Expr::sym("inf"),
        true,
    )
    .ok()?;
    if has_name(&inner, "sum") {
        return None;
    }
    crate::extra_cmd::symbolic_sum(&simplify(&inner), m, &Expr::int(2), &Expr::sym("inf"), true)
        .ok()
}

fn has_name(e: &Expr, name: &str) -> bool {
    let mut found = false;
    fn walk(e: &Expr, name: &str, found: &mut bool) {
        if matches!(e, Expr::Apply(f, _) if f == name) {
            *found = true;
        }
        e.map_children(&mut |c| {
            walk(c, name, found);
            c.clone()
        });
    }
    walk(e, name, &mut found);
    found
}

fn subst_expr(e: &Expr, target: &Expr, by: &Expr) -> Expr {
    if e == target {
        return by.clone();
    }
    e.map_children(&mut |c| subst_expr(c, target, by))
}

/// the logs in e: sum of c_i log(P_i) with numeric c_i, as (c_i, P_i); None if e has other terms
fn log_terms(e: &Expr) -> Option<Vec<(Expr, Expr)>> {
    let terms = match expand(e) {
        Expr::Add(v) => v,
        o => vec![o],
    };
    let mut out = vec![];
    for t in terms {
        let fs = match &t {
            Expr::Mul(v) => v.clone(),
            o => vec![o.clone()],
        };
        let (c, l): (Vec<Expr>, Vec<Expr>) = fs.into_iter().partition(|g| g.num().is_some());
        let [Expr::Func(Func::Log, arg)] = &l[..] else {
            return None;
        };
        out.push((mul(c), (**arg).clone()));
    }
    Some(out)
}

/// sum of log(R(k)) for k >= a0 (paired first when the term alternates): the log of the
/// product of R(k), which is prod Gamma(1 - b_j)... from the roots of R
fn log_product(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    let ks = Expr::sym(k);
    // (-1)^(k + c) in front: add the terms in pairs, k = a0 + 2m and a0 + 2m + 1
    let fs = match f {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    };
    let sign_pos = fs
        .iter()
        .position(|g| matches!(g, Expr::Pow(b, e) if **b == Expr::int(-1) && e.contains_sym(k)));
    let has_sign = sign_pos.is_some();
    let term = if let Some(i) = sign_pos {
        let rest = mul(fs
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, g)| g.clone())
            .collect());
        let s0 = simplify(&subst(&fs[i], k, &Expr::int(a0)));
        let m = Expr::sym("m__");
        let first = subst(
            &rest,
            k,
            &add2(Expr::int(a0), mul2(Expr::int(2), m.clone())),
        );
        let second = subst(&rest, k, &add2(Expr::int(a0 + 1), mul2(Expr::int(2), m)));
        subst(&simplify(&mul2(s0, sub(first, second))), "m__", &ks)
    } else {
        f.clone()
    };
    let start = if has_sign { 0 } else { a0 };
    let logs = log_terms(&term)?;
    // R(k) = product of P_i^c_i
    let mut r = Expr::one();
    for (c, p) in &logs {
        r = mul2(r, pow(p.clone(), c.clone()));
    }
    let (n, d) = calc::num_den(&calc::together(&simplify(&r)));
    let roots = |p: &Expr| -> Option<(Expr, Vec<Expr>)> {
        let co = cas::poly_coeffs(&expand(p), k)?;
        let lead = co.last()?.clone();
        let distinct = cas::poly_roots(&co).ok()?;
        // each root as often as it divides p
        let mut rs = vec![];
        for r in distinct {
            let mut d = expand(p);
            let mut m = 0;
            while m < co.len() && cas::is_zero(&simplify(&subst(&d, k, &r))) {
                m += 1;
                rs.push(r.clone());
                d = calc::deriv(&d, k);
            }
        }
        (rs.len() + 1 == co.len()).then_some((lead, rs))
    };
    let (ln, rn) = roots(&n)?;
    let (ld, rd) = roots(&d)?;
    if rn.len() != rd.len() || rn.is_empty() || !cas::is_zero(&simplify(&sub(ln, ld))) {
        return None;
    }
    if !cas::is_zero(&simplify(&sub(add(rn.clone()), add(rd.clone())))) {
        return None;
    }
    // prod over k >= s of prod (k - a_i)/(k - b_j) = prod Gamma(s - b_j)/Gamma(s - a_i)
    let s = Expr::int(start);
    let num = gamma_product(
        rd.iter()
            .map(|b| simplify(&sub(s.clone(), b.clone())))
            .collect(),
    );
    let den = gamma_product(
        rn.iter()
            .map(|a| simplify(&sub(s.clone(), a.clone())))
            .collect(),
    );
    Some(func(Func::Log, simplify(&div(num, den))))
}

/// product of Gamma(w) over the arguments, pairs by reflection:
/// Gamma(w) Gamma(1 - w) = pi/sin(pi w), Gamma(1 + z) Gamma(1 - z) = pi z/sin(pi z),
/// = pi c/sinh(pi c) when z = i c
fn gamma_product(mut ws: Vec<Expr>) -> Expr {
    let pi = || Expr::Const(crate::expr::Const::Pi);
    let i = || Expr::Const(crate::expr::Const::I);
    let mut out = vec![];
    while let Some(w) = ws.pop() {
        let pair = |t: i128| {
            if w.num().is_some() {
                None
            } else {
                ws.iter().position(|v| {
                    cas::is_zero(&simplify(&sub(add2(w.clone(), v.clone()), Expr::int(t))))
                })
            }
        };
        if let Some(j) = pair(1) {
            ws.remove(j);
            out.push(div(pi(), func(Func::Sin, simplify(&mul2(pi(), w.clone())))));
        } else if let Some(j) = pair(2) {
            ws.remove(j);
            let z = simplify(&sub(w.clone(), Expr::one()));
            let c = simplify(&div(z.clone(), i()));
            if !c.contains_const_i() {
                let pc = simplify(&mul2(pi(), c));
                out.push(div(pc.clone(), func(Func::Sinh, pc)));
            } else {
                let pz = simplify(&mul2(pi(), z));
                out.push(div(pz.clone(), func(Func::Sin, pz)));
            }
        } else {
            out.push(crate::special::apply("gamma", vec![w]));
        }
    }
    mul(out)
}

/// a rational series whose denominator has simple roots r_j (complex ones too):
/// with residues c_j (sum c_j = 0), the sum over k >= a is -sum c_j digamma(a - r_j)
fn digamma_roots(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    let (n, d) = calc::num_den(&calc::together(f));
    let cn = cas::poly_coeffs(&expand(&n), k)?;
    let cd = cas::poly_coeffs(&expand(&d), k)?;
    if cd.len() < cn.len() + 2
        || [&cn, &cd]
            .iter()
            .any(|c| c.iter().any(|x| !x.symbols().is_empty()))
    {
        return None;
    }
    let roots = cas::poly_roots(&cd).ok()?;
    if roots.len() + 1 != cd.len() || roots.iter().any(calc::has_decimal) {
        return None;
    }
    let dd = calc::deriv(&d, k);
    let mut out = vec![];
    for r in &roots {
        let c = simplify(&div(subst(&n, k, r), subst(&dd, k, r)));
        let w = simplify(&sub(Expr::int(a0), r.clone()));
        out.push(neg(mul2(c, crate::special::apply("digamma", vec![w]))));
    }
    Some(simplify(&add(out)))
}
