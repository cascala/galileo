//! Closed forms for sums of hypergeometric terms.
//!
//! A term t(k) is hypergeometric when t(k+1)/t(k) is a rational function of
//! k: polynomials, powers c^k, factorials and binomials, and their products
//! and quotients. Gosper's algorithm decides whether such a sum has a closed
//! form of the same kind: it looks for a rational R(k) with
//! T(k) = R(k) t(k) and T(k+1) - T(k) = t(k), so that the sum from a to b is
//! T(b+1) - T(a) (telescoping). When the algorithm finds no R, there is no
//! closed form of that kind, which is a proof, not a gap in the rules
//! (the harmonic numbers 1 + 1/2 + ... + 1/n are the classic case).
//!
//! The binomial theorem covers the sums over all k from 0 to n of
//! binomial(n, k) p(k) z^k with a polynomial p, and binomial(n, k)^2.

use crate::build::*;
use crate::calc::{self, simplify, subst};
use crate::cas::{self, R};
use crate::expr::Expr;
use crate::numeric;
use Expr::*;

/// binomial(a, b) -> a!/(b! (a-b)!) everywhere, so ratios of terms cancel
pub fn binomials_to_factorials(e: &Expr) -> Expr {
    let e = e.map_children(&mut |c| binomials_to_factorials(c));
    if let Apply(f, a) = &e {
        if f == "binomial" && a.len() == 2 {
            let fact = |x: Expr| Apply("factorial".into(), vec![x]);
            return div(
                fact(a[0].clone()),
                mul2(fact(a[1].clone()), fact(sub(a[0].clone(), a[1].clone()))),
            );
        }
    }
    e
}

fn int_value(e: &Expr) -> Option<i128> {
    let s = simplify(e);
    s.num().filter(|n| n.is_exact() && n.is_integer()).and_then(|n| n.as_int())
}

/// lead * product (k - root) of a polynomial in k, roots with multiplicity
fn split_poly(p: &Expr, k: &str) -> Option<(Expr, Vec<Expr>)> {
    let c = cas::poly_coeffs(&calc::expand(p), k)?;
    let lead = c.last()?.clone();
    if c.len() == 1 {
        return Some((lead, vec![]));
    }
    let exact: Option<Vec<crate::num::Number>> = c.iter().map(|e| e.num().filter(|n| n.is_exact())).collect();
    let mut out = vec![];
    if let Some(pc) = exact {
        let (roots, rest) = cas::rational_roots(&pc);
        for (r, m) in roots {
            for _ in 0..m {
                out.push(Num(r.clone()));
            }
        }
        if rest.len() > 1 {
            let rc: Vec<Expr> = rest.iter().cloned().map(Num).collect();
            let more = cas::poly_roots(&rc).ok()?;
            if more.len() != rest.len() - 1 || more.iter().any(|r| r.num().is_some_and(|n| !n.is_exact())) {
                return None;
            }
            out.extend(more);
        }
        return Some((lead, out));
    }
    if c.len() > 3 {
        return None;
    }
    let mut roots = cas::poly_roots(&c).ok()?;
    if c.len() == 3 && roots.len() == 1 {
        roots.push(roots[0].clone());
    }
    if roots.len() != c.len() - 1 {
        return None;
    }
    Some((lead, roots))
}

fn from_roots(lead: &Expr, roots: &[Expr], k: &Expr) -> Expr {
    let mut f = vec![lead.clone()];
    for r in roots {
        f.push(sub(k.clone(), r.clone()));
    }
    calc::expand(&mul(f))
}

/// Solve the linear equations rows * v = rhs (more equations than unknowns allowed)
fn solve_overdetermined(mut rows: Vec<Vec<Expr>>, mut rhs: Vec<Expr>, n: usize) -> Option<Vec<Expr>> {
    let m = rows.len();
    let mut pivots = vec![];
    let mut r = 0;
    for col in 0..n {
        let Some(p) = (r..m).find(|&i| !cas::is_zero(&rows[i][col])) else {
            continue;
        };
        rows.swap(r, p);
        rhs.swap(r, p);
        let pv = rows[r][col].clone();
        for i in 0..m {
            if i != r && !cas::is_zero(&rows[i][col]) {
                let f = simplify(&div(rows[i][col].clone(), pv.clone()));
                for j in col..n {
                    rows[i][j] = simplify(&sub(rows[i][j].clone(), mul2(f.clone(), rows[r][j].clone())));
                }
                rhs[i] = simplify(&sub(rhs[i].clone(), mul2(f, rhs[r].clone())));
            }
        }
        pivots.push((r, col));
        r += 1;
    }
    // consistency
    for i in r..m {
        if !cas::is_zero(&rhs[i]) {
            return None;
        }
    }
    let mut v = vec![Expr::zero(); n];
    for (row, col) in pivots {
        v[col] = simplify(&div(rhs[row].clone(), rows[row][col].clone()));
    }
    Some(v)
}

/// Gosper: R(k) with T(k) = R(k) t(k), T(k+1) - T(k) = t(k); None when the
/// sum has no hypergeometric closed form (or the term is not hypergeometric)
pub fn gosper(t: &Expr, k: &str) -> Option<Expr> {
    let tf = binomials_to_factorials(t);
    let kv = Expr::sym(k);
    let next = subst(&tf, k, &add2(kv.clone(), Expr::one()));
    let ratio = simplify(&calc::together(&simplify(&div(next, tf.clone()))));
    if has_k_outside_poly(&ratio, k) {
        return None;
    }
    let (num, den) = calc::num_den(&ratio);
    let (la, mut ar) = split_poly(&num, k)?;
    let (lb, mut br) = split_poly(&den, k)?;
    let z = simplify(&div(la, lb));
    let mut cr: Vec<Expr> = vec![];
    // Gosper-Petkovsek: take out (k - alpha)/(k - alpha - h) as c(k+1)/c(k)
    loop {
        let mut found = None;
        'outer: for (i, a) in ar.iter().enumerate() {
            for (j, b) in br.iter().enumerate() {
                if let Some(h) = int_value(&sub(b.clone(), a.clone())) {
                    if (0..=200).contains(&h) {
                        found = Some((i, j, h));
                        break 'outer;
                    }
                }
            }
        }
        let Some((i, j, h)) = found else { break };
        let a = ar.remove(i);
        br.remove(j);
        for m in 1..=h {
            cr.push(simplify(&add2(a.clone(), Expr::int(m))));
        }
    }
    let one = Expr::one();
    let a_k = from_roots(&z, &ar, &kv);
    let b_k = from_roots(&one, &br, &kv);
    let b_km1 = calc::expand(&subst(&b_k, k, &sub(kv.clone(), one.clone())));
    let c_k = from_roots(&one, &cr, &kv);
    // a(k) x(k+1) - b(k-1) x(k) = c(k): degree of the polynomial x
    let pplus = cas::poly_coeffs(&calc::expand(&add2(a_k.clone(), b_km1.clone())), k)?;
    let pminus = cas::poly_coeffs(&calc::expand(&sub(a_k.clone(), b_km1.clone())), k)?;
    let degree = |c: &[Expr]| -> i64 {
        (0..c.len()).rev().find(|&i| !cas::is_zero(&c[i])).map(|i| i as i64).unwrap_or(-1)
    };
    let (lp, lm) = (degree(&pplus), degree(&pminus));
    let dc = (cr.len()) as i64;
    let d = if lp <= lm {
        dc - lm
    } else {
        let mut d = dc - lp + 1;
        let coef = if lp >= 1 { pminus.get((lp - 1) as usize).cloned().unwrap_or(Expr::zero()) } else { Expr::zero() };
        if let Some(d0) = int_value(&div(mul2(Expr::int(-2), coef), pplus[lp as usize].clone())) {
            d = d.max(d0 as i64);
        }
        d
    };
    if !(0..=40).contains(&d) {
        return None;
    }
    let d = d as usize;
    // unknown coefficients: x(k) = sum u_j k^j
    let names: Vec<String> = (0..=d).map(|j| format!("\u{1d462}{}", j)).collect();
    let xk = add((0..=d).map(|j| mul2(Expr::sym(&names[j]), pow(kv.clone(), Expr::int(j as i128)))).collect());
    let xk1 = subst(&xk, k, &add2(kv.clone(), one.clone()));
    let lhs = calc::expand(&sub(mul2(a_k, xk1), mul2(b_km1.clone(), xk.clone())));
    let eq = calc::expand(&sub(lhs, c_k.clone()));
    let coeffs = cas::poly_coeffs(&eq, k)?;
    let mut rows = vec![];
    let mut rhs = vec![];
    for c in &coeffs {
        let mut row = vec![];
        let mut rest = c.clone();
        for nm in &names {
            let cc = cas::poly_coeffs(&calc::expand(c), nm)?;
            let lin = cc.get(1).cloned().unwrap_or(Expr::zero());
            row.push(simplify(&lin));
            rest = subst(&rest, nm, &Expr::zero());
        }
        rows.push(row);
        rhs.push(simplify(&neg(rest)));
    }
    let v = solve_overdetermined(rows, rhs, d + 1)?;
    let mut x = xk;
    for (nm, val) in names.iter().zip(v) {
        x = subst(&x, nm, &val);
    }
    let r = simplify(&div(mul2(b_km1, x), c_k));
    Some(r)
}

/// the ratio must be a rational function of k: no k left in powers or functions
fn has_k_outside_poly(e: &Expr, k: &str) -> bool {
    match e {
        Sym(_) | Num(_) | Const(_) => false,
        Add(v) | Mul(v) => v.iter().any(|x| has_k_outside_poly(x, k)),
        Pow(b, p) => p.contains_sym(k) || (p.num().is_none_or(|n| !n.is_integer()) && b.contains_sym(k)) || has_k_outside_poly(b, k),
        _ => e.contains_sym(k),
    }
}

/// T(k+1) - T(k) = t(k) at sample values, with other symbols set too
fn check(t: &Expr, big_t: &Expr, k: &str) -> bool {
    let d = sub(subst(big_t, k, &add2(Expr::sym(k), Expr::one())), big_t.clone());
    let mut names = vec![k.to_string()];
    for s in t.symbols().into_iter().chain(big_t.symbols()) {
        if !names.contains(&s) {
            names.push(s);
        }
    }
    let nm: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
    let (ct, cd) = (numeric::compile(t, &nm), numeric::compile(&d, &nm));
    let mut good = 0;
    for kk in [3.0, 4.0, 5.0, 7.0, 9.0] {
        let mut v = vec![kk];
        for j in 1..names.len() {
            v.push(if j == 1 { 13.0 } else { 0.31 + 0.17 * j as f64 });
        }
        let (a, b) = (numeric::run(&ct, &v), numeric::run(&cd, &v));
        if !a.is_finite() || !b.is_finite() {
            continue;
        }
        if (a - b).abs() > 1e-8 * (1.0 + a.abs()) {
            return false;
        }
        good += 1;
    }
    good >= 2
}

/// sum of t(k) for k = a .. b (b symbolic) or a .. inf, by Gosper
pub fn gosper_sum(t: &Expr, k: &str, a: &Expr, b: &Expr, b_inf: bool) -> R<Option<Expr>> {
    let Some(r) = gosper(t, k) else { return Ok(None) };
    let big_t = mul2(r, t.clone());
    if !check(t, &big_t, k) {
        return Ok(None);
    }
    let at_a = simplify(&subst(&big_t, k, a));
    if b_inf {
        let tail = cas::limit(&big_t, k, &cas::Point::PosInf)
            .map_err(|_| "sum: the series diverges or its limit is not found".to_string())?;
        if numeric::value(&tail).is_infinite() || crate::print::show(&tail).contains("inf") {
            return Err("sum: the series diverges (its partial sums grow without bound)".into());
        }
        return Ok(Some(simplify(&sub(tail, at_a))));
    }
    let at_b = subst(&big_t, k, &add2(b.clone(), Expr::one()));
    let s = simplify(&sub(at_b, at_a));
    let f = cas::factor_poly(&s).unwrap_or_else(|| calc::factor(&s));
    Ok(Some(if f.size() <= s.size() { f } else { s }))
}

/// sum over k = 0..n of binomial(n, k) p(k) z^k (and binomial(n, k)^2)
pub fn binomial_theorem(t: &Expr, k: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() {
        return None;
    }
    let fs = match t {
        Mul(f) => f.clone(),
        o => vec![o.clone()],
    };
    let mut n = None;
    let mut squared = false;
    let mut rest = vec![];
    for f in fs {
        match &f {
            Apply(g, args) if g == "binomial" && args.len() == 2 && args[1] == Expr::sym(k) && !args[0].contains_sym(k) && n.is_none() => {
                n = Some(args[0].clone())
            }
            Pow(bb, p) if p.num().is_some_and(|q| q.is_integer() && q.as_int() == Some(2)) && n.is_none() => match &**bb {
                Apply(g, args) if g == "binomial" && args.len() == 2 && args[1] == Expr::sym(k) && !args[0].contains_sym(k) => {
                    n = Some(args[0].clone());
                    squared = true;
                }
                _ => rest.push(f.clone()),
            },
            _ => rest.push(f.clone()),
        }
    }
    let n = n?;
    if !cas::is_zero(&sub(b.clone(), n.clone())) {
        return None;
    }
    let rest = mul(rest);
    if squared {
        return rest.is_one().then(|| Apply("binomial".into(), vec![mul2(Expr::int(2), n.clone()), n]));
    }
    // rest = p(k) z^k: z is the limit of the ratio p(k+1)/p(k) z
    let kv = Expr::sym(k);
    let ratio = simplify(&div(subst(&rest, k, &add2(kv.clone(), Expr::one())), rest.clone()));
    let z = if ratio.contains_sym(k) {
        cas::limit(&ratio, k, &cas::Point::PosInf).ok()?
    } else {
        ratio
    };
    let p = simplify(&div(rest.clone(), pow(z.clone(), kv.clone())));
    let pc = cas::poly_coeffs(&calc::expand(&p), k)?;
    if pc.iter().any(|c| c.contains_sym(k)) {
        return None;
    }
    // sum binomial(n,k) k^j z^k = (z d/dz)^j (1 + z)^n
    let w = "\u{1d464}";
    let wv = Expr::sym(w);
    let mut g = pow(add2(Expr::one(), wv.clone()), n.clone());
    let mut total = vec![];
    for c in pc.iter() {
        total.push(mul2(c.clone(), g.clone()));
        g = simplify(&mul2(wv.clone(), calc::deriv(&g, w)));
    }
    let s = simplify(&subst(&add(total), w, &z));
    Some(calc::factor(&s))
}

/// sum over k >= a of c z^k/k!: c e^z minus the first terms
pub fn exp_series(t: &Expr, k: &str, a: &Expr) -> Option<Expr> {
    let tf = binomials_to_factorials(t);
    let kv = Expr::sym(k);
    let ratio = simplify(&div(subst(&tf, k, &add2(kv.clone(), Expr::one())), tf.clone()));
    // ratio = z/(k + 1)
    let z = simplify(&mul2(ratio, add2(kv.clone(), Expr::one())));
    if z.contains_sym(k) {
        return None;
    }
    let a0 = int_value(a)?;
    if !(0..=50).contains(&a0) {
        return None;
    }
    // t(k) = t(0) z^k/k!; t(0) found from t(a0)
    let ta = simplify(&subst(&tf, k, a));
    let c = simplify(&div(mul2(ta, Apply("factorial".into(), vec![Expr::int(a0)])), pow(z.clone(), Expr::int(a0))));
    let c = simplify(&c);
    let mut head = vec![];
    for j in 0..a0 {
        head.push(div(pow(z.clone(), Expr::int(j)), Expr::Num(crate::num::Number::from_bigint(cas::range_product(0, j)))));
    }
    Some(simplify(&mul2(c, sub(exp(z), add(head)))))
}
