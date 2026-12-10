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
    s.num()
        .filter(|n| n.is_exact() && n.is_integer())
        .and_then(|n| n.as_int())
}

/// lead * product (k - root) of a polynomial in k, roots with multiplicity
fn split_poly(p: &Expr, k: &str) -> Option<(Expr, Vec<Expr>)> {
    let c = cas::poly_coeffs(&calc::expand(p), k)?;
    let lead = c.last()?.clone();
    if c.len() == 1 {
        return Some((lead, vec![]));
    }
    let exact: Option<Vec<crate::num::Number>> =
        c.iter().map(|e| e.num().filter(|n| n.is_exact())).collect();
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
            if more.len() != rest.len() - 1
                || more.iter().any(|r| r.num().is_some_and(|n| !n.is_exact()))
            {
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
fn solve_overdetermined(
    mut rows: Vec<Vec<Expr>>,
    mut rhs: Vec<Expr>,
    n: usize,
) -> Option<Vec<Expr>> {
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
                    rows[i][j] = simplify(&sub(
                        rows[i][j].clone(),
                        mul2(f.clone(), rows[r][j].clone()),
                    ));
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
        (0..c.len())
            .rev()
            .find(|&i| !cas::is_zero(&c[i]))
            .map(|i| i as i64)
            .unwrap_or(-1)
    };
    let (lp, lm) = (degree(&pplus), degree(&pminus));
    let dc = (cr.len()) as i64;
    let d = if lp <= lm {
        dc - lm
    } else {
        let mut d = dc - lp + 1;
        let coef = if lp >= 1 {
            pminus
                .get((lp - 1) as usize)
                .cloned()
                .unwrap_or(Expr::zero())
        } else {
            Expr::zero()
        };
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
    let xk = add((0..=d)
        .map(|j| mul2(Expr::sym(&names[j]), pow(kv.clone(), Expr::int(j as i128))))
        .collect());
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
        Pow(b, p) => {
            p.contains_sym(k)
                || (p.num().is_none_or(|n| !n.is_integer()) && b.contains_sym(k))
                || has_k_outside_poly(b, k)
        }
        _ => e.contains_sym(k),
    }
}

/// T(k+1) - T(k) = t(k) at sample values, with other symbols set too
fn check(t: &Expr, big_t: &Expr, k: &str) -> bool {
    let d = sub(
        subst(big_t, k, &add2(Expr::sym(k), Expr::one())),
        big_t.clone(),
    );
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
    let Some(r) = gosper(t, k) else {
        return Ok(None);
    };
    let big_t = mul2(r, t.clone());
    if !check(t, &big_t, k) {
        return Ok(None);
    }
    let at_a = simplify(&subst(&big_t, k, a));
    if b_inf {
        // a limit that is not found leaves the sum to the other rules
        let Ok(tail) = cas::limit(&big_t, k, &cas::Point::PosInf) else {
            return Ok(None);
        };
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
            Apply(g, args)
                if g == "binomial"
                    && args.len() == 2
                    && args[1] == Expr::sym(k)
                    && !args[0].contains_sym(k)
                    && n.is_none() =>
            {
                n = Some(args[0].clone())
            }
            Pow(bb, p)
                if p.num()
                    .is_some_and(|q| q.is_integer() && q.as_int() == Some(2))
                    && n.is_none() =>
            {
                match &**bb {
                    Apply(g, args)
                        if g == "binomial"
                            && args.len() == 2
                            && args[1] == Expr::sym(k)
                            && !args[0].contains_sym(k) =>
                    {
                        n = Some(args[0].clone());
                        squared = true;
                    }
                    _ => rest.push(f.clone()),
                }
            }
            _ => rest.push(f.clone()),
        }
    }
    let n = n?;
    if !cas::is_zero(&sub(b.clone(), n.clone())) {
        return None;
    }
    let rest = mul(rest);
    if squared {
        return rest
            .is_one()
            .then(|| Apply("binomial".into(), vec![mul2(Expr::int(2), n.clone()), n]));
    }
    // rest = p(k) z^k: z is the limit of the ratio p(k+1)/p(k) z
    let kv = Expr::sym(k);
    let ratio = simplify(&div(
        subst(&rest, k, &add2(kv.clone(), Expr::one())),
        rest.clone(),
    ));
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
    let ratio = simplify(&div(
        subst(&tf, k, &add2(kv.clone(), Expr::one())),
        tf.clone(),
    ));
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
    let c = simplify(&div(
        mul2(ta, Apply("factorial".into(), vec![Expr::int(a0)])),
        pow(z.clone(), Expr::int(a0)),
    ));
    let c = simplify(&c);
    let mut head = vec![];
    for j in 0..a0 {
        head.push(div(
            pow(z.clone(), Expr::int(j)),
            Expr::Num(crate::num::Number::from_bigint(cas::range_product(0, j))),
        ));
    }
    Some(simplify(&mul2(c, sub(exp(z), add(head)))))
}

/// sum over k >= a of t0 z^k/(2k)! (cosh, cos) or t0 z^k/(2k + 1)! (sinh, sin)
pub fn trig_series(t: &Expr, k: &str, a: &Expr) -> Option<Expr> {
    use crate::expr::Func;
    let tf = binomials_to_factorials(t);
    let kv = Expr::sym(k);
    let a0 = int_value(a)?;
    if !(0..=50).contains(&a0) {
        return None;
    }
    let ratio = simplify(&div(
        subst(&tf, k, &add2(kv.clone(), Expr::one())),
        tf.clone(),
    ));
    for odd in [0i128, 1] {
        // ratio = z/((2k + 1 + odd)(2k + 2 + odd))
        let q = mul2(
            add2(mul2(Expr::int(2), kv.clone()), Expr::int(1 + odd)),
            add2(mul2(Expr::int(2), kv.clone()), Expr::int(2 + odd)),
        );
        let z = simplify(&calc::expand(&mul2(ratio.clone(), q)));
        if z.contains_sym(k) || z.is_zero() {
            continue;
        }
        let fact = |n: i128| Expr::Num(crate::num::Number::from_bigint(cas::range_product(0, n)));
        // t(k) = c z^k/(2k + odd)!
        let ta = simplify(&subst(&tf, k, a));
        let c = simplify(&div(
            mul2(ta, fact(2 * a0 + odd)),
            pow(z.clone(), Expr::int(a0)),
        ));
        let neg_z = simplify(&neg(z.clone()));
        let negative =
            neg_z.is_negative_term() == false && (z.is_negative_term() || numeric::value(&z) < 0.0);
        let (w, circ) = if negative {
            (neg_z, true)
        } else {
            (z.clone(), false)
        };
        // cos, cosh and sin(r)/r are even in r: either square root will do, so x for x^2
        let half = |f: &Expr| -> Option<Expr> {
            match f {
                Pow(b, e) => e
                    .num()
                    .filter(|n| n.is_integer() && n.as_int().is_some_and(|m| m % 2 == 0))
                    .map(|n| pow((**b).clone(), Expr::int(n.as_int().unwrap() / 2))),
                Num(n) if n.is_exact() && n.to_f64() > 0.0 => Some(cas::rsqrt(f)),
                _ => None,
            }
        };
        let r = match &w {
            Mul(fs) => fs.iter().map(half).collect::<Option<Vec<_>>>().map(mul),
            o => half(o),
        }
        .unwrap_or_else(|| cas::rsqrt(&w));
        let whole = match (odd, circ) {
            (0, true) => func(Func::Cos, r),
            (0, false) => func(Func::Cosh, r),
            (_, true) => div(func(Func::Sin, r.clone()), r),
            (_, false) => div(func(Func::Sinh, r.clone()), r),
        };
        let mut head = vec![];
        for j in 0..a0 {
            head.push(div(pow(z.clone(), Expr::int(j)), fact(2 * j + odd)));
        }
        return Some(simplify(&mul2(c, sub(whole, add(head)))));
    }
    None
}

// ---------- infinite sums of rational terms ----------
//
// A rational term P(k)/Q(k) (or (-1)^k times one) is split into partial
// fractions c/(k - r)^j. Summed from k = a to infinity each piece is a Hurwitz
// zeta value c Z_j(a - r), Z_j(x) = sum over n >= 0 of 1/(n + x)^j; for j = 1
// the pieces only converge together (their c add up to 0) and Z_1 stands for
// -digamma(x) - eulergamma, whose constants then cancel. The alternating
// sum of 1/(n + x)^j is 2^-j (Z_j(x/2) - Z_j((x + 1)/2)).
// Closed forms come from
//   Z_j(x) = Z_j(x + 1) + 1/x^j                       (shift)
//   Z_j(x) + (-1)^j Z_j(1 - x) = S_j(x)               (reflection)
//   S_j(x) = (-1)^(j-1)/(j-1)! d^(j-1)/dx^(j-1) pi cot(pi x)
//   Z_j(1) = zeta(j), Z_j(1/2) = (2^j - 1) zeta(j)
//   Z_1(p/q) by Gauss's digamma theorem,
// and a piece left over at another rational x stays a polygamma value.

struct Piece {
    c: Expr,
    j: u32,
    x: Expr,
}

fn exact_rat(e: &Expr) -> Option<crate::num::Number> {
    e.num().filter(|n| n.is_exact() && n.big().is_some())
}

/// the integer n with x - n in (0, 1], for a rational x
fn floor_shift(x: &crate::num::Number) -> Option<i128> {
    let (p, q) = (x.numer()?, x.denom()?);
    // ceil(p/q) - 1
    let c = if p >= 0 { (p + q - 1) / q } else { -((-p) / q) };
    Some(c - 1)
}

/// Z_j(x + m) written as Z_j(x) plus a finite sum; returns that finite sum
fn shift_sum(j: u32, x: &Expr, m: i128) -> Expr {
    let jj = Expr::int(j as i128);
    let mut t = vec![];
    if m >= 0 {
        // Z(x + m) = Z(x) - sum_{i=0}^{m-1} 1/(x + i)^j
        for i in 0..m {
            t.push(neg(pow(add2(x.clone(), Expr::int(i)), neg(jj.clone()))));
        }
    } else {
        // Z(x - m') = Z(x) + sum_{i=1}^{m'} 1/(x - i)^j
        for i in 1..=(-m) {
            t.push(pow(sub(x.clone(), Expr::int(i)), neg(jj.clone())));
        }
    }
    add(t)
}

/// cot(pi x), with cot(pi (n + i y)) = -i coth(pi y) and cot(pi (n + 1/2 + i y)) = -i tanh(pi y)
fn cot_pi(x: &Expr) -> Expr {
    use crate::expr::{Const, Func};
    // cot has period 1 in x
    if let Add(v) = x {
        if let Some(n) = v.iter().find_map(|t| exact_rat(t).filter(|n| !n.is_zero())) {
            let whole = if n.is_integer() {
                n.as_int()
            } else {
                floor_shift(&n)
            };
            if let Some(m) = whole.filter(|m| *m != 0) {
                return cot_pi(&simplify(&sub(x.clone(), Expr::int(m))));
            }
        }
    }
    let i = Expr::Const(Const::I);
    // x = c + i w with a rational c and w free of i (letters allowed): cot(pi (c + i w)) is
    // -i coth(pi w) for whole c and -i tanh(pi w) for c a half
    {
        let terms = match x {
            Add(v) => v.clone(),
            o => vec![o.clone()],
        };
        let (cs, rest): (Vec<Expr>, Vec<Expr>) =
            terms.into_iter().partition(|t| exact_rat(t).is_some());
        let c = exact_rat(&simplify(&add(cs))).unwrap_or(crate::num::Number::zero());
        if !rest.is_empty() {
            let w = simplify(&div(add(rest), i.clone()));
            if !w.contains_const_i()
                && !w.symbols().is_empty()
                && c.mul(crate::num::Number::int(2)).is_integer()
            {
                let y = mul2(pi(), w);
                return if c.is_integer() {
                    neg(div(i, func(Func::Tanh, y)))
                } else {
                    neg(mul2(i, func(Func::Tanh, y)))
                };
            }
        }
    }
    let re = simplify(&div(
        add2(x.clone(), crate::extra_cmd::conjugate(x)),
        Expr::int(2),
    ));
    let im = simplify(&div(
        sub(x.clone(), crate::extra_cmd::conjugate(x)),
        mul2(Expr::int(2), Expr::Const(Const::I)),
    ));
    if let Some(r) = exact_rat(&re) {
        if !im.is_zero() && im.symbols().is_empty() {
            let twice = r.mul(crate::num::Number::int(2));
            if twice.is_integer() {
                let y = mul2(pi(), im);
                return if r.is_integer() {
                    neg(div(i, func(Func::Tanh, y)))
                } else {
                    neg(mul2(i, func(Func::Tanh, y)))
                };
            }
        }
    }
    if !im.is_zero() && im.symbols().is_empty() && re.symbols().is_empty() {
        // cot(pi (a + i b)) = (sin(2 pi a) - i sinh(2 pi b))/(cosh(2 pi b) - cos(2 pi a))
        let (a2, b2) = (
            mul(vec![Expr::int(2), pi(), re]),
            mul(vec![Expr::int(2), pi(), im]),
        );
        let den = sub(func(Func::Cosh, b2.clone()), func(Func::Cos, a2.clone()));
        return simplify(&div(
            sub(func(Func::Sin, a2), mul2(i, func(Func::Sinh, b2))),
            den,
        ));
    }
    let t = simplify(&func(Func::Tan, mul2(pi(), x.clone())));
    simplify(&div(Expr::one(), t))
}

/// S_j(x) = sum over all integers n of 1/(n + x)^j (principal value for j = 1)
fn reflection(j: u32, x: &Expr) -> Expr {
    // d/dt cot(pi t) = -pi (1 + cot^2): the m-th derivative is a polynomial in c = cot(pi t)
    let c = "c__";
    let mut p = Expr::sym(c);
    for _ in 1..j {
        p = calc::expand(&mul(vec![
            neg(pi()),
            add2(Expr::one(), pow(Expr::sym(c), Expr::int(2))),
            calc::deriv(&p, c),
        ]));
    }
    let mut fact = 1i128;
    for m in 1..j as i128 {
        fact *= m;
    }
    let sign = if (j - 1) % 2 == 0 { 1 } else { -1 };
    let v = subst(&p, c, &cot_pi(x));
    simplify(&mul(vec![rat(sign, fact), pi(), v]))
}

/// Z_j(x) for x = p/q in (0, 1], Z_1 without its -eulergamma; None when only a polygamma says it
fn zeta_at_rational(j: u32, x: &crate::num::Number) -> Option<Expr> {
    zeta_at_rational_with(j, x, 12, true)
}

/// Z_j(x) = sum over n >= 0 of 1/(n + x)^j for a rational x > 0, exactly, when it is
/// zeta, pi, catalan and logs (j = 1: Z_1(x) + eulergamma = -digamma(x));
/// Gauss's digamma theorem only for denominators up to max_q
pub fn hurwitz_exact(j: u32, x: &crate::num::Number, max_q: i128) -> Option<Expr> {
    if x.is_negative() || x.is_zero() {
        return None;
    }
    let m = floor_shift(x)?;
    if m > 10_000 {
        return None;
    }
    let y = Expr::Num(x.clone()).num()?;
    let y = y.sub(crate::num::Number::int(m));
    let z = zeta_at_rational_with(j, &y, max_q, false)?;
    // Z(y + m) = Z(y) - sum_{i<m} 1/(y + i)^j
    Some(simplify(&add2(z, shift_sum(j, &Expr::Num(y), m))))
}

fn zeta_at_rational_with(
    j: u32,
    x: &crate::num::Number,
    max_q: i128,
    allow_polygamma: bool,
) -> Option<Expr> {
    use crate::expr::Func;
    let jj = Expr::int(j as i128);
    let zeta = |s: Expr| crate::special::apply("zeta", vec![s]);
    if x.is_one() {
        return Some(if j == 1 { Expr::zero() } else { zeta(jj) });
    }
    let (p, q) = (x.numer()?, x.denom()?);
    if q == 2 {
        if j == 1 {
            return Some(mul2(Expr::int(2), log_split(&Expr::int(2))));
        }
        return Some(simplify(&mul2(
            sub(pow(Expr::int(2), jj.clone()), Expr::one()),
            zeta(jj),
        )));
    }
    if j == 2 && q == 4 {
        // polygamma(1, 1/4) = pi^2 + 8 catalan, polygamma(1, 3/4) = pi^2 - 8 catalan
        let g = mul2(Expr::int(8), Expr::Const(crate::expr::Const::Catalan));
        let p2 = pow(pi(), Expr::int(2));
        return Some(if p == 1 { add2(p2, g) } else { sub(p2, g) });
    }
    if j == 1 && q <= max_q {
        // Gauss: digamma(p/q) = -eulergamma - log(2 q) - pi/2 cot(pi p/q) + 2 sum_{n=1}^{ceil(q/2)-1} cos(2 pi n p/q) log sin(pi n/q)
        let mut t = vec![
            log_split(&Expr::int(2 * q)),
            mul2(div(pi(), Expr::int(2)), cot_pi(&rat(p, q))),
        ];
        for n in 1..((q + 1) / 2) {
            let cs = simplify(&func(Func::Cos, mul2(rat(2 * n * p, q), pi())));
            let sn = simplify(&func(Func::Sin, mul2(rat(n, q), pi())));
            t.push(mul(vec![Expr::int(-2), cs, log_split(&sn)]));
        }
        return Some(add(t));
    }
    if j >= 2 && allow_polygamma {
        // Z_j(x) = (-1)^j polygamma(j - 1, x)/(j - 1)!
        let mut fact = 1i128;
        for m in 1..j as i128 {
            fact *= m;
        }
        let s = if j % 2 == 0 { 1 } else { -1 };
        return Some(mul2(
            rat(s, fact),
            crate::special::apply(
                "polygamma",
                vec![Expr::int(j as i128 - 1), Expr::Num(x.clone())],
            ),
        ));
    }
    None
}

/// the integer x + y, when it is one
fn int_sum(a: &Expr, b: &Expr) -> Option<i128> {
    exact_rat(&simplify(&add2(a.clone(), b.clone())))
        .filter(|n| n.is_integer())
        .and_then(|n| n.as_int())
}

/// num/factor^m as a sum of c/(k - r)^j over the roots r of factor: the
/// Laurent coefficients of num(r + t)/(t G(t))^m with factor(r + t) = t G(t)
fn principal_parts(
    num: &[crate::num::Number],
    factor: &[crate::num::Number],
    m: u32,
) -> Option<Vec<(Expr, u32, Expr)>> {
    let fc: Vec<Expr> = factor.iter().map(|c| Expr::Num(c.clone())).collect();
    let nc: Vec<Expr> = num.iter().map(|c| Expr::Num(c.clone())).collect();
    let d = fc.len() - 1;
    let roots: Vec<Expr> = match d {
        1 => vec![simplify(&neg(div(fc[0].clone(), fc[1].clone())))],
        2 => {
            let disc = simplify(&sub(
                pow(fc[1].clone(), Expr::int(2)),
                mul(vec![Expr::int(4), fc[2].clone(), fc[0].clone()]),
            ));
            let sd = cas::rsqrt(&disc);
            let two_a = mul2(Expr::int(2), fc[2].clone());
            vec![
                simplify(&div(add2(neg(fc[1].clone()), sd.clone()), two_a.clone())),
                simplify(&div(sub(neg(fc[1].clone()), sd), two_a)),
            ]
        }
        3 | 4 => {
            let r = cas::poly_roots(&fc).ok()?;
            if r.len() != d || r.iter().any(has_float) {
                return None;
            }
            r
        }
        _ => return None,
    };
    let m = m as usize;
    // coefficients of p(r + t) in t, up to t^(top)
    let shifted = |p: &[Expr], r: &Expr, top: usize| -> Vec<Expr> {
        (0..=top)
            .map(|i| {
                let mut t = vec![];
                for (l, c) in p.iter().enumerate().skip(i) {
                    let b = crate::cas::binomial(l as i128, i as i128);
                    t.push(mul(vec![
                        b,
                        c.clone(),
                        pow(r.clone(), Expr::int((l - i) as i128)),
                    ]));
                }
                simplify(&add(t))
            })
            .collect()
    };
    let mut out = vec![];
    for r in roots {
        let b = shifted(&fc, &r, m + 1);
        if !cas::is_zero(&b[0]) {
            return None;
        }
        let g: Vec<Expr> = b[1..].to_vec(); // G(t), at least m terms
        // H = G^m to order m - 1
        let mut h = vec![Expr::one()];
        for _ in 0..m {
            let mut nh = vec![Expr::zero(); m];
            for (i, hi) in h.iter().enumerate() {
                for (l, gl) in g.iter().enumerate() {
                    if i + l < m {
                        nh[i + l] = add2(nh[i + l].clone(), mul2(hi.clone(), gl.clone()));
                    }
                }
            }
            h = nh.iter().map(simplify).collect();
        }
        let n = shifted(&nc, &r, m - 1);
        if cas::is_zero(&h[0]) {
            return None;
        }
        let mut q: Vec<Expr> = vec![];
        for i in 0..m {
            let mut t = n.get(i).cloned().unwrap_or(Expr::zero());
            for l in 1..=i {
                t = sub(t, mul2(h[l].clone(), q[i - l].clone()));
            }
            q.push(simplify(&div(t, h[0].clone())));
        }
        for (i, c) in q.into_iter().enumerate() {
            if !cas::is_zero(&c) {
                out.push((c, (m - i) as u32, r.clone()));
            }
        }
    }
    Some(out)
}

fn has_float(e: &Expr) -> bool {
    if let Num(n) = e {
        return !n.is_exact();
    }
    let mut found = false;
    e.map_children(&mut |c| {
        found = found || has_float(c);
        c.clone()
    });
    found
}

/// log of a number like 3*sqrt(3)/2 as a sum of logs of primes
fn log_split(v: &Expr) -> Expr {
    use crate::expr::Func;
    let mut parts: Vec<(i128, crate::num::Number)> = vec![]; // (base, exponent)
    let factors: Vec<Expr> = match v {
        Mul(f) => f.clone(),
        o => vec![o.clone()],
    };
    for f in &factors {
        let (base, ex) = match f {
            Pow(b, e) => ((**b).clone(), e.num()),
            o => (o.clone(), Some(crate::num::Number::one())),
        };
        let (Some(bn), Some(ex)) = (exact_rat(&base), ex) else {
            return func(Func::Log, v.clone());
        };
        for (val, sign) in [(bn.numer(), 1), (bn.denom(), -1)] {
            let Some(mut n) = val else {
                return func(Func::Log, v.clone());
            };
            if n < 0 || n > 1_000_000 {
                return func(Func::Log, v.clone());
            }
            let mut p = 2;
            while n > 1 {
                while n % p == 0 {
                    n /= p;
                    parts.push((p, ex.mul(crate::num::Number::int(sign))));
                }
                p += 1;
            }
        }
    }
    add(parts
        .into_iter()
        .map(|(p, e)| mul2(Expr::Num(e), func(Func::Log, Expr::int(p))))
        .collect())
}

/// (-1)^(...k...) somewhere in e
fn has_sign_power(e: &Expr, k: &str) -> bool {
    if let Pow(b, x) = e {
        if b.num().is_some_and(|n| n.is_exact() && n.to_f64() == -1.0) && x.contains_sym(k) {
            return true;
        }
    }
    let mut found = false;
    e.map_children(&mut |c| {
        found = found || has_sign_power(c, k);
        c.clone()
    });
    found
}

/// sum over k >= a0 of a rational function of k, or (-1)^k times one
pub fn rational_series(f: &Expr, k: &str, a0: i128) -> R<Option<Expr>> {
    let kv = Expr::sym(k);
    let sgn = pow(Expr::int(-1), kv.clone());
    let (g, alt) = if has_sign_power(f, k) {
        (simplify(&div(f.clone(), sgn.clone())), true)
    } else {
        (f.clone(), false)
    };
    let params: Vec<String> = g.symbols().into_iter().filter(|s| s != k).collect();
    if !params.is_empty() {
        return Ok(parametric_series(&g, k, a0, alt, f, &params));
    }
    let Ok((poly, pieces)) = crate::laplace::partial_fractions(&g, k) else {
        return Ok(None);
    };
    if pieces.is_empty() {
        return Ok(None);
    }
    if poly.iter().any(|c| !c.is_zero()) {
        return Err("sum: the series diverges (its terms do not go to 0)".into());
    }
    // the pieces c/(k - r)^j
    let mut raw: Vec<(Expr, u32, Expr)> = vec![];
    for p in &pieces {
        match principal_parts(&p.num, &p.factor, p.power) {
            Some(v) => raw.extend(v),
            None => return Ok(None),
        }
    }
    series_from_pieces(raw, k, a0, alt, f, &[])
}

/// a term with letters besides k: one quadratic (or linear) denominator in k,
/// its roots by the formula, as in 1/(k^2 + a^2)
fn parametric_series(
    g: &Expr,
    k: &str,
    a0: i128,
    alt: bool,
    f: &Expr,
    params: &[String],
) -> Option<Expr> {
    let (n, d) = calc::num_den(&calc::together(g));
    let dc = cas::poly_coeffs(&calc::expand(&d), k)?;
    let nc = cas::poly_coeffs(&calc::expand(&n), k)?;
    if dc.len() != 3 || nc.len() > 2 || dc.iter().chain(nc.iter()).any(|c| c.contains_sym(k)) {
        return None;
    }
    let (c0, c1, c2) = (dc[0].clone(), dc[1].clone(), dc[2].clone());
    let (n0, n1) = (nc[0].clone(), nc.get(1).cloned().unwrap_or(Expr::zero()));
    // sqrt of the discriminant: i u for -u^2, u for u^2 (both roots are used, so the branch does not matter)
    let disc = simplify(&calc::expand(&sub(
        pow(c1.clone(), Expr::int(2)),
        mul(vec![Expr::int(4), c2.clone(), c0.clone()]),
    )));
    let half = |e: &Expr| -> Option<Expr> {
        let f = match e {
            Mul(v) => v.clone(),
            o => vec![o.clone()],
        };
        let mut out = vec![];
        for t in f {
            match &t {
                Pow(b, x)
                    if x.num().is_some_and(|m| {
                        m.is_integer() && m.as_int().is_some_and(|m| m % 2 == 0)
                    }) =>
                {
                    out.push(pow(
                        (**b).clone(),
                        Expr::int(x.num().unwrap().as_int().unwrap() / 2),
                    ))
                }
                Num(m) if m.is_exact() && !m.is_negative() => out.push(cas::rsqrt(&t)),
                _ => return None,
            }
        }
        Some(mul(out))
    };
    let sd = match half(&simplify(&neg(disc.clone()))) {
        Some(u) => mul2(Expr::Const(crate::expr::Const::I), u),
        None => half(&disc)?,
    };
    let two_a = mul2(Expr::int(2), c2.clone());
    let r1 = simplify(&div(add2(neg(c1.clone()), sd.clone()), two_a.clone()));
    let r2 = simplify(&div(sub(neg(c1), sd), two_a));
    if cas::is_zero(&sub(r1.clone(), r2.clone())) {
        return None;
    }
    let mut raw = vec![];
    for (r, o) in [(&r1, &r2), (&r2, &r1)] {
        let c = simplify(&div(
            add2(mul2(n1.clone(), r.clone()), n0.clone()),
            mul2(c2.clone(), sub(r.clone(), o.clone())),
        ));
        raw.push((c, 1, r.clone()));
    }
    series_from_pieces(raw, k, a0, alt, f, params)
        .ok()
        .flatten()
}

/// the sum from the pieces c/(k - r)^j of the term
fn series_from_pieces(
    raw: Vec<(Expr, u32, Expr)>,
    k: &str,
    a0: i128,
    alt: bool,
    f: &Expr,
    params: &[String],
) -> R<Option<Expr>> {
    // a pole at a summed integer
    for (_, _, r) in &raw {
        if let Some(n) = exact_rat(r)
            .filter(|n| n.is_integer())
            .and_then(|n| n.as_int())
        {
            if n >= a0 {
                return Err(format!("sum: the term is infinite at {} = {}", k, n));
            }
        }
    }
    let mut terms: Vec<Piece> = vec![];
    let mut extra: Vec<Expr> = vec![];
    for (c, j, r) in raw {
        let x = simplify(&sub(Expr::int(a0), r));
        if alt {
            // (-1)^a0 2^-j (Z_j(x/2) - Z_j((x+1)/2))
            let s = if a0 % 2 == 0 { 1 } else { -1 };
            let w = simplify(&mul2(c, rat(s, 1i128 << j)));
            terms.push(Piece {
                c: w.clone(),
                j,
                x: simplify(&div(x.clone(), Expr::int(2))),
            });
            terms.push(Piece {
                c: neg(w),
                j,
                x: simplify(&div(add2(x, Expr::one()), Expr::int(2))),
            });
        } else {
            terms.push(Piece { c, j, x });
        }
    }
    if !alt {
        let ones: Vec<Expr> = terms
            .iter()
            .filter(|t| t.j == 1)
            .map(|t| t.c.clone())
            .collect();
        if !cas::is_zero(&simplify(&add(ones))) {
            return Err("sum: the series diverges (its terms shrink only like 1/k, as in the harmonic series)".into());
        }
    }
    // rational x into (0, 1]
    for t in terms.iter_mut() {
        if let Some(xr) = exact_rat(&t.x) {
            let m = floor_shift(&xr).ok_or("sum: the numbers are too large")?;
            if m != 0 {
                let y = simplify(&sub(t.x.clone(), Expr::int(m)));
                extra.push(mul2(t.c.clone(), shift_sum(t.j, &y, m)));
                t.x = y;
            }
        }
    }
    // merge equal arguments, then pair x with 1 - x
    let mut merged: Vec<Piece> = vec![];
    for t in terms {
        // arguments an integer apart: Z(x + d) = Z(x) + a finite sum
        let found = merged.iter_mut().find_map(|m| {
            if m.j != t.j {
                return None;
            }
            int_sum(&t.x, &neg(m.x.clone())).map(|d| (m, d))
        });
        if let Some((m, d)) = found {
            if d != 0 {
                extra.push(mul2(t.c.clone(), shift_sum(t.j, &m.x, d)));
            }
            m.c = simplify(&add2(m.c.clone(), t.c));
        } else {
            merged.push(t);
        }
    }
    merged.retain(|t| !cas::is_zero(&t.c));
    let mut out = extra;
    let mut used = vec![false; merged.len()];
    for i in 0..merged.len() {
        if used[i] {
            continue;
        }
        used[i] = true;
        let (j, x) = (merged[i].j, merged[i].x.clone());
        let mut c1 = merged[i].c.clone();
        let half =
            exact_rat(&x).is_some_and(|n| n.mul(crate::num::Number::int(2)).is_one() || n.is_one());
        if !half {
            for l in i + 1..merged.len() {
                if used[l] || merged[l].j != j {
                    continue;
                }
                let Some(n) = int_sum(&x, &merged[l].x) else {
                    continue;
                };
                used[l] = true;
                let c2 = merged[l].c.clone();
                // Z(y) with y = (1 - x) + (n - 1)
                let one_minus = simplify(&sub(Expr::one(), x.clone()));
                out.push(mul2(c2.clone(), shift_sum(j, &one_minus, n - 1)));
                // c2 Z(1 - x) = (-1)^j c2 (S(x) - Z(x))
                let s = if j % 2 == 0 { 1 } else { -1 };
                out.push(mul2(mul2(Expr::int(s), c2.clone()), reflection(j, &x)));
                c1 = simplify(&sub(c1, mul2(Expr::int(s), c2)));
                break;
            }
        }
        if cas::is_zero(&c1) {
            continue;
        }
        let Some(xr) = exact_rat(&x) else {
            if std::env::var("GALILEO_DEBUG_SUM").is_ok() {
                eprintln!(
                    "rational_series: unpaired {} with {}",
                    crate::print::show(&x),
                    crate::print::show(&c1)
                );
            }
            return Ok(None);
        };
        let Some(z) = zeta_at_rational(j, &xr) else {
            return Ok(None);
        };
        out.push(mul2(c1, z));
    }
    let res = simplify(&add(out));
    if std::env::var("GALILEO_DEBUG_SUM").is_ok() {
        eprintln!("rational_series: {}", crate::print::show(&res));
    }
    let res = [calc::expand(&res), crate::ratfun::tidy(&res), res]
        .into_iter()
        .min_by_key(|c| crate::print::show(c).len())
        .unwrap();
    if res.symbols().iter().any(|s| !params.contains(s)) {
        return Ok(None);
    }
    // a guard against slips: the closed form must match the numbers (letters at sample values)
    let (mut fs, mut rs) = (f.clone(), res.clone());
    for (j, p) in params.iter().enumerate() {
        let v = Expr::float(0.7 + 0.13 * j as f64);
        fs = subst(&fs, p, &v);
        rs = subst(&rs, p, &v);
    }
    let v = crate::cnum::ceval(&rs, &[])
        .filter(|v| v.im.abs() <= 1e-9 * (1.0 + v.re.abs()))
        .map_or(f64::NAN, |v| v.re);
    if let Some(s) = numeric_series(&fs, k, a0) {
        if !v.is_finite() || (v - s).abs() > 1e-7 * (1.0 + s.abs()) {
            if std::env::var("GALILEO_DEBUG_SUM").is_ok() {
                eprintln!("rational_series: check failed {} vs {}", v, s);
            }
            return Ok(None);
        }
    }
    Ok(Some(res))
}

/// sum over k >= a0 of f(k) in floating point, when the partial sums settle:
/// geometric and power-law tails by Richardson extrapolation, alternating
/// series by repeated averaging of the partial sums. None when unsure.
pub fn numeric_series(f: &Expr, k: &str, a0: i128) -> Option<f64> {
    use crate::cnum::{C, ceval};
    let term = |j: i128| -> Option<f64> {
        let v = ceval(f, &[(k, C::new(j as f64, 0.0))]).or_else(|| {
            // factorials, binomials: exactly, then in digits
            let v = numeric::value(&simplify(&subst(f, k, &Expr::int(j))));
            v.is_finite().then(|| C::new(v, 0.0))
        })?;
        (v.re.is_finite() && v.im.abs() <= 1e-12 * v.re.abs().max(1e-300)).then_some(v.re)
    };
    const N: usize = 4096;
    let mut s = Vec::with_capacity(N + 1);
    let mut acc = 0.0f64;
    let mut comp = 0.0f64;
    let mut terms = Vec::with_capacity(N);
    let mut tiny = 0;
    for j in 0..N as i128 {
        let t = term(a0 + j)?;
        terms.push(t);
        // a fast (geometric or faster) tail: stop once the terms no longer change the sum
        tiny = if acc != 0.0 && t.abs() <= 1e-18 * acc.abs() {
            tiny + 1
        } else {
            0
        };
        if tiny >= 20 {
            return Some(acc);
        }
        // Kahan summation
        let y = t - comp;
        let z = acc + y;
        comp = (z - acc) - y;
        acc = z;
        s.push(acc);
    }
    let tail = &terms[N - 64..];
    let alternating = tail.windows(2).all(|w| w[0] * w[1] < 0.0);
    if alternating {
        // repeated averaging of the last partial sums
        let mut row: Vec<f64> = s[N - 40..].to_vec();
        let mut prev = f64::NAN;
        let mut best = row[row.len() - 1];
        for _ in 0..30 {
            if row.len() < 2 {
                break;
            }
            row = row.windows(2).map(|w| 0.5 * (w[0] + w[1])).collect();
            prev = best;
            best = row[row.len() - 1];
        }
        return ((best - prev).abs() <= 1e-10 * (1.0 + best.abs())).then_some(best);
    }
    if !tail.iter().all(|t| *t >= 0.0) && !tail.iter().all(|t| *t <= 0.0) {
        return None;
    }
    // Richardson on S(n) for n = 64, 128, ..., 4096, error in powers of 1/n
    let ns: Vec<usize> = (6..=12).map(|e| 1usize << e).collect();
    let mut tab: Vec<Vec<f64>> = vec![ns.iter().map(|n| s[n - 1]).collect()];
    for p in 1..ns.len() {
        let last = &tab[p - 1];
        let f2 = 2f64.powi(p as i32);
        let next: Vec<f64> = (1..last.len())
            .map(|i| (f2 * last[i] - last[i - 1]) / (f2 - 1.0))
            .collect();
        tab.push(next);
    }
    // the best two estimates along the diagonal must agree
    let diag: Vec<f64> = tab.iter().filter_map(|r| r.last().copied()).collect();
    let (mut best, mut err) = (f64::NAN, f64::INFINITY);
    for w in diag.windows(2) {
        let e = (w[1] - w[0]).abs();
        if e < err {
            err = e;
            best = w[1];
        }
    }
    (best.is_finite() && err <= 1e-9 * (1.0 + best.abs())).then_some(best)
}

/// sum for k = a0 .. b (b a formula) of a rational function of k with rational
/// poles: sum of 1/(k - r)^j = harmonic(b - r, j) - harmonic(a0 - 1 - r, j)
pub fn rational_finite(f: &Expr, k: &str, a0: i128, b: &Expr) -> Option<Expr> {
    if f.symbols().iter().any(|s| s != k) {
        return None;
    }
    let (poly, pieces) = crate::laplace::partial_fractions(f, k).ok()?;
    if pieces.is_empty() {
        return None;
    }
    // a polynomial part (k/(k + 1) = 1 - 1/(k + 1)) is summed on its own
    if poly.iter().any(|c| !c.is_zero()) {
        let ks = Expr::sym(k);
        let p = add(poly
            .iter()
            .enumerate()
            .map(|(i, c)| mul2(Expr::Num(c.clone()), pow(ks.clone(), Expr::int(i as i128))))
            .collect());
        let rest = simplify(&sub(f.clone(), p.clone()));
        let sp = crate::extra_cmd::symbolic_sum(&p, k, &Expr::int(a0), b, false).ok()?;
        let sr = rational_finite(&rest, k, a0, b)?;
        return Some(simplify(&add2(sp, sr)));
    }
    let h = |x: Expr, j: u32| {
        let mut args = vec![simplify(&x)];
        if j > 1 {
            args.push(Expr::int(j as i128));
        }
        crate::special::apply("harmonic", args)
    };
    let mut out = vec![];
    // top ends harmonic(b - r, j), merged when their arguments are a whole number apart
    let mut tops: Vec<(Expr, u32, Expr)> = vec![];
    for p in &pieces {
        if p.factor.len() != 2 {
            return None;
        }
        for (c, j, r) in principal_parts(&p.num, &p.factor, p.power)? {
            exact_rat(&r)?;
            out.push(neg(mul2(
                c.clone(),
                h(sub(Expr::int(a0 - 1), r.clone()), j),
            )));
            let x = simplify(&sub(b.clone(), r));
            if let Some(t) = tops.iter_mut().find(|t| {
                t.1 == j
                    && exact_rat(&simplify(&sub(x.clone(), t.2.clone())))
                        .is_some_and(|d| d.is_integer())
            }) {
                // harmonic(y + d) = harmonic(y) + sum_(i=1)^d 1/(y + i)^j
                let d = exact_rat(&simplify(&sub(x.clone(), t.2.clone())))
                    .unwrap()
                    .as_int()?;
                if d.abs() > 50 {
                    return None;
                }
                let jj = Expr::int(j as i128);
                for i in 1..=d.abs() {
                    let term = if d > 0 {
                        pow(add2(t.2.clone(), Expr::int(i)), neg(jj.clone()))
                    } else {
                        neg(pow(add2(t.2.clone(), Expr::int(1 - i)), neg(jj.clone())))
                    };
                    out.push(mul2(c.clone(), term));
                }
                t.0 = simplify(&add2(t.0.clone(), c));
            } else {
                tops.push((c, j, x));
            }
        }
    }
    for (c, j, x) in tops {
        if !cas::is_zero(&c) {
            out.push(mul2(c, h(x, j)));
        }
    }
    let res = simplify(&add(out));
    let alt = calc::expand(&res);
    let res = if crate::print::show(&alt).len() < crate::print::show(&res).len() {
        alt
    } else {
        res
    };
    // check at a few whole b against the direct sum
    let bs = b.symbols();
    if bs.len() != 1 {
        return None;
    }
    for m in [a0 + 3, a0 + 7] {
        // the top end b at this value of its letter (b may be n - 1)
        let top = numeric::value(&subst(b, &bs[0], &Expr::int(m)));
        if !top.is_finite() || top.fract() != 0.0 {
            return None;
        }
        let direct: f64 = (a0..=top as i128)
            .map(|j| numeric::value(&simplify(&subst(f, k, &Expr::int(j)))))
            .sum();
        let v = numeric::value(&subst(&res, &bs[0], &Expr::int(m)));
        if !v.is_finite() || (v - direct).abs() > 1e-9 * (1.0 + direct.abs()) {
            return None;
        }
    }
    Some(res)
}

/// Euler's sums: harmonic(k)/k^q from k = 1 to inf for whole q >= 2,
/// (1 + q/2) zeta(q + 1) - 1/2 sum_(j=1)^(q-2) zeta(j + 1) zeta(q - j)
pub fn euler_sum(f: &Expr, k: &str, a0: i128) -> Option<Expr> {
    if a0 != 1 {
        return None;
    }
    let h = crate::special::apply("harmonic", vec![Expr::sym(k)]);
    let rest = simplify(&div(f.clone(), h));
    if crate::print::show(&rest).contains("harmonic(") {
        return None;
    }
    let c = cas::poly_coeffs(&simplify(&div(Expr::one(), rest)), k)?;
    let q = c.len() as i128 - 1;
    if q < 2 || q > 40 || c[..c.len() - 1].iter().any(|x| !cas::is_zero(x)) {
        return None;
    }
    let lead = c[c.len() - 1].clone();
    let z = |s: i128| crate::special::apply("zeta", vec![Expr::int(s)]);
    let mut t = vec![mul2(rat(q + 2, 2), z(q + 1))];
    for j in 1..=q - 2 {
        t.push(mul(vec![rat(-1, 2), z(j + 1), z(q - j)]));
    }
    Some(simplify(&div(add(t), lead)))
}
