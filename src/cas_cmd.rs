//! Commands for the symbolic tools in [`crate::cas`], integer functions,
//! more matrix functions, and plot labels.

use crate::build::*;
use crate::calc::{self, simplify};
use crate::cas::{self, Point, Side};
use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::linalg;
use crate::num::Number;
use crate::numeric;
use crate::parser::{Node, Op};
use crate::print::show;
use num_bigint::BigInt;
use num_traits::{Signed, Zero};
use std::rc::Rc;

fn name(n: &Node, what: &str) -> R<String> {
    match n {
        Node::Ident(s) => Ok(s.clone()),
        _ => Err(format!("{} must be a variable name", what)),
    }
}

fn names(n: &Node, what: &str) -> R<Vec<String>> {
    match n {
        Node::Matrix(rows) => rows.iter().flatten().map(|x| name(x, what)).collect(),
        Node::Ident(s) => Ok(vec![s.clone()]),
        _ => Err(format!("{} must be a list of names such as [x y]", what)),
    }
}

fn row(v: Vec<Expr>) -> Expr {
    if v.len() == 1 {
        v.into_iter().next().unwrap()
    } else {
        Expr::Matrix(vec![v])
    }
}

/// sum (or product) of exact fractions as one unreduced fraction per subtree,
/// reduced at the end
fn tree_sum(q: &[num_rational::BigRational], product: bool) -> Option<num_rational::BigRational> {
    use num_bigint::BigInt;
    fn go(q: &[num_rational::BigRational], product: bool) -> (BigInt, BigInt) {
        if q.len() == 1 {
            return (q[0].numer().clone(), q[0].denom().clone());
        }
        let (l, r) = q.split_at(q.len() / 2);
        let ((a, b), (c, d)) = (go(l, product), go(r, product));
        if product {
            (a * c, b * d)
        } else if b == d {
            (a + c, b)
        } else if b.bits() < 100_000 && d.bits() < 100_000 {
            // over the least common denominator while the gcd is cheap
            use num_integer::Integer;
            let g = b.gcd(&d);
            let (b1, d1) = (&b / &g, &d / &g);
            (a * &d1 + c * &b1, b1 * d)
        } else {
            (a * &d + c * &b, b * d)
        }
    }
    let (n, d) = go(q, product);
    // reducing a fraction of a million bits takes seconds, and grows as the square
    if n.bits() + d.bits() > 2_000_000 {
        return None;
    }
    Some(num_rational::BigRational::new(n, d))
}

/// most terms a numeric sum adds one by one in many digits
const MAX_DIGIT_TERMS: i128 = 5_000_000;

pub(crate) fn is_inf(e: &Expr) -> i32 {
    match e {
        Expr::Sym(s) if s == "inf" || s == "Inf" => 1,
        Expr::Mul(f)
            if f.len() == 2
                && f[0].num().is_some_and(|n| n.is_minus_one())
                && is_inf(&f[1]) == 1 =>
        {
            -1
        }
        Expr::Num(n) if !n.is_exact() && n.to_f64().is_infinite() => {
            if n.to_f64() > 0.0 {
                1
            } else {
                -1
            }
        }
        _ => 0,
    }
}

pub(crate) fn point_at(e: &Expr, side: Side) -> Point {
    point(e, side)
}

fn point(e: &Expr, side: Side) -> Point {
    match is_inf(e) {
        1 => Point::PosInf,
        -1 => Point::NegInf,
        _ => Point::At(e.clone(), side),
    }
}

fn integer(e: &Expr, f: &str) -> R<i128> {
    if let Some(n) = exact_int(e) {
        return Ok(n);
    }
    let orig = e;
    let e = calc::evalf(e);
    let v = e
        .num()
        .map(|n| n.to_f64())
        .ok_or_else(|| crate::extra_cmd::not_whole(orig, f))?;
    if v.fract() != 0.0 || v.abs() > 1e30 {
        return Err(crate::extra_cmd::not_whole(orig, f));
    }
    Ok(v as i128)
}

fn big_integer(e: &Expr, f: &str) -> R<BigInt> {
    match exact_big(e) {
        Some(n) => Ok(n),
        None => integer(e, f).map(BigInt::from),
    }
}

fn modulo(va: &Expr, vb: &Expr) -> R<Expr> {
    if let (Some(x), Some(y)) = (exact_int(va), exact_int(vb)) {
        if y == 0 {
            return Err("mod: division by zero".into());
        }
        return Ok(Expr::int(x.rem_euclid(y)));
    }
    if let (Some(x), Some(y)) = (exact_big(va), exact_big(vb)) {
        if y.is_zero() {
            return Err("mod: division by zero".into());
        }
        let r = x % &y;
        let r = if r.is_negative() { r + y.abs() } else { r };
        return Ok(crate::extra_cmd::bnum(r));
    }
    for v in [va, vb] {
        if crate::extra_cmd::is_huge(v) {
            return Err(crate::extra_cmd::not_whole(v, "mod"));
        }
    }
    let (x, y) = (real(va, "mod")?, real(vb, "mod")?);
    Ok(Expr::float(x - y * (x / y).floor()))
}

/// c/(a + b*sqrt(k)) -> c*(a - b*sqrt(k))/(a^2 - b^2*k), when that is simpler
pub(crate) fn rationalize_root(e: &Expr) -> Expr {
    let (n, d) = calc::num_den(e);
    let Expr::Add(terms) = &d else {
        return e.clone();
    };
    let is_root = |t: &Expr| format!("{:?}", t).contains("Pow") && show(t).contains("sqrt");
    if terms.len() != 2 || terms.iter().filter(|t| is_root(t)).count() != 1 {
        return e.clone();
    }
    let conj = add(terms
        .iter()
        .map(|t| {
            if is_root(t) {
                neg(t.clone())
            } else {
                t.clone()
            }
        })
        .collect());
    let top = calc::expand(&mul2(n, conj.clone()));
    let bottom = simplify(&calc::expand(&mul2(d.clone(), conj)));
    if bottom.num().is_none() {
        return e.clone();
    }
    let r = simplify(&calc::expand(&div(top, bottom)));
    if r.size() <= e.size() + 2 {
        r
    } else {
        e.clone()
    }
}

/// A real symmetric matrix of numbers that is better diagonalized numerically:
/// it has a decimal entry, or is too large for exact roots (5 or more rows).
/// Returns the eigenvalues in increasing order and unit eigenvectors as columns.
pub(crate) fn numeric_symmetric_eig(m: &linalg::Mat) -> Option<(Vec<f64>, Vec<Vec<f64>>)> {
    let n = m.len();
    if n == 0 || m.iter().any(|r| r.len() != n) {
        return None;
    }
    let nums: Vec<Number> = m.iter().flatten().map(|e| e.num()).collect::<Option<_>>()?;
    if !(n >= 5 || nums.iter().any(|x| !x.is_exact())) {
        return None;
    }
    let a: Vec<Vec<f64>> = m
        .iter()
        .map(|r| r.iter().map(numeric::value).collect())
        .collect();
    if a.iter().flatten().any(|x| !x.is_finite()) {
        return None;
    }
    let scale = a
        .iter()
        .flatten()
        .fold(0.0f64, |s, x| s.max(x.abs()))
        .max(1e-300);
    for i in 0..n {
        for j in 0..i {
            if (a[i][j] - a[j][i]).abs() > 1e-12 * scale {
                return None;
            }
        }
    }
    let (vals, vecs) = jacobi(a);
    let mut order: Vec<usize> = (0..n).collect();
    order.sort_by(|&i, &j| vals[i].total_cmp(&vals[j]));
    // 12 significant digits, and rounding noise below 1e-12 of the largest entry set to 0
    let round = |x: f64| format!("{:.11e}", x).parse().unwrap_or(x);
    let tidy = |x: f64| {
        if x.abs() < 1e-12 * scale {
            0.0
        } else {
            round(x)
        }
    };
    let values = order.iter().map(|&k| tidy(vals[k])).collect();
    // columns, each with its first clearly nonzero entry positive
    let mut cols: Vec<Vec<f64>> = order
        .iter()
        .map(|&k| (0..n).map(|i| vecs[i][k]).collect())
        .collect();
    for c in &mut cols {
        if let Some(f) = c.iter().find(|x| x.abs() > 1e-9) {
            if *f < 0.0 {
                c.iter_mut().for_each(|x| *x = -*x);
            }
        }
        c.iter_mut()
            .for_each(|x| *x = if x.abs() < 1e-12 { 0.0 } else { round(*x) });
    }
    let rows = (0..n)
        .map(|i| cols.iter().map(|c| c[i]).collect())
        .collect();
    Some((values, rows))
}

/// A matrix of exact numbers with 5 or more rows: its eigenvalues are found numerically
/// (exact roots of a degree-5 characteristic polynomial rarely exist)
fn large_number_matrix(m: &linalg::Mat) -> Option<Vec<Vec<f64>>> {
    let n = m.len();
    if n < 5 || m.iter().any(|r| r.len() != n) {
        return None;
    }
    let a: Vec<Vec<f64>> = m
        .iter()
        .map(|r| {
            r.iter()
                .map(|e| e.num().map(|x| x.to_f64()))
                .collect::<Option<_>>()
        })
        .collect::<Option<_>>()?;
    a.iter().flatten().all(|x| x.is_finite()).then_some(a)
}

/// 12 significant digits (as numeric eig shows them)
fn round12(x: f64) -> f64 {
    let r: f64 = format!("{:.11e}", x).parse().unwrap_or(x);
    r + 0.0
}

/// The generalized symmetric problem K v = λ M v with M positive definite, numerically:
/// M = L Lᵀ, C = L⁻¹ K L⁻ᵀ is symmetric with the same eigenvalues; v = L⁻ᵀ w.
/// Eigenvalues increasing; eigenvectors as columns, scaled so vᵀ M v = 1.
fn generalized_symmetric(k: &[Vec<f64>], m: &[Vec<f64>]) -> Option<(Vec<f64>, Vec<Vec<f64>>)> {
    let n = k.len();
    let scale = k
        .iter()
        .chain(m)
        .flatten()
        .fold(0.0f64, |s, x| s.max(x.abs()))
        .max(1e-300);
    for a in [k, m] {
        for i in 0..n {
            for j in 0..i {
                if (a[i][j] - a[j][i]).abs() > 1e-12 * scale {
                    return None;
                }
            }
        }
    }
    // Cholesky M = L Lᵀ
    let mut l = vec![vec![0.0; n]; n];
    for i in 0..n {
        for j in 0..=i {
            let s: f64 = m[i][j] - (0..j).map(|p| l[i][p] * l[j][p]).sum::<f64>();
            if i == j {
                if s <= 0.0 {
                    return None;
                }
                l[i][i] = s.sqrt();
            } else {
                l[i][j] = s / l[j][j];
            }
        }
    }
    // Linv by forward substitution
    let mut li = vec![vec![0.0; n]; n];
    for c in 0..n {
        for i in 0..n {
            let rhs = if i == c { 1.0 } else { 0.0 };
            let s: f64 = rhs - (0..i).map(|p| l[i][p] * li[p][c]).sum::<f64>();
            li[i][c] = s / l[i][i];
        }
    }
    let mul = |a: &Vec<Vec<f64>>, b: &Vec<Vec<f64>>| -> Vec<Vec<f64>> {
        (0..n)
            .map(|i| {
                (0..n)
                    .map(|j| (0..n).map(|p| a[i][p] * b[p][j]).sum())
                    .collect()
            })
            .collect()
    };
    let lit: Vec<Vec<f64>> = (0..n).map(|i| (0..n).map(|j| li[j][i]).collect()).collect();
    let mut c = mul(&mul(&li, &k.to_vec()), &lit);
    for i in 0..n {
        for j in 0..i {
            let a = (c[i][j] + c[j][i]) / 2.0;
            c[i][j] = a;
            c[j][i] = a;
        }
    }
    let (vals, w) = jacobi(c);
    let v = mul(&lit, &w);
    let mut order: Vec<usize> = (0..n).collect();
    order.sort_by(|&i, &j| vals[i].total_cmp(&vals[j]));
    let vscale = vals.iter().fold(0.0f64, |s, x| s.max(x.abs())).max(1e-300);
    let values = order
        .iter()
        .map(|&p| {
            if vals[p].abs() < 1e-12 * vscale {
                0.0
            } else {
                round12(vals[p])
            }
        })
        .collect();
    let mut cols: Vec<Vec<f64>> = order
        .iter()
        .map(|&p| (0..n).map(|i| v[i][p]).collect())
        .collect();
    for col in &mut cols {
        let big = col.iter().fold(0.0f64, |s, x| s.max(x.abs()));
        if let Some(f) = col.iter().find(|x| x.abs() > 1e-9 * big) {
            if *f < 0.0 {
                col.iter_mut().for_each(|x| *x = -*x);
            }
        }
        col.iter_mut().for_each(|x| {
            *x = if x.abs() < 1e-12 * big {
                0.0
            } else {
                round12(*x)
            }
        });
    }
    Some((
        values,
        (0..n)
            .map(|i| cols.iter().map(|c| c[i]).collect())
            .collect(),
    ))
}

/// Cyclic Jacobi rotations: eigenvalues and eigenvectors (columns) of a symmetric matrix
fn jacobi(mut a: Vec<Vec<f64>>) -> (Vec<f64>, Vec<Vec<f64>>) {
    let n = a.len();
    let mut v: Vec<Vec<f64>> = (0..n)
        .map(|i| (0..n).map(|j| if i == j { 1.0 } else { 0.0 }).collect())
        .collect();
    for _sweep in 0..100 {
        let off: f64 = (0..n)
            .flat_map(|i| (0..n).filter(move |&j| j != i).map(move |j| (i, j)))
            .map(|(i, j)| a[i][j] * a[i][j])
            .sum();
        let diag: f64 = (0..n).map(|i| a[i][i] * a[i][i]).sum();
        if off <= 1e-30 * diag.max(1e-300) {
            break;
        }
        for p in 0..n {
            for q in p + 1..n {
                if a[p][q] == 0.0 {
                    continue;
                }
                let theta = (a[q][q] - a[p][p]) / (2.0 * a[p][q]);
                let t = theta.signum() / (theta.abs() + (theta * theta + 1.0).sqrt());
                let t = if theta == 0.0 { 1.0 } else { t };
                let c = 1.0 / (t * t + 1.0).sqrt();
                let s = t * c;
                for k in 0..n {
                    let (akp, akq) = (a[k][p], a[k][q]);
                    a[k][p] = c * akp - s * akq;
                    a[k][q] = s * akp + c * akq;
                }
                for k in 0..n {
                    let (apk, aqk) = (a[p][k], a[q][k]);
                    a[p][k] = c * apk - s * aqk;
                    a[q][k] = s * apk + c * aqk;
                }
                for k in 0..n {
                    let (vkp, vkq) = (v[k][p], v[k][q]);
                    v[k][p] = c * vkp - s * vkq;
                    v[k][q] = s * vkp + c * vkq;
                }
            }
        }
    }
    ((0..n).map(|i| a[i][i]).collect(), v)
}

/// Eigenvectors (columns) and the matching eigenvalues, from the null space
/// of A - λI for each distinct exact eigenvalue.
pub(crate) fn eigvec(m: &linalg::Mat) -> R<(linalg::Mat, Vec<Expr>)> {
    let (r, c) = linalg::dims(m);
    if r != c {
        return Err("eigvec needs a square matrix".into());
    }
    if let Some((vals, vecs)) = numeric_symmetric_eig(m) {
        let cols = vecs
            .iter()
            .map(|r| r.iter().map(|&x| Expr::float(x)).collect())
            .collect();
        return Ok((cols, vals.into_iter().map(Expr::float).collect()));
    }
    let p = charpoly(m, "λ")?;
    let co = cas::poly_coeffs(&p, "λ").ok_or("eigvec: no characteristic polynomial")?;
    let Expr::Matrix(roots) = cas::poly_roots(&co).map(|v| Expr::Matrix(vec![v]))? else {
        unreachable!()
    };
    let mut distinct: Vec<Expr> = vec![];
    for l in roots.into_iter().flatten() {
        if !distinct
            .iter()
            .any(|d| simplify(&sub(d.clone(), l.clone())).is_zero())
        {
            distinct.push(l);
        }
    }
    let mut cols: Vec<Vec<Expr>> = vec![];
    let mut vals = vec![];
    for l in distinct {
        if !l.num().map_or(true, |n| n.is_exact()) {
            return Err("eigvec: the eigenvalues are only known numerically".into());
        }
        let shifted: linalg::Mat = (0..r)
            .map(|i| {
                (0..r)
                    .map(|j| {
                        if i == j {
                            simplify(&sub(m[i][j].clone(), l.clone()))
                        } else {
                            m[i][j].clone()
                        }
                    })
                    .collect()
            })
            .collect();
        let n = linalg::nullspace(&shifted);
        for k in 0..linalg::dims(&n).1 {
            // scale so the entries are as simple as possible: last nonzero entry 1
            cols.push((0..r).map(|i| rationalize_root(&n[i][k])).collect());
            vals.push(l.clone());
        }
    }
    if cols.is_empty() {
        return Err("eigvec: no exact eigenvectors found".into());
    }
    Ok((linalg::transpose(&cols), vals))
}

fn exact_int(e: &Expr) -> Option<i128> {
    e.num().filter(|n| n.is_exact()).and_then(|n| n.as_int())
}

fn exact_big(e: &Expr) -> Option<BigInt> {
    e.num().and_then(|n| n.as_bigint())
}

/// floor, ceil or round, exact for exact numbers of any size
fn round_exact(v: &Expr, f: &str) -> Option<R<Expr>> {
    match v {
        Expr::Matrix(m) => {
            let mut out = vec![];
            for r in m {
                let mut o = vec![];
                for e in r {
                    o.push(round_exact(e, f)?);
                }
                out.push(o.into_iter().collect::<R<Vec<_>>>());
            }
            Some(out.into_iter().collect::<R<Vec<_>>>().map(Expr::Matrix))
        }
        // many-digit decimals too: floor(eval(pi, 300)*10^20) keeps every digit,
        // which it would lose through a 64-bit float
        Expr::Num(n) if n.is_exact() || n.digits().is_some() => {
            let r = n.rational()?;
            let r = match f {
                "floor" => r.floor(),
                "ceil" => r.ceil(),
                _ => r.round(),
            };
            Some(Ok(Expr::Num(Number::from_big(r))))
        }
        _ => None,
    }
}

fn real(e: &Expr, f: &str) -> R<f64> {
    if is_inf(e) != 0 {
        return Ok(is_inf(e) as f64 * f64::INFINITY);
    }
    let v = numeric::value(e);
    if v.is_finite() {
        Ok(v)
    } else {
        Err(format!("{} needs a number, got {}", f, show(e)))
    }
}

fn label_text(n: &Node, s: &mut Session) -> R<String> {
    match n {
        Node::Str(t) => Ok(t.clone()),
        Node::Ident(t) => Ok(t.clone()),
        other => Ok(show(&s.eval(other)?)),
    }
}

impl Session {
    /// Some(result) if f is one of the commands here
    pub(crate) fn cas_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        let r = match f {
            "integrate" | "int" => self.integrate(args),
            "nintegrate" => self.nintegrate(args),
            "limit" => self.limit(args),
            "taylor" | "series" => self.taylor(args),
            "rewrite" => self.rewrite(args),
            "rule" => self.rule(args),
            "solve" => self.solve(args),
            "fsolve" => self.fsolve(args),
            "sum" | "prod" | "product" => self.sum(f != "sum", args),
            "eig" | "eigvec" if args.len() == 2 => self.geneig(f == "eigvec", args),
            "factorial" | "floor" | "ceil" | "round" | "numer" | "denom" | "trace" | "size"
            | "eig" | "rref" | "rank" | "null" | "eigvec" => self.unary(f, args),
            "binomial" | "mod" | "gcd" | "lcm" | "dot" | "cross" | "charpoly" | "degree" => {
                self.binary(f, args)
            }
            "coeff" => self.coeff(args),
            "polarplot" => self.polarplot(args),
            "title" | "xlabel" | "ylabel" | "zlabel" | "labels" | "legend" => self.labels(f, args),
            "window" => self.window(args),
            "sketch" => self.sketch(args),
            _ => return None,
        };
        Some(r)
    }

    fn integrate(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: integrate(f, x) or integrate(f, x, a, b)";
        if args.len() != 2 && args.len() != 4 {
            return Err(usage.into());
        }
        let x = name(&args[1], "integrate(f, x): x")?;
        // integrals over a box of a function of differences x - u: the corner formula
        if args.len() == 4
            && matches!(&args[0], Node::Call(n, a) if (n == "integrate" || n == "int") && a.len() == 4)
        {
            if let Some(Ok(r)) = self.integrate_pairs(args) {
                return Ok(r);
            }
        }
        // over a real interval x is real, and positive or negative when the interval is:
        // an inner integral, integrate(integrate(f, y, 0, b), x, 0, a), knows it
        let saved = crate::assume::facts(&x);
        if args.len() == 4 {
            if let (Ok(a), Ok(b)) = (self.eval(&args[2]), self.eval(&args[3])) {
                let real_end = |e: &Expr| is_inf(e) != 0 || crate::assume::is_real(e);
                if real_end(&a) && real_end(&b) {
                    let side = |e: &Expr| {
                        if is_inf(e) != 0 {
                            Some(is_inf(e))
                        } else {
                            crate::assume::sign(e)
                        }
                    };
                    let (sa, sb) = (side(&a), side(&b));
                    let both_zero = sa == Some(0) && sb == Some(0);
                    crate::assume::set_real(&x);
                    if saved.sign.is_none() && !both_zero {
                        if sa.is_some_and(|s| s >= 0) && sb.is_some_and(|s| s >= 0) {
                            crate::assume::set_sign(&x, 1);
                        } else if sa.is_some_and(|s| s <= 0) && sb.is_some_and(|s| s <= 0) {
                            crate::assume::set_sign(&x, -1);
                        }
                    }
                }
            }
        }
        let r = self.integrate_scoped(args, &x);
        crate::assume::restore(&x, saved);
        // nested integrals with number limits and no closed form: their value
        if r.is_err()
            && args.len() == 4
            && matches!(&args[0], Node::Call(n, a) if (n == "integrate" || n == "int") && a.len() == 4)
        {
            let nn = self.integrate_numeric_nest(args);
            if let Some(Ok(v)) = nn {
                return Ok(v);
            }
        }
        r
    }

    fn integrate_scoped(&mut self, args: &[Node], x: &String) -> R<Expr> {
        let x = x.clone();
        let fx = self.eval_hidden(&args[0], std::slice::from_ref(&x))?;
        if let Expr::Matrix(m) = &fx {
            // element by element
            let mut out = vec![];
            for r in m {
                let mut o = vec![];
                for e in r {
                    o.push(self.integrate_one(e, &x, args)?);
                }
                out.push(o);
            }
            return Ok(Expr::Matrix(out));
        }
        self.integrate_one(&fx, &x, args)
    }

    fn integrate_one(&mut self, fx: &Expr, x: &str, args: &[Node]) -> R<Expr> {
        if args.len() == 2 {
            let r = match cas::antiderivative(fx, x) {
                Some(r) => r,
                None if crate::risch::proved_nonelementary(fx, x) => {
                    return Err(format!(
                        "integrate: {} has no elementary antiderivative (the Risch algorithm proves it) and none in the special functions Galileo knows; for a number use integrate(f, {}, a, b)",
                        show(fx),
                        x
                    ));
                }
                None => {
                    return Err(format!(
                        "integrate: can't find an antiderivative of {}; for a number use integrate(f, {}, a, b)",
                        show(fx),
                        x
                    ));
                }
            };
            let proved = crate::risch::proved_nonelementary(fx, x);
            if proved {
                self.note(format!(
                    "No elementary antiderivative exists: the Risch algorithm proves it (for exp, log and trigonometric towers it either finds an elementary antiderivative or shows none can exist). So the answer is written with a special function, {}. It differentiates back to the integrand.",
                    special_names(&r)
                ));
            }
            if self.teaching() {
                let md = crate::calculus::integrate_teach(fx, x, &r, None);
                self.note2(crate::teach::plain(&md), md);
            } else if proved {
            } else if let Some(phi) = elliptic2(&r) {
                self.note(format!(
                    "No elementary antiderivative exists, so the answer is an elliptic integral: E(phi | m) = ∫₀^phi sqrt(1 - m sin(t)^2) dt (F the same with 1/sqrt). With m = 2, 1 - 2 sin(t)^2 = cos(2t), so d/dphi E(phi | 2) = sqrt(cos(2 phi)); here phi = {}, which turns cos(2 phi) into the integrand's sin or cos. The result differentiates back to the integrand, and eval gives its value once {x} is a number.",
                    show(&phi), x = x
                ));
            } else if let Some(Expr::Apply(_, a)) = crate::calculus::find_rootsum(&r) {
                self.note(format!(
                    "The roots of {} have no formula in radicals, so the partial fractions are written as a sum over them: rootsum(p, {v}, f) adds f over the roots {v} of p. Each root {v} contributes its residue times log({x} - {v}). The result differentiates back to the integrand, and eval gives its value once {x} is a number.",
                    show(&a[0]), v = show(&a[1]), x = x
                ));
            }
            return Ok(r);
        }
        let a = self.eval(&args[2])?;
        let b = self.eval(&args[3])?;
        let r = definite(fx, x, &a, &b, 0);
        if let Ok(v) = &r {
            if self.teaching() && is_inf(&a) == 0 && is_inf(&b) == 0 {
                if let Some(big) = cas::antiderivative(fx, x) {
                    let md = crate::calculus::integrate_teach(fx, x, &big, Some((&a, &b, v)));
                    self.note2(crate::teach::plain(&md), md);
                }
            }
        }
        // a complex integrand over a real interval: integrate the real and imaginary parts
        if r.is_err()
            && crate::extra_cmd::has_i(fx)
            && !crate::extra_cmd::has_i(&a)
            && !crate::extra_cmd::has_i(&b)
        {
            if let Ok((re, im)) = crate::extra_cmd::parts(fx) {
                if !crate::extra_cmd::has_i(&re) && !crate::extra_cmd::has_i(&im) {
                    let (p, q) = (definite(&re, x, &a, &b, 0), definite(&im, x, &a, &b, 0));
                    if let (Ok(p), Ok(q)) = (p, q) {
                        return Ok(calc::simplify(&add2(
                            p,
                            mul2(q, Expr::Const(crate::expr::Const::I)),
                        )));
                    }
                }
            }
        }
        r
    }

    fn nintegrate(&mut self, args: &[Node]) -> R<Expr> {
        let [f, x, a, b] = args else {
            return Err("usage: nintegrate(f, x, a, b)".into());
        };
        // nintegrate(nintegrate(f, y, c, d), x, a, b): nested quadrature, no closed form tried
        if matches!(f, Node::Call(n, a) if n == "nintegrate" && a.len() == 4) {
            fn as_integrate(n: &Node) -> Node {
                match n {
                    Node::Call(c, a) if c == "nintegrate" && a.len() == 4 => {
                        let mut a = a.clone();
                        a[0] = as_integrate(&a[0]);
                        Node::Call("integrate".into(), a)
                    }
                    other => other.clone(),
                }
            }
            let mut nest = args.to_vec();
            nest[0] = as_integrate(f);
            if let Some(r) = self.integrate_numeric_nest(&nest) {
                return r.map_err(|e| e.replacen("integrate:", "nintegrate:", 1));
            }
        }
        let x = name(x, "nintegrate: x")?;
        let fx = self.eval_hidden(f, std::slice::from_ref(&x))?;
        let free = numeric::free(&fx, &[x.as_str()]);
        if !free.is_empty() {
            return Err(format!(
                "nintegrate: give values to {} first",
                free.join(", ")
            ));
        }
        let (a, b) = (self.eval(a)?, self.eval(b)?);
        let (lo, hi) = (real(&a, "nintegrate")?, real(&b, "nintegrate")?);
        let v = end_singular_quad(&fx, &x, &a, &b, lo, hi)
            .unwrap_or_else(|| cas::nintegrate(&fx, &x, lo, hi))
            .map_err(|e| format!("nintegrate: {}", e))?;
        Ok(Expr::float(v))
    }

    fn limit(&mut self, args: &[Node]) -> R<Expr> {
        if args.len() != 3 && args.len() != 4 {
            return Err("usage: limit(f, x, a) or limit(f, x, a, left) / limit(f, x, a, right); a can be inf or -inf".into());
        }
        let x = name(&args[1], "limit(f, x, a): x")?;
        let fx = self.eval_hidden(&args[0], std::slice::from_ref(&x))?;
        let a = self.eval(&args[2])?;
        let side = match args.get(3) {
            None => Side::Both,
            Some(Node::Ident(s) | Node::Str(s)) if s == "left" || s == "-" => Side::Left,
            Some(Node::Ident(s) | Node::Str(s)) if s == "right" || s == "+" => Side::Right,
            Some(_) => return Err("limit: the fourth argument is left or right".into()),
        };
        let p = point(&a, side);
        let r = cas::limit(&fx, &x, &p)?;
        if self.teaching() {
            let md = crate::calculus::limit_teach(&fx, &x, &a, &p, &r);
            self.note2(crate::teach::plain(&md), md);
        }
        Ok(r)
    }

    fn taylor(&mut self, args: &[Node]) -> R<Expr> {
        let usage =
            "usage: taylor(f, x, a, n): the Taylor polynomial of f around x = a up to (x-a)^n";
        let (f, x, a, n) = match args {
            [f, x, a, n] => (f, x, Some(a), n),
            [f, x, n] => (f, x, None, n),
            _ => return Err(usage.into()),
        };
        let x = name(x, "taylor: x")?;
        let fx = self.eval_hidden(f, std::slice::from_ref(&x))?;
        let a = match a {
            Some(a) => self.eval(a)?,
            None => Expr::zero(),
        };
        let n = self.eval(n)?;
        let n = exact_int(&n)
            .filter(|k| (0..=40).contains(k))
            .ok_or("taylor: the order n must be a whole number from 0 to 40")?;
        // around infinity: the expansion in powers of 1/x
        if is_inf(&a) == 1 {
            return crate::asympt::at_inf(&fx, &x, n as usize);
        }
        let r = cas::taylor(&fx, &x, &a, n as usize)?;
        if self.teaching() {
            let md = crate::teach_algebra::taylor_note(&fx, &x, &a, n as usize, &r);
            self.note2(crate::teach::plain(&md), md);
        }
        Ok(r)
    }

    /// rewrite(expr, target): the same expression in other functions
    fn rewrite(&mut self, args: &[Node]) -> R<Expr> {
        let [e, t] = args else {
            return Err(format!(
                "usage: rewrite(expr, target), the target one of {}, as in rewrite(tan(x), [sin, cos])",
                crate::rewrite::TARGETS
            ));
        };
        // the second argument is always a list: [sin, cos], [exp], [r1, r2]
        let Node::Matrix(rows) = t else {
            return Err(format!(
                "rewrite(e, [{}]): the target goes in a list, also a single one: function names ({}) or rules made with rule(...)",
                crate::parser::source(t),
                crate::rewrite::TARGETS
            ));
        };
        // your own rules
        if let Ok(v) = self.eval(t) {
            if let Some(rules) = crate::rules::rules_of(&v) {
                let e = self.eval(e)?;
                return crate::rules::apply(&e, &rules);
            }
        }
        let names: Vec<String> = rows
            .iter()
            .flatten()
            .map(|n| name(n, "rewrite: the target"))
            .collect::<R<_>>()?;
        let t = crate::rewrite::target(&names)?;
        let e = self.eval(e)?;
        Ok(crate::rewrite::rewrite(&e, t))
    }

    /// rule(pattern, replacement, [a, b]): a rewrite rule as a value
    fn rule(&mut self, args: &[Node]) -> R<Expr> {
        let [p, r, l] = args else {
            return Err("usage: rule(pattern, replacement, [a, b]), with a, b the letters that match any expression".into());
        };
        let letters = names(l, "rule: the pattern letters")?;
        // the pattern as typed: what is assumed about a letter limits what it matches,
        // it does not change the pattern (sqrt(a^2) stays sqrt(a^2) with assume(a > 0))
        let facts: Vec<_> = letters.iter().map(|x| crate::assume::facts(x)).collect();
        letters.iter().for_each(|x| crate::assume::forget(x));
        let pattern = self.eval_hidden(p, &letters);
        let replacement = self.eval_hidden(r, &letters);
        for (x, f) in letters.iter().zip(&facts) {
            if let Some(sg) = f.sign {
                crate::assume::set_sign(x, sg);
            }
            if f.integer {
                crate::assume::set_integer(x);
            }
            if f.real {
                crate::assume::set_real(x);
            }
        }
        let (pattern, replacement) = (pattern?, replacement?);
        for x in &letters {
            if !pattern.contains_sym(x) {
                return Err(format!("rule: the letter {} is not in the pattern", x));
            }
        }
        Ok(crate::rules::value(pattern, replacement, &letters))
    }

    fn solve(&mut self, args: &[Node]) -> R<Expr> {
        if let [f, x, n] = args {
            return self.solve_mod(f, x, n);
        }
        if let [Node::Bin(op @ (Op::Lt | Op::Le | Op::Gt | Op::Ge), l, r), x] = args {
            let x = name(x, "solve(inequality, x): x")?;
            let lv = self.eval_hidden(l, std::slice::from_ref(&x))?;
            let rv = self.eval_hidden(r, std::slice::from_ref(&x))?;
            let rel = match op {
                Op::Lt => crate::calculus::Rel::Lt,
                Op::Le => crate::calculus::Rel::Le,
                Op::Gt => crate::calculus::Rel::Gt,
                _ => crate::calculus::Rel::Ge,
            };
            let typed = crate::parser::source(&args[0]);
            let (set, md) =
                crate::calculus::inequality(&sub(lv, rv), &x, rel, self.teaching(), &typed)?;
            self.note2(crate::teach::plain(&md), md);
            return Ok(set);
        }
        let [f, x] = args else {
            return Err("usage: solve(f, x) solves f = 0; solve([f1 f2], [x y]) solves a linear system; A \\ b solves A*x = b".into());
        };
        let xs = names(x, "solve: the unknowns")?;
        // a == b goes in as a - b: an equation whose two sides differ by a constant, as
        // x/(x-1) == 1/(x-1), would otherwise turn into false before solve sees it
        let f = &eq_as_difference(f);
        // divisors as typed, before evaluation cancels them: x^2/x = 0 excludes x = 0
        let excluded = self
            .eval_held(f)
            .map(|h| pole_factors(&h))
            .unwrap_or_default();
        let excluded: Vec<Expr> = excluded.iter().filter_map(|d| self.lower(d).ok()).collect();
        let fx = self.eval_hidden(f, &xs)?;
        if let Expr::Bool(_) = fx {
            return Err("solve: the equation was decided (true or false) before solving; give it as typed, such as solve(x/(x-1) == 1/(x-1), x), or as one side minus the other".into());
        }
        // quantities: solve in SI base units, give the answer in simple units
        if crate::units::has_units(&fx) {
            let base = crate::units::to_base(&fx);
            let base = match base {
                Expr::Matrix(m) => Expr::Matrix(
                    m.into_iter()
                        .map(|r| {
                            r.into_iter()
                                .map(|e| crate::eval::equation_lhs(&e))
                                .collect()
                        })
                        .collect(),
                ),
                e => crate::eval::equation_lhs(&e),
            };
            let r = self.solve_values_excl(base, &xs, &excluded)?;
            return Ok(crate::units::from_base(&r));
        }
        self.solve_values_excl(fx, &xs, &excluded)
    }

    fn solve_values_excl(&mut self, fx: Expr, xs: &[String], excluded: &[Expr]) -> R<Expr> {
        let eqs: Vec<Expr> = match fx {
            Expr::Matrix(m) => m
                .into_iter()
                .flatten()
                .map(|e| crate::eval::equation_lhs(&e))
                .collect(),
            e => vec![crate::eval::equation_lhs(&e)],
        };
        if eqs.len() == 1 && xs.len() == 1 {
            let x = &xs[0];
            // a root is barred when it makes a denominator factor vanish (x^2/x at 0)
            let allowed = |v: &Expr| {
                !excluded.iter().any(|d| {
                    d.contains_sym(x) && cas::is_zero(&simplify(&crate::calc::subst(d, x, v)))
                })
            };
            crate::radicals::begin();
            let r = cas::solve(&eqs[0], &xs[0]).map(|rs| {
                let (keep, drop): (Vec<Expr>, Vec<Expr>) = rs.into_iter().partition(|v| allowed(v));
                (keep, drop)
            });
            let traces = crate::radicals::take();
            if r.is_ok() {
                if let Some(md) = crate::radicals::notes(&traces, &xs[0], self.teaching()) {
                    self.note2(crate::teach::plain(&md), md);
                }
            }
            if r.is_err() {
                // sin(x) = 1/2 and friends: the solutions in [0, 2 pi)
                if let Some(t) = crate::extra_cmd::solve_trig(&eqs[0], &xs[0]) {
                    return t.map(row);
                }
                if let Some(t) = crate::extra_cmd::solve_inverse(&eqs[0], &xs[0]) {
                    return t.map(row);
                }
            }
            return match r {
                Ok((keep, _)) if !keep.is_empty() => Ok(row(keep)),
                Ok((_, drop)) if !drop.is_empty() => Err(format!(
                    "no solution: {} would make a denominator zero, so {} not allowed",
                    drop.iter()
                        .map(crate::print::show)
                        .collect::<Vec<_>>()
                        .join(", "),
                    if drop.len() == 1 { "it is" } else { "they are" }
                )),
                Ok(_) => Err("no solution".into()),
                Err(e) => Err(e),
            };
        }
        // a system is solved with denominators cleared, so a point where an equation is
        // undefined (r = 0 in 1/r^3) can come back; bar it as solve(f, x) does
        let mut poles: Vec<Expr> = excluded.to_vec();
        for e in &eqs {
            poles.extend(pole_factors(e));
        }
        poles.retain(|d| xs.iter().any(|x| d.contains_sym(x)));
        let barred = |s: &[Expr]| {
            poles.iter().any(|d| {
                let mut v = d.clone();
                for (x, sv) in xs.iter().zip(s) {
                    v = crate::calc::subst(&v, x, sv);
                }
                cas::is_zero(&simplify(&v))
            })
        };
        match cas::solve_linear(&eqs, &xs) {
            Ok(v) if barred(&v) => {
                Err("solve: no solution; the only solution makes a denominator zero".into())
            }
            Ok(v) => {
                let free: Vec<&String> = xs
                    .iter()
                    .zip(&v)
                    .filter(|(x, e)| **e == Expr::sym(x))
                    .map(|p| p.0)
                    .collect();
                if !free.is_empty() {
                    let names: Vec<&str> = free.iter().map(|s| s.as_str()).collect();
                    self.note(format!(
                        "Infinitely many solutions: {} {} free (any value works) and the other unknowns are given in terms of {}. Elimination left {} independent equation(s) for {} unknowns.",
                        names.join(", "),
                        if names.len() == 1 { "is" } else { "are" },
                        if names.len() == 1 { "it" } else { "them" },
                        xs.len() - names.len(),
                        xs.len()
                    ));
                }
                Ok(row(v))
            }
            Err(e) if e.contains("linear") => {
                // polynomial systems: complex solutions unless every unknown is assumed real
                let real = xs.iter().all(|x| crate::assume::is_real(&Expr::sym(x)));
                let (mut sols, count) = match crate::vcalc::solve_system_ext(&eqs, &xs, !real) {
                    None => return Err("solve: can't solve this system exactly (the elimination grows too large or the equations are not polynomial); solve it numerically from a guess with fsolve([f1 f2], [x y], [x0 y0])".to_string()),
                    Some(crate::vcalc::Sys::NoSolution) => return Err("solve: no solution: the equations contradict each other (their Gröbner basis is [1]), so they have no common solution, real or complex".to_string()),
                    Some(crate::vcalc::Sys::Points(s, c)) => (s, c),
                };
                let total = sols.len();
                sols.retain(|s| !barred(s));
                let kind = if real { "real solution" } else { "solution" };
                if sols.is_empty() {
                    return Err(if total > 0 {
                        "solve: no solution; every solution of the cleared system makes a denominator zero".into()
                    } else if real && count.is_some() {
                        format!(
                            "solve: no real solution (the system has {} complex solution{}; without assume(..., real) solve lists them)",
                            count.unwrap(),
                            if count == Some(1) { "" } else { "s" }
                        )
                    } else {
                        format!("solve: no {}", kind)
                    });
                }
                let how = match count {
                    Some(c) => {
                        let n = sols.len();
                        let s = |k: usize| if k == 1 { "" } else { "s" };
                        let mut t =
                            format!("{} {}{}, one per row ({}). ", n, kind, s(n), xs.join(", "));
                        if real {
                            t.push_str(&format!(
                                "A Gröbner basis of the equations shows the system has {} solution{} in all, counting complex ones and multiplicity, so no real one is missing.",
                                c,
                                s(c)
                            ));
                        } else if c == n {
                            t.push_str(&format!(
                                "A Gröbner basis of the equations shows the system has exactly {}, so the list is complete.",
                                c
                            ));
                        } else {
                            t.push_str(&format!(
                                "A Gröbner basis of the equations shows the system has {} counted with multiplicity, so the list is complete and some solutions repeat.",
                                c
                            ));
                        }
                        if sols.iter().flatten().any(crate::vcalc::has_float) {
                            t.push_str(" Decimals stand for roots whose exact form is too long to show or has none; they are refined by Newton's method on the equations.");
                        }
                        t
                    }
                    None => format!(
                        "{}s of the system, one per row ({}). Found by eliminating unknowns one at a time (substitution, factoring and resultants); every candidate is checked in the original equations.{}",
                        if real { "Real solution" } else { "Solution" },
                        xs.join(", "),
                        crate::vcalc::family_note(&sols, &xs)
                    ),
                };
                self.note(how);
                if sols.len() == 1 {
                    return Ok(row(sols.into_iter().next().unwrap()));
                }
                Ok(Expr::Matrix(sols))
            }
            Err(e) => Err(e),
        }
    }

    /// solve(f, x, N): the roots of a polynomial in Z/N
    fn ff_eigvec(&mut self, m: &linalg::Mat, r: &std::rc::Rc<crate::ffield::Ring>) -> R<Expr> {
        let a = crate::fmat::lift(m, r)?;
        let c = crate::fmat::charpoly(&a, r)?;
        let n = a.len();
        let mut cols: Vec<Vec<Expr>> = vec![vec![]; n];
        let mut vals = vec![];
        for l in crate::fmat::roots(&c, r)? {
            let shifted: crate::fmat::FM = (0..n)
                .map(|i| {
                    (0..n)
                        .map(|j| {
                            if i == j {
                                a[i][j].add(&l.neg())
                            } else {
                                a[i][j].clone()
                            }
                        })
                        .collect()
                })
                .collect();
            let ns = crate::fmat::nullspace(&shifted, r)?;
            for k in 0..ns.first().map_or(0, |row| row.len()) {
                for i in 0..n {
                    cols[i].push(crate::ffield::value(ns[i][k].clone()));
                }
                vals.push(l.text());
            }
        }
        if vals.is_empty() {
            self.note(&format!(
                "No eigenvalues in {}, so no eigenvectors there.",
                r.name()
            ));
            return Ok(Expr::Matrix(vec![]));
        }
        self.note(&format!(
            "Eigenvectors over {}, one per column, for the eigenvalues {} (a basis of the null space of A - λI for each).",
            r.name(),
            vals.join(", ")
        ));
        Ok(Expr::Matrix(cols))
    }

    /// solve(f, x, F) and solve([f1, f2], [x, y], F) over a finite ring F
    fn solve_ring(&mut self, f: &Node, x: &Node, r: std::rc::Rc<crate::ffield::Ring>) -> R<Expr> {
        use crate::ffield as ff;
        let xs = names(x, "solve: the unknowns")?;
        let fx = self.eval_hidden(f, &xs)?;
        let eqs: Vec<Expr> = match fx {
            Expr::Matrix(m) => m
                .into_iter()
                .flatten()
                .map(|e| crate::eval::equation_lhs(&e))
                .collect(),
            Expr::Obj(o) if matches!(&*o, crate::expr::Obj::List(_)) => {
                let crate::expr::Obj::List(v) = &*o else {
                    unreachable!()
                };
                v.iter().map(crate::eval::equation_lhs).collect()
            }
            e => vec![crate::eval::equation_lhs(&e)],
        };
        let exact = |e: &Expr| -> R<ff::Elem> {
            r.from_expr(&simplify(e)).map_err(|_| {
                format!(
                    "solve over {}: the coefficients must be whole numbers or fractions, got {}",
                    r.name(),
                    show(e)
                )
            })
        };
        // linear: coefficient matrix and right-hand side
        let mut linear = true;
        let mut a = vec![];
        let mut b = vec![];
        'eq: for e in &eqs {
            let mut rowv = vec![];
            for v in &xs {
                let c = simplify(&calc::deriv(e, v));
                if xs.iter().any(|w| c.contains_sym(w)) {
                    linear = false;
                    break 'eq;
                }
                rowv.push(exact(&c)?);
            }
            let mut rest = e.clone();
            for v in &xs {
                rest = calc::subst(&rest, v, &Expr::zero());
            }
            a.push(rowv);
            b.push(exact(&rest)?.neg());
        }
        if linear && !(eqs.len() == 1 && xs.len() == 1) {
            let sol = crate::fmat::system(&a, &b, &xs, &r)?;
            let free: Vec<&String> = xs
                .iter()
                .zip(&sol)
                .filter(|(x, e)| **e == Expr::sym(x))
                .map(|p| p.0)
                .collect();
            if free.is_empty() {
                self.note(&format!(
                    "The one solution in {} ({}), by Gaussian elimination in the field.",
                    r.name(),
                    xs.join(", ")
                ));
            } else {
                let names: Vec<&str> = free.iter().map(|s| s.as_str()).collect();
                self.note(&format!(
                    "{}^{} solutions in {}: {} free (any element of {}) and the others given by representatives of their coefficients.",
                    r.size(),
                    names.len(),
                    r.name(),
                    names.join(", "),
                    r.name()
                ));
            }
            return Ok(row(sol));
        }
        // polynomial equations: one unknown by roots, several by trying every point
        let polys: Vec<Vec<(ff::Elem, Vec<u32>)>> = eqs
            .iter()
            .map(|e| poly_terms(&calc::expand(e), &xs, &r))
            .collect::<Option<_>>()
            .ok_or_else(|| {
                format!(
                    "solve over {}: the equations must be polynomials in {}",
                    r.name(),
                    xs.join(", ")
                )
            })?;
        let q = r.size();
        let nv = xs.len() as u32;
        let points = num_traits::pow(q.clone(), nv as usize);
        if xs.len() == 1 && eqs.len() == 1 {
            let deg = polys[0].iter().map(|(_, e)| e[0]).max().unwrap_or(0) as usize;
            let mut c = vec![r.int(0.into()); deg + 1];
            for (co, e) in &polys[0] {
                c[e[0] as usize] = c[e[0] as usize].add(co);
            }
            if r.is_field() {
                let roots = crate::fmat::roots(&c, &r)?;
                self.note(&format!("The roots of {} in {}.", show(&eqs[0]), r.name()));
                return Ok(if roots.is_empty() {
                    Expr::Matrix(vec![])
                } else {
                    row(roots.into_iter().map(ff::value).collect())
                });
            }
        }
        if points > num_bigint::BigInt::from(2_000_000) {
            return Err(format!(
                "solve over {}: a nonlinear system is solved by trying all {} points, which stops at two million",
                r.name(),
                points
            ));
        }
        let qn = num_traits::ToPrimitive::to_u64(&q).unwrap();
        let mut sols: Vec<Vec<Expr>> = vec![];
        let mut pt: Vec<ff::Elem> = vec![r.int(0.into()); xs.len()];
        let all: Vec<ff::Elem> = (0..qn)
            .map(|t| r.elem(crate::fmat::digits(t, &r.n, r.k)))
            .collect();
        let total = num_traits::ToPrimitive::to_u64(&points).unwrap();
        for t in 0..total {
            let mut u = t;
            for slot in pt.iter_mut().rev() {
                *slot = all[(u % qn) as usize].clone();
                u /= qn;
            }
            let ok = polys.iter().all(|p| {
                p.iter()
                    .fold(r.int(0.into()), |acc, (c, e)| {
                        let mut term = c.clone();
                        for (x, k) in pt.iter().zip(e) {
                            term = term.mul(&x.pow(&num_bigint::BigInt::from(*k)).unwrap());
                        }
                        acc.add(&term)
                    })
                    .is_zero()
            });
            if ok {
                sols.push(pt.iter().cloned().map(ff::value).collect());
                if sols.len() > 10_000 {
                    return Err("solve: more than 10000 solutions".into());
                }
            }
        }
        self.note(&format!(
            "All {} solutions in {}, one per row ({}), found by trying each of the {} points.",
            sols.len(),
            r.name(),
            xs.join(", "),
            points
        ));
        Ok(match sols.len() {
            0 => Expr::Matrix(vec![]),
            1 => row(sols.pop().unwrap()),
            _ => Expr::Matrix(sols),
        })
    }

    fn solve_mod(&mut self, f: &Node, x: &Node, n: &Node) -> R<Expr> {
        let nv = self.eval(n)?;
        if let Some(r) = crate::ffield::as_ring(&nv) {
            return self.solve_ring(f, x, r);
        }
        if matches!(x, Node::Matrix(_)) {
            let n = nv
                .num()
                .and_then(|v| v.as_bigint())
                .ok_or("solve(eqs, vars, N): N must be an integer or a ring such as gf(4)")?;
            let r = if crate::numtheory::is_prime(&n) {
                crate::ffield::gf(&n)?
            } else {
                crate::ffield::zmod(&n)?
            };
            return self.solve_ring(f, x, r);
        }
        let x = name(x, "solve: x")?;
        let n = match nv {
            Expr::Num(v) => v.as_bigint(),
            _ => None,
        }
        .ok_or("solve(f, x, N): N must be an integer or a ring such as gf(4)")?;
        let fx = crate::eval::equation_lhs(&self.eval_hidden(f, std::slice::from_ref(&x))?);
        let c =
            cas::poly_coeffs(&fx, &x).ok_or_else(|| cas::not_poly("solve(f, x, N)", &fx, &x))?;
        let mut ints = vec![];
        for e in &c {
            let r = e
                .num()
                .and_then(|v| v.big())
                .ok_or("solve(f, x, N): the coefficients must be integers or fractions")?;
            let inv = crate::numtheory::modinv(&r.denom().clone(), &n).ok_or_else(|| {
                format!(
                    "solve(f, x, N): the denominator {} has no inverse mod {}",
                    r.denom(),
                    n
                )
            })?;
            ints.push(r.numer() * inv);
        }
        let t = crate::modsolve::solve(&ints, &n)?;
        let md = crate::modsolve::notes(&t, &show(&fx), &x, self.teaching());
        self.note2(crate::teach::plain(&md), md);
        let roots: Vec<Expr> = t
            .roots
            .iter()
            .cloned()
            .map(crate::extra_cmd::bnum)
            .collect();
        Ok(if roots.is_empty() {
            Expr::Matrix(vec![])
        } else {
            row(roots)
        })
    }

    fn fsolve(&mut self, args: &[Node]) -> R<Expr> {
        let [f, x, g] = args else {
            return Err(
                "usage: fsolve(f, x, guess): a numeric root of f = 0 near the guess".into(),
            );
        };
        if let Node::Matrix(_) = x {
            // a system: fsolve([f1 f2], [x y], [x0 y0])
            let xs = names(x, "fsolve: the unknowns")?;
            let fx: Vec<Expr> = match self.eval_hidden(f, &xs)? {
                Expr::Matrix(m) => m
                    .into_iter()
                    .flatten()
                    .map(|e| crate::eval::equation_lhs(&e))
                    .collect(),
                e => vec![crate::eval::equation_lhs(&e)],
            };
            let g: Vec<f64> = match self.eval(g)? {
                Expr::Matrix(m) => m
                    .into_iter()
                    .flatten()
                    .map(|e| numeric::value(&e))
                    .collect(),
                e => vec![numeric::value(&e)],
            };
            if g.len() != xs.len() || g.iter().any(|v| !v.is_finite()) {
                return Err("fsolve: the guess needs one number per unknown".into());
            }
            let free: Vec<String> = fx
                .iter()
                .flat_map(|e| numeric::free(e, &xs.iter().map(|s| s.as_str()).collect::<Vec<_>>()))
                .collect();
            if !free.is_empty() {
                return Err(format!("fsolve: give values to {} first", free.join(", ")));
            }
            let (r, direct) =
                crate::vcalc::newton(&fx, &xs, &g).map_err(|e| format!("fsolve: {}", e))?;
            self.note(if direct {
                "Damped Newton's method for a system (Levenberg-Marquardt): at each step it replaces the equations by their linear approximation (the Jacobian) and takes a step that never makes the error grow; from a good guess it converges as fast as Newton's method. Another guess can give another solution."
            } else {
                "The guess alone did not lead to a solution, so fsolve restarted the damped Newton's method (Levenberg-Marquardt) from points scattered around the guess; this is the first solution one of them reached. Another guess can give another solution."
            });
            return Ok(row(r.into_iter().map(Expr::float).collect()));
        }
        let x = name(x, "fsolve: x")?;
        let fx = match self.eval_hidden(f, std::slice::from_ref(&x)) {
            Ok(v) => crate::eval::equation_lhs(&v),
            Err(e) if Session::grew(&e) => {
                // a loop that can't run on a symbol: run it at each step
                let g = self.eval(g)?;
                let x0 = real(&g, "fsolve")?;
                // lhs == rhs as lhs - rhs, so the comparison doesn't decide at a number
                let f = match f {
                    Node::Bin(crate::parser::Op::Eq, a, b) => {
                        Node::Bin(crate::parser::Op::Sub, a.clone(), b.clone())
                    }
                    f => f.clone(),
                };
                return Ok(Expr::float(cas::fsolve_with(&x, x0, |v| {
                    let r = self.with_values(&f, &x, &[Expr::float(v)])?;
                    Ok(numeric::value(&crate::eval::equation_lhs(&r[0])))
                })?));
            }
            Err(e) => return Err(e),
        };
        let free = numeric::free(&fx, &[x.as_str()]);
        if !free.is_empty() {
            return Err(format!("fsolve: give values to {} first", free.join(", ")));
        }
        let g = self.eval(g)?;
        Ok(Expr::float(cas::fsolve(&fx, &x, real(&g, "fsolve")?)?))
    }

    /// prod(f, k, a, inf): the cosine product of Viete, or exp of the sum of the logs
    fn infinite_product(&mut self, fk: &Expr, k: &str, a: &Expr) -> R<Expr> {
        use crate::expr::Func;
        // cos(c/2^k) for k = a, a+1, ...: sin(x)/x with x = c/2^(a-1), from sin(2u) = 2 sin(u) cos(u)
        if let Expr::Func(Func::Cos, u) = fk {
            let c = simplify(&mul2((**u).clone(), pow(Expr::int(2), Expr::sym(k))));
            if !c.contains_sym(k) {
                let x = simplify(&calc::subst(&mul2(Expr::int(2), (**u).clone()), k, a));
                self.note(format!(
                    "sin(2u) = 2 sin(u) cos(u), used again and again, gives sin(x) = 2^n sin(x/2^n) cos(x/2) cos(x/4) ... cos(x/2^n); as n grows 2^n sin(x/2^n) tends to x, so the product of the cosines is sin(x)/x, here with x = {}.",
                    show(&x)
                ));
                return Ok(simplify(&div(func(Func::Sin, x.clone()), x)));
            }
        }
        let logs = func(Func::Log, fk.clone());
        match crate::extra_cmd::symbolic_sum(&logs, k, a, &Expr::sym("inf"), true) {
            Ok(r) => {
                self.note("A product is exp of the sum of the logs of its factors; for a quotient of polynomials that sum is a combination of log-gamma values at the roots, which the reflection formula gamma(z) gamma(1 - z) = pi/sin(pi z) turns into elementary values when the roots pair up.");
                Ok(simplify(&crate::build::exp(r)))
            }
            Err(_) => {
                let a0 = a.num().filter(|n| n.is_integer()).and_then(|n| n.as_int());
                let v = a0
                    .filter(|_| fk.symbols().iter().all(|s| s == k))
                    .and_then(|a0| crate::nsum::nsum(&logs, k, a0, crate::num::FLOAT_DIGITS).ok())
                    .and_then(|q| num_traits::ToPrimitive::to_f64(&q))
                    .map(f64::exp);
                match v {
                    Some(v) if self.calc_mode() == "eval" || self.in_eval > 0 => Ok(Expr::float(v)),
                    Some(v) => Err(format!("prod: no closed form found. Numerically the product is {} (eval(prod(...)) or calc = \"eval\" returns that number)", show(&Expr::float(v)))),
                    None => Err("prod: no closed form found, and the partial products did not settle to a number".into()),
                }
            }
        }
    }

    fn sum(&mut self, product: bool, args: &[Node]) -> R<Expr> {
        let fname = if product { "prod" } else { "sum" };
        let [f, k, a, b] = args else {
            // sum(A): sum of the entries of a matrix
            if let [m] = args {
                if let Expr::Matrix(rows) = self.eval(m)? {
                    // true counts as 1 and false as 0, so sum(v > 0) counts
                    let all: Vec<Expr> = rows
                        .into_iter()
                        .flatten()
                        .map(|e| match e {
                            Expr::Bool(t) => Expr::int(t as i128),
                            other => other,
                        })
                        .collect();
                    return Ok(if product { mul(all) } else { add(all) });
                }
            }
            return Err(format!(
                "usage: {}(f, k, a, b) for k = a, a+1, ..., b, or {}(A) over the entries of a matrix",
                fname, fname
            ));
        };
        let k = name(k, &format!("{}: k", fname))?;
        let (a, b) = (self.eval(a)?, self.eval(b)?);
        if !product && (is_inf(&b) == 1 || !b.symbols().is_empty()) {
            // closed forms: sum(k^2, k, 1, n), sum(1/2^k, k, 0, inf)
            let fk = self.eval_hidden(f, std::slice::from_ref(&k))?;
            let r = match crate::extra_cmd::symbolic_sum(&fk, &k, &a, &b, is_inf(&b) == 1) {
                Ok(r) => r,
                // no closed form: the number, when the series settles numerically
                Err(e)
                    if e.starts_with("sum: no closed form")
                        && is_inf(&b) == 1
                        && fk.symbols().iter().all(|s| *s == k) =>
                {
                    let a0 = a.num().filter(|n| n.is_integer()).and_then(|n| n.as_int());
                    // the accelerated series (checked to its digits) first, the float extrapolation second
                    let v = match a0
                        .map(|a0| crate::nsum::nsum(&fk, &k, a0, crate::num::FLOAT_DIGITS))
                    {
                        Some(Ok(q)) => num_traits::ToPrimitive::to_f64(&q),
                        Some(Err(m)) if m.contains("diverges") => return Err(m),
                        _ => a0.and_then(|a0| crate::summation::numeric_series(&fk, &k, a0)),
                    };
                    let Some(v) = v else {
                        return Err(format!(
                            "{}; the partial sums did not settle to a number either",
                            e
                        ));
                    };
                    if self.calc_mode() == "eval" || self.in_eval > 0 {
                        self.note("No closed form was found; this is the value of the series in floating point (the series accelerated to infinitely many terms).");
                        return Ok(Expr::float(v));
                    }
                    return Err(format!(
                        "{}. Numerically the series is {} (eval(sum(...)) or calc = \"eval\" returns that number; eval({}, 30) gives 30 digits)",
                        e.trim_end_matches('.'),
                        show(&Expr::float(v)),
                        crate::parser::source(&Node::Call("sum".into(), args.to_vec()))
                    ));
                }
                Err(e) => return Err(e),
            };
            // a closed form at complex points (digamma at complex roots) loses a digit or
            // two in floating point: in eval mode the accelerated series gives the number
            if (self.calc_mode() == "eval" || self.in_eval > 0)
                && r.contains_const_i()
                && is_inf(&b) == 1
                && fk.symbols().iter().all(|s| *s == k)
            {
                let a0 = a.num().filter(|n| n.is_integer()).and_then(|n| n.as_int());
                if let Some(v) = a0
                    .and_then(|a0| crate::nsum::nsum(&fk, &k, a0, crate::num::FLOAT_DIGITS).ok())
                    .and_then(|q| num_traits::ToPrimitive::to_f64(&q))
                {
                    return Ok(Expr::float(v));
                }
            }
            // 0^(n - j) from (1 + z)^(n - j) at z = -1: 0 for n large enough, said in the note
            let mut zeros = vec![];
            let r2 = zero_powers(&r, &mut zeros);
            if zeros.is_empty() {
                if self.teaching() {
                    let md = crate::teach_algebra::sum_note(&fk, &k, &a, &b, &r);
                    self.note2(crate::teach::plain(&md), md);
                }
                return Ok(r);
            }
            // each exponent n - j: valid from n = j + 1 on; at n = j the power is 0^0 = 1
            let mut name = None;
            let mut small: Vec<(Number, Expr)> = vec![];
            for z in &zeros {
                let syms = z.symbols();
                let c = (syms.len() == 1)
                    .then(|| cas::poly_coeffs(&calc::expand(z), &syms[0]))
                    .flatten();
                let Some(c) = c.filter(|c| c.len() == 2 && c[1].is_one() && c[0].num().is_some())
                else {
                    name = None;
                    small.clear();
                    break;
                };
                if name.as_ref().is_some_and(|n: &String| *n != syms[0]) {
                    name = None;
                    small.clear();
                    break;
                }
                name = Some(syms[0].clone());
                let j = c[0].num().unwrap().neg();
                small.push((
                    j.clone(),
                    simplify(&calc::subst(&r, &syms[0], &Expr::Num(j))),
                ));
            }
            let md = match name {
                Some(n) => {
                    small.sort_by(|x, y| x.0.to_f64().total_cmp(&y.0.to_f64()));
                    let top = small.last().unwrap().0.add(Number::one());
                    let at: Vec<String> = small
                        .iter()
                        .map(|(j, v)| {
                            format!("{} = {} it is {}", n, show(&Expr::Num(j.clone())), show(v))
                        })
                        .collect();
                    format!(
                        "This is the sum for {} ≥ {}. For smaller {} a power 0^0 = 1 is left: at {}.",
                        n,
                        show(&Expr::Num(top)),
                        n,
                        at.join(", at ")
                    )
                }
                None => format!(
                    "This holds when {} are at least 1, so that each 0^(...) is 0.",
                    zeros.iter().map(show).collect::<Vec<_>>().join(", ")
                ),
            };
            self.note2(crate::teach::plain(&md), md);
            return Ok(simplify(&r2));
        }
        if product && is_inf(&b) == 1 {
            let fk = self.eval_hidden(f, std::slice::from_ref(&k))?;
            return self.infinite_product(&fk, &k, &a);
        }
        let (a, b) = (integer(&a, fname)?, integer(&b, fname)?);
        // in floating point: with calc = "eval" (or inside eval(...)) for long sums, and when the term has a decimal
        let numeric = (self.calc_mode() == "eval" || self.in_eval > 0) && b - a >= 1000;
        if numeric || node_has_decimal(f) {
            if let Ok(fk) = self.eval_hidden(f, std::slice::from_ref(&k)) {
                if let Some(v) = float_sum(&fk, &k, a, b, product)? {
                    return Ok(Expr::float(v));
                }
            }
        }
        if b - a >= 100_000 {
            return Err(format!(
                "{}: at most 100000 terms with exact arithmetic; for a decimal answer use eval({}(...)) (eval(sum(...), 30) for 30 digits) or calc = \"eval\", or write the term with a decimal (1.0/k^2), which runs in floating point up to {} terms",
                fname, fname, FLOAT_TERMS
            ));
        }
        // evaluate the body with k = a, a+1, ..., b, so factorial(k) etc. work
        let saved = self.vars.remove(&k);
        let mut terms: Vec<Expr> = vec![];
        let mut err = None;
        for i in a..=b {
            self.vars.insert(k.clone(), Expr::int(i));
            match self.eval(f) {
                // a condition counts 1 when it holds: sum(mod(k, 3) == 0, k, 1, 30)
                Ok(Expr::Bool(t)) => terms.push(Expr::int(t as i128)),
                Ok(v) => terms.push(v),
                Err(e) => {
                    err = Some(e);
                    break;
                }
            }
        }
        match saved {
            Some(v) => {
                self.vars.insert(k.clone(), v);
            }
            None => {
                self.vars.remove(&k);
            }
        }
        if let Some(e) = err {
            return Err(e);
        }
        // what the teach note needs: the first few terms, how many there are, the last one
        // (kept small so a sum of 100000 terms is not copied)
        let teach_bits = self.teaching().then(|| {
            (
                terms.iter().take(8).cloned().collect::<Vec<Expr>>(),
                terms.len(),
                terms.last().cloned().unwrap_or_else(Expr::zero),
            )
        });
        // exact fractions: added in a balanced tree, reduced once at the end
        // (adding them one by one reduces a huge fraction at every step)
        if terms.len() > 64 {
            let q: Option<Vec<num_rational::BigRational>> = terms
                .iter()
                .map(|t| t.num().filter(|n| n.is_exact()).and_then(|n| n.rational()))
                .collect();
            if let Some(q) = q {
                let v = tree_sum(&q, product).ok_or_else(|| {
                    format!(
                        "{}: the exact value is a fraction with more than 300000 digits; for its value, eval({}, 20) or calc = \"eval\"",
                        fname,
                        crate::parser::source(&Node::Call(fname.into(), args.to_vec()))
                    )
                })?;
                let r = Expr::Num(Number::from_big(v));
                self.finite_sum_teach(f, &k, a, b, product, &r, teach_bits);
                return Ok(r);
            }
        }
        let r = if product { mul(terms) } else { add(terms) };
        let r = if r.size() < 200 { simplify(&r) } else { r };
        self.finite_sum_teach(f, &k, a, b, product, &r, teach_bits);
        Ok(r)
    }

    /// the teach note for a sum or product with both limits numbers
    #[allow(clippy::too_many_arguments)]
    fn finite_sum_teach(
        &mut self,
        f: &Node,
        k: &str,
        a: i128,
        b: i128,
        product: bool,
        r: &Expr,
        bits: Option<(Vec<Expr>, usize, Expr)>,
    ) {
        let Some((shown, count, last)) = bits else {
            return;
        };
        if let Ok(fk) = self.eval_hidden(f, std::slice::from_ref(&k.to_string())) {
            let md = crate::teach_algebra::finite_sum_note(
                &fk, k, a, b, &shown, count, &last, product, r,
            );
            self.note2(crate::teach::plain(&md), md);
        }
    }

    /// eval(sum(f, k, a, b), digits): a series with no closed form or a finite sum of
    /// many terms, to that many digits. None when the closed form is the way to go.
    pub(crate) fn sum_digits(
        &mut self,
        args: &[Node],
        digits: u32,
        series: bool,
    ) -> R<Option<Expr>> {
        let [f, k, a, b] = args else {
            return Ok(None);
        };
        let want = digits;
        let digits = digits.max(crate::num::FLOAT_DIGITS);
        let Ok(k) = name(k, "sum: k") else {
            return Ok(None);
        };
        let (av, bv) = (self.eval(a)?, self.eval(b)?);
        let fk = self.eval_hidden(f, std::slice::from_ref(&k))?;
        if fk.symbols().iter().any(|s| *s != k) || matches!(fk, Expr::Matrix(_)) {
            return Ok(None);
        }
        let Some(a0) = exact_int(&av) else {
            return Ok(None);
        };
        if series != (is_inf(&bv) == 1) {
            return Ok(None);
        }
        let v = if series {
            crate::nsum::nsum(&fk, &k, a0, digits)?
        } else if let Some(b0) = exact_int(&bv).filter(|b0| b0 - a0 > 1000) {
            // a convergent series: the series from a minus the series past b
            if let Some(v) = crate::nsum::nsum_range(&fk, &k, a0, b0, digits) {
                return Ok(Some(Expr::Num(crate::num::dec(v, digits))));
            }
            if want < crate::num::FLOAT_DIGITS {
                if let Some(r) = float_sum(&fk, &k, a0, b0, false)?
                    .and_then(num_rational::BigRational::from_float)
                {
                    return Ok(Some(Expr::Num(crate::num::dec(r, digits))));
                }
            }
            if b0 - a0 >= MAX_DIGIT_TERMS {
                return Err(format!(
                    "sum: at most {} terms one by one with more than 16 digits (here the series does not converge, so its tail cannot be subtracted)",
                    MAX_DIGIT_TERMS
                ));
            }
            // each term in fixed point, a few guard digits for the rounding of each
            let bits = ((digits + 12) as f64 * std::f64::consts::LOG2_10) as u64 + 64;
            let scale = num_bigint::BigInt::from(1) << bits;
            let mut s = num_bigint::BigInt::from(0);
            for i in a0..=b0 {
                let t = crate::prec::value_rat(&calc::subst(&fk, &k, &Expr::int(i)), bits)?;
                s += (t * num_rational::BigRational::from_integer(scale.clone())).to_integer();
            }
            num_rational::BigRational::new(s, scale)
        } else {
            return Ok(None);
        };
        Ok(Some(Expr::Num(crate::num::dec(v, digits))))
    }

    fn unary(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        if let ("size", [a, k]) = (f, args) {
            // size(A, 1) rows, size(A, 2) columns
            let k = self
                .eval(k)?
                .num()
                .and_then(|k| k.as_int())
                .filter(|k| *k == 1 || *k == 2)
                .ok_or("size(A, k): k is 1 (rows) or 2 (columns)")?;
            let (r, c) = match self.eval(a)? {
                Expr::Matrix(m) => (m.len(), m.first().map_or(0, |r| r.len())),
                _ => (1, 1),
            };
            return Ok(Expr::int(if k == 1 { r } else { c } as i128));
        }
        if let ("round", [a, d]) = (f, args) {
            // round(x, d): d decimals, entry by entry
            let v = self.eval(a)?;
            let d = self
                .eval(d)?
                .num()
                .and_then(|k| k.as_int())
                .filter(|k| (0..=15).contains(k))
                .ok_or("round: the number of decimals must be a whole number from 0 to 15")?;
            let k = 10f64.powi(d as i32);
            // a quantity: round its number, keep its units (round(194.04 m, 1) = 194.0 m)
            if crate::units::has_units(&v) && !matches!(v, Expr::Matrix(_)) {
                if let Some((c, u)) =
                    crate::units::split(&v).filter(|(c, _)| !crate::units::has_units(c))
                {
                    let c = elementwise_num(&c, f, &|x| Expr::float((x * k).round() / k + 0.0))?;
                    return Ok(crate::build::mul2(c, crate::units::expr_of(&u)));
                }
            }
            return elementwise_num(&v, f, &|x| Expr::float((x * k).round() / k + 0.0));
        }
        let [a] = args else {
            return Err(format!("{} takes 1 argument", f));
        };
        let v = self.eval(a)?;
        // a quantity: round its number, keep its units (round(1686.3 VA) = 1686 VA)
        if matches!(f, "floor" | "ceil" | "round")
            && crate::units::has_units(&v)
            && !matches!(v, Expr::Matrix(_))
        {
            if let Some((c, u)) = crate::units::split(&v)
                .filter(|(c, u)| !u.is_empty() && !crate::units::has_units(c))
            {
                let g: fn(f64) -> f64 = match f {
                    "floor" => f64::floor,
                    "ceil" => f64::ceil,
                    _ => f64::round,
                };
                let c = elementwise_num(&c, f, &|x| Expr::int(g(x) as i128))?;
                return Ok(crate::build::mul2(c, crate::units::expr_of(&u)));
            }
        }
        let round = |g: fn(f64) -> f64| -> R<Expr> {
            elementwise_num(&v, f, &|x| {
                let r = g(x);
                if r.abs() < 1e30 {
                    Expr::int(r as i128)
                } else {
                    Expr::float(r)
                }
            })
        };
        match f {
            // a symbolic argument stays as factorial(n), so that
            // simplify(factorial(n + 2)/factorial(n)) gives (n + 1)(n + 2)
            "factorial"
                if exact_int(&v).is_none()
                    && !matches!(v, Expr::Matrix(_))
                    && calc::evalf(&v).num().is_none() =>
            {
                Ok(crate::special::apply("factorial", vec![v]))
            }
            "factorial" => cas::factorial(integer(&v, f)?),
            // floor and ceil of a letter stay as typed until the letter has a value
            "floor" | "ceil" if !matches!(v, Expr::Matrix(_)) && !v.symbols().is_empty() => {
                Ok(crate::special::apply(f, vec![v]))
            }
            "floor" | "ceil" | "round" if round_exact(&v, f).is_some() => {
                round_exact(&v, f).unwrap()
            }
            "floor" => round(f64::floor),
            "ceil" => round(f64::ceil),
            "round" => round(f64::round),
            "numer" | "denom" => {
                let (n, d) = calc::num_den(&calc::together(&v));
                Ok(if f == "numer" { n } else { d })
            }
            "rref" | "rank" | "null" => {
                let Expr::Matrix(m) = v else {
                    return Err(format!("{} needs a matrix", f));
                };
                if let Some(r) = crate::fmat::ring_of(&m)? {
                    let a = crate::fmat::lift(&m, &r)?;
                    return Ok(match f {
                        "rref" => crate::fmat::expr(&crate::fmat::rref(&a, &r)?.0),
                        "rank" => Expr::int(crate::fmat::rref(&a, &r)?.1.len() as i128),
                        _ => crate::fmat::expr(&crate::fmat::nullspace(&a, &r)?),
                    });
                }
                if self.teaching() && f == "rref" {
                    let (red, piv) = linalg::rref(&m);
                    let md = crate::teach_algebra::rref_note(&m, &red, &piv);
                    self.note2(crate::teach::plain(&md), md);
                    return Ok(Expr::Matrix(red));
                }
                match f {
                    "rref" => Ok(Expr::Matrix(linalg::rref(&m).0)),
                    "rank" => Ok(Expr::int(linalg::rref(&m).1.len() as i128)),
                    _ => {
                        let n = linalg::nullspace(&m);
                        Ok(if n.is_empty() {
                            Expr::Matrix(vec![])
                        } else {
                            Expr::Matrix(n)
                        })
                    }
                }
            }
            "eigvec" => {
                let Expr::Matrix(m) = v else {
                    return Err("eigvec needs a square matrix".into());
                };
                if let Some(r) = crate::fmat::ring_of(&m)? {
                    return self.ff_eigvec(&m, &r);
                }
                eigvec(&m).map(|(vecs, _)| Expr::Matrix(vecs))
            }
            "trace" | "size" | "eig" => {
                if let (Some(x), "trace") = (crate::qring::as_elem(&v), f) {
                    self.note("The field trace: the trace of multiplication by the element (the sum of its conjugates).");
                    return Ok(crate::qring::qnum(x.trace()));
                }
                let m = match v {
                    Expr::Matrix(m) => m,
                    _ if f == "size" => {
                        return Ok(Expr::Matrix(vec![vec![Expr::one(), Expr::one()]]));
                    }
                    s => vec![vec![s]],
                };
                let (r, c) = linalg::dims(&m);
                match f {
                    "size" => Ok(Expr::Matrix(vec![vec![
                        Expr::int(r as i128),
                        Expr::int(c as i128),
                    ]])),
                    _ if r != c => Err(format!("{} needs a square matrix", f)),
                    "trace" if crate::pmat::ring_of(&m)?.is_some() => {
                        let ring = crate::pmat::ring_of(&m)?.unwrap();
                        let a = crate::pmat::lift(&m, &ring)?;
                        Ok(crate::rpoly::value(crate::pmat::trace(&a, &ring)?))
                    }
                    _ if crate::fmat::ring_of(&m)?.is_some() => {
                        let ring = crate::fmat::ring_of(&m)?.unwrap();
                        let a = crate::fmat::lift(&m, &ring)?;
                        if f == "trace" {
                            let t = (0..r).fold(ring.int(0.into()), |acc, i| acc.add(&a[i][i]));
                            return Ok(crate::ffield::value(t));
                        }
                        let c = crate::fmat::charpoly(&a, &ring)?;
                        let roots = crate::fmat::roots(&c, &ring)?;
                        self.note(&format!(
                            "eig over {}: the roots in the field of det(A - x I) = {}; eigenvalues outside {} (in a bigger field) are not listed.",
                            ring.name(),
                            show(&ff_poly(&c, "x")),
                            ring.name()
                        ));
                        Ok(if roots.is_empty() {
                            Expr::Matrix(vec![])
                        } else {
                            row(roots.into_iter().map(crate::ffield::value).collect())
                        })
                    }
                    "trace" => Ok(simplify(&add((0..r).map(|i| m[i][i].clone()).collect()))),
                    _ => {
                        if let Some((vals, _)) = numeric_symmetric_eig(&m) {
                            self.note("eig: a symmetric matrix of numbers, diagonalized numerically (Jacobi rotations); eigenvalues in increasing order.");
                            return Ok(row(vals.into_iter().map(Expr::float).collect()));
                        }
                        if let Some(a) =
                            crate::control::decimal_matrix(&m).or_else(|| large_number_matrix(&m))
                        {
                            if let Some(ev) = crate::control::eigvals(&a) {
                                self.note("eig: a matrix with decimals (or of 5 or more rows), so its eigenvalues are found numerically (Hessenberg form and the shifted QR algorithm), each listed as often as it repeats: real ones first, then complex pairs.");
                                return Ok(row(ev
                                    .into_iter()
                                    .map(crate::control::cexpr)
                                    .collect()));
                            }
                        }
                        let p = charpoly(&m, "λ")?;
                        let c =
                            cas::poly_coeffs(&p, "λ").ok_or("eig: no characteristic polynomial")?;
                        let roots = cas::poly_roots(&c)?;
                        if self.teaching() {
                            let md = crate::teach_algebra::eig_note(&m, &p, "λ", &roots);
                            self.note2(crate::teach::plain(&md), md);
                        }
                        // each eigenvalue as often as it repeats (its multiplicity as a root)
                        let n = c.len() - 1;
                        if roots.len() >= n {
                            return Ok(row(roots));
                        }
                        let mut out = vec![];
                        for r in roots {
                            let mut k = 1;
                            let mut dp = crate::calc::deriv(&p, "λ");
                            while k < n && cas::is_zero(&crate::calc::subst(&dp, "λ", &r)) {
                                k += 1;
                                dp = crate::calc::deriv(&dp, "λ");
                            }
                            out.extend(std::iter::repeat_n(r, k));
                        }
                        Ok(row(out))
                    }
                }
            }
            _ => unreachable!(),
        }
    }

    /// eig(K, M) and eigvec(K, M): the generalized problem K v = λ M v (vibration modes
    /// with stiffness K and mass M). Matrices of numbers that are symmetric with M
    /// positive definite, with decimals or 3 or more rows: numerically; otherwise the
    /// exact roots of det(K - λ M) = 0
    fn geneig(&mut self, vecs: bool, args: &[Node]) -> R<Expr> {
        let what = if vecs { "eigvec" } else { "eig" };
        let get = |s: &mut Self, n: &Node| -> R<linalg::Mat> {
            match s.eval(n)? {
                Expr::Matrix(m) => Ok(m),
                v if v.is_scalar() => Ok(vec![vec![v]]),
                _ => Err(format!(
                    "{}(K, M) needs two square matrices of the same size",
                    what
                )),
            }
        };
        let (k, m) = (get(self, &args[0])?, get(self, &args[1])?);
        let n = k.len();
        if n == 0 || m.len() != n || k.iter().chain(&m).any(|r| r.len() != n) {
            return Err(format!(
                "{}(K, M) needs two square matrices of the same size",
                what
            ));
        }
        let nums = |a: &linalg::Mat| -> Option<Vec<Vec<f64>>> {
            a.iter()
                .map(|r| {
                    r.iter()
                        .map(|e| e.num().map(|x| x.to_f64()))
                        .collect::<Option<_>>()
                })
                .collect::<Option<_>>()
        };
        let numeric = match (nums(&k), nums(&m)) {
            (Some(a), Some(b)) => {
                let float = k
                    .iter()
                    .chain(&m)
                    .flatten()
                    .any(|e| e.num().is_some_and(|x| !x.is_exact()));
                (float || n >= 3).then_some((a, b))
            }
            _ => None,
        };
        if let Some((a, b)) = numeric {
            if let Some((vals, vs)) = generalized_symmetric(&a, &b) {
                if vecs {
                    self.note("eigvec(K, M): the modes v with K v = λ M v, as columns in the order of eig(K, M) (increasing λ), each scaled so that vᵀ M v = 1 (mass-normalized), computed numerically (Cholesky M = L Lᵀ and Jacobi rotations).");
                    return Ok(Expr::Matrix(
                        vs.into_iter()
                            .map(|r| r.into_iter().map(Expr::float).collect())
                            .collect(),
                    ));
                }
                self.note("eig(K, M): the λ with K v = λ M v, in increasing order, computed numerically (Cholesky M = L Lᵀ turns it into the symmetric problem L⁻¹ K L⁻ᵀ w = λ w). For stiffness K and mass M, the angular frequencies are sqrt(λ).");
                return Ok(row(vals.into_iter().map(Expr::float).collect()));
            }
            if !vecs {
                // not symmetric: the eigenvalues of M⁻¹ K
                let minv = linalg::inverse(&m)
                    .map_err(|_| "eig(K, M): M must be invertible".to_string())?;
                let p = linalg::matmul(&minv, &k)?;
                let pf =
                    nums(&linalg::map(&p, calc::evalf)).ok_or("eig(K, M): no numeric matrix")?;
                let ev = crate::control::eigvals(&pf)
                    .ok_or("eig(K, M): the QR iteration did not converge")?;
                self.note("eig(K, M): the λ with K v = λ M v, as the eigenvalues of M⁻¹ K (numerically, shifted QR): real ones first, then complex pairs.");
                return Ok(row(ev.into_iter().map(crate::control::cexpr).collect()));
            }
            return Err(
                "eigvec(K, M): numerically, K must be symmetric and M symmetric positive definite"
                    .into(),
            );
        }
        // exact: the roots of det(K - λ M)
        let lam = Expr::sym("λ");
        let mut pm = k.clone();
        for i in 0..n {
            for j in 0..n {
                pm[i][j] = sub(k[i][j].clone(), mul2(lam.clone(), m[i][j].clone()));
            }
        }
        let p = simplify(&linalg::det(&pm)?);
        let c =
            cas::poly_coeffs(&p, "λ").ok_or("eig(K, M): det(K - λ M) is not a polynomial in λ")?;
        if c.len() < 2 {
            return Err("eig(K, M): det(K - λ M) doesn't depend on λ (M is singular)".into());
        }
        let roots = cas::poly_roots(&c)?;
        if !vecs {
            self.note(format!(
                "eig(K, M): the λ with K v = λ M v are the roots of det(K - λ M) = {} = 0.",
                show(&p)
            ));
            return Ok(row(roots));
        }
        // each mode: the null space of K - λ M
        let mut cols: Vec<Vec<Expr>> = vec![];
        for r in roots {
            let at = linalg::map(&pm, |e| simplify(&calc::subst(e, "λ", &r)));
            let ns = linalg::nullspace(&at);
            if ns.is_empty() {
                continue;
            }
            // the null space's basis vectors are its columns
            let k2 = ns[0].len();
            for j in 0..k2 {
                cols.push(ns.iter().map(|row| row[j].clone()).collect());
            }
        }
        self.note("eigvec(K, M): for each λ (as eig(K, M) lists them), the vectors v with (K - λ M) v = 0, as columns.");
        Ok(Expr::Matrix(
            (0..n)
                .map(|i| cols.iter().map(|c| c[i].clone()).collect())
                .collect(),
        ))
    }

    /// gcd of two polynomials in one variable over Q, or mod a prime p: monic
    fn poly_gcd(&mut self, a: &Expr, b: &Expr, p: Option<num_bigint::BigInt>) -> R<Expr> {
        use num_rational::BigRational;
        let mut vars: Vec<String> = a.symbols();
        for v in b.symbols() {
            if !vars.contains(&v) {
                vars.push(v);
            }
        }
        if vars.len() > 1 {
            return Err(format!(
                "gcd: polynomials in one variable only, got {}",
                vars.join(", ")
            ));
        }
        let x = vars.pop().unwrap_or_else(|| "x".to_string());
        let coeffs = |e: &Expr| -> R<Vec<BigRational>> {
            let c = cas::poly_coeffs(&calc::expand(e), &x).ok_or_else(|| {
                cas::size_limit("gcd", e, &x).unwrap_or_else(|| {
                    format!("gcd: {} is not a polynomial", crate::print::brief(e))
                })
            })?;
            c.iter()
                .map(|c| {
                    simplify(c)
                        .num()
                        .and_then(|n| n.rational())
                        .ok_or_else(|| "gcd: the coefficients must be rational numbers".to_string())
                })
                .collect()
        };
        let (ca, cb) = (coeffs(a)?, coeffs(b)?);
        let trim = |mut v: Vec<BigRational>| {
            while v.last().is_some_and(|c| c.is_zero()) {
                v.pop();
            }
            v
        };
        let g: Vec<BigRational> = if let Some(p) = p {
            let ints = |v: &[BigRational]| -> R<Vec<num_bigint::BigInt>> {
                v.iter()
                    .map(|c| {
                        let d = c.denom().clone();
                        let inv =
                            crate::numtheory::modinv(&num_integer::Integer::mod_floor(&d, &p), &p)
                                .ok_or("gcd: a denominator is divisible by p")?;
                        Ok(num_integer::Integer::mod_floor(&(c.numer() * inv), &p))
                    })
                    .collect()
            };
            crate::modsolve::gcd(&ints(&ca)?, &ints(&cb)?, &p)
                .into_iter()
                .map(BigRational::from_integer)
                .collect()
        } else {
            let (mut u, mut v) = (trim(ca), trim(cb));
            while !v.is_empty() {
                // u mod v
                let mut r = u.clone();
                let m = v.len() - 1;
                while r.len() > m && !r.is_empty() {
                    let lead = r[r.len() - 1].clone() / v[m].clone();
                    let k = r.len() - 1 - m;
                    for j in 0..=m {
                        r[k + j] = r[k + j].clone() - lead.clone() * v[j].clone();
                    }
                    r.pop();
                    r = trim(r);
                }
                u = v;
                v = r;
            }
            match u.last().cloned() {
                Some(l) => u.into_iter().map(|c| c / l.clone()).collect(),
                None => u,
            }
        };
        let xs = Expr::sym(&x);
        let terms: Vec<Expr> = g
            .into_iter()
            .enumerate()
            .filter(|(_, c)| !c.is_zero())
            .map(|(k, c)| mul2(crate::qring::qnum(c), pow(xs.clone(), Expr::int(k as i128))))
            .collect();
        let note = match &terms[..] {
            [] => "gcd: both polynomials are 0.".to_string(),
            _ => "gcd of polynomials: Euclid's algorithm (divide, keep the remainder, repeat until it is 0), made monic.".to_string(),
        };
        self.note(note);
        Ok(simplify(&add(terms)))
    }

    fn binary(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        if f == "gcd" && args.len() == 3 {
            let (a, b) = (self.eval(&args[0])?, self.eval(&args[1])?);
            let p = big_integer(&self.eval(&args[2])?, "gcd")?;
            if p < num_bigint::BigInt::from(2) || !crate::numtheory::is_prime(&p) {
                return Err("gcd(f, g, p): p must be a prime".into());
            }
            return self.poly_gcd(&a, &b, Some(p));
        }
        let [a, b] = args else {
            return Err(format!("{} takes 2 arguments", f));
        };
        if f == "charpoly" || f == "degree" {
            let x = name(b, &format!("{}: the second argument", f))?;
            let v = self.eval_hidden(a, std::slice::from_ref(&x))?;
            if f == "degree" {
                // by terms, not by a dense list of coefficients: any degree
                let d = cas::poly_degree(&v, &x).map_err(|_| cas::not_poly("degree", &v, &x))?;
                return Ok(Expr::int(d as i128));
            }
            let Expr::Matrix(m) = v else {
                return Err("charpoly needs a matrix".into());
            };
            if let Some(r) = crate::pmat::ring_of(&m)? {
                let a = crate::pmat::lift(&m, &r)?;
                self.note(&format!(
                    "det(A - {} I) over {}, computed without division (Berkowitz).",
                    x,
                    r.name()
                ));
                return Ok(crate::rpoly::value(crate::pmat::charpoly(&a, &r, &x)?));
            }
            if let Some(r) = crate::fmat::ring_of(&m)? {
                let a = crate::fmat::lift(&m, &r)?;
                let c = crate::fmat::charpoly(&a, &r)?;
                self.note(&format!(
                    "det(A - {} I) with coefficients in {} (shown by their representatives).",
                    x,
                    r.name()
                ));
                return Ok(ff_poly(&c, &x));
            }
            return charpoly(&m, &x);
        }
        let (va, vb) = (self.eval(a)?, self.eval(b)?);
        match f {
            "binomial" if exact_int(&va).is_some() && exact_int(&vb).is_some() => {
                Ok(cas::binomial(integer(&va, f)?, integer(&vb, f)?))
            }
            "binomial" => {
                let num_ok = |v: &Expr| v.num().is_none_or(|n| n.is_integer());
                if !num_ok(&va)
                    || !num_ok(&vb)
                    || matches!(va, Expr::Matrix(_))
                    || matches!(vb, Expr::Matrix(_))
                {
                    return Err(format!(
                        "binomial needs whole numbers or symbols, got {} and {}",
                        show(&va),
                        show(&vb)
                    ));
                }
                Ok(crate::special::apply("binomial", vec![va, vb]))
            }
            "gcd" | "lcm" => {
                if f == "gcd"
                    && !(va.num().is_some_and(|n| n.is_integer())
                        && vb.num().is_some_and(|n| n.is_integer()))
                {
                    return self.poly_gcd(&va, &vb, None);
                }
                let (x, y) = (big_integer(&va, f)?, big_integer(&vb, f)?);
                let g = num_integer::Integer::gcd(&x, &y);
                Ok(crate::extra_cmd::bnum(if f == "gcd" {
                    g
                } else if g.is_zero() {
                    g
                } else {
                    (x / &g * y).abs()
                }))
            }
            "mod" => match (&va, &vb) {
                (Expr::Matrix(m), b) => Ok(Expr::Matrix(
                    m.iter()
                        .map(|r| r.iter().map(|x| modulo(x, b)).collect::<R<_>>())
                        .collect::<R<_>>()?,
                )),
                (a, Expr::Matrix(m)) => Ok(Expr::Matrix(
                    m.iter()
                        .map(|r| r.iter().map(|y| modulo(a, y)).collect::<R<_>>())
                        .collect::<R<_>>()?,
                )),
                (a, b) => modulo(a, b),
            },
            "dot" | "cross" => {
                let flat = |e: Expr| -> Vec<Expr> {
                    match e {
                        Expr::Matrix(m) => m.into_iter().flatten().collect(),
                        o => vec![o],
                    }
                };
                let (u, v) = (flat(va), flat(vb));
                if u.len() != v.len() {
                    return Err(format!("{}: the vectors must have the same length", f));
                }
                if f == "dot" {
                    return Ok(simplify(&add(u
                        .iter()
                        .zip(&v)
                        .map(|(p, q)| mul2(p.clone(), q.clone()))
                        .collect())));
                }
                if u.len() != 3 {
                    return Err("cross needs two vectors of length 3".into());
                }
                let c = |i: usize, j: usize| {
                    simplify(&sub(
                        mul2(u[i].clone(), v[j].clone()),
                        mul2(u[j].clone(), v[i].clone()),
                    ))
                };
                Ok(Expr::Matrix(vec![vec![c(1, 2), c(2, 0), c(0, 1)]]))
            }
            _ => unreachable!(),
        }
    }

    fn coeff(&mut self, args: &[Node]) -> R<Expr> {
        let [p, x, n] = args else {
            return Err("usage: coeff(p, x, n): the coefficient of x^n in p".into());
        };
        // coeff(law, cos(phi), 1), coeff(fit, exp(-t), 1): the coefficient of a subexpression
        if !matches!(x, Node::Ident(_)) {
            let target = self.eval(x)?;
            if matches!(
                target,
                Expr::Num(_) | Expr::Matrix(_) | Expr::Obj(_) | Expr::Str(_) | Expr::Bool(_)
            ) {
                return Err(
                    "coeff(p, x, n): x must be a variable name or an expression such as cos(phi)"
                        .into(),
                );
            }
            let v = self.eval(p)?;
            let n = exact_int(&self.eval(n)?)
                .filter(|k| *k >= 0)
                .ok_or("coeff: n must be a whole number")? as usize;
            let t = "coeff_term_";
            let w = simplify(&crate::calc::subst_expr(&v, &target, &Expr::Sym(t.into())));
            let c = cas::poly_coeff(&w, t, n)
                .map_err(|_| cas::not_poly_as("coeff", &v, &w, t, &show(&target)))?;
            let c = simplify(&c);
            if c.symbols().iter().any(|s| s == t) {
                return Err(format!(
                    "coeff: {} is not a polynomial in {}",
                    crate::print::brief(&v),
                    show(&target)
                ));
            }
            return Ok(c);
        }
        let x = name(x, "coeff: x")?;
        let v = self.eval_hidden(p, std::slice::from_ref(&x))?;
        let n = self.eval(n)?;
        let n = exact_int(&n)
            .filter(|k| *k >= 0)
            .ok_or("coeff: n must be a whole number")? as usize;
        // by terms, not by a dense list of coefficients: any degree
        let c = cas::poly_coeff(&v, &x, n).map_err(|_| cas::not_poly("coeff", &v, &x))?;
        Ok(simplify(&c))
    }

    fn polarplot(&mut self, args: &[Node]) -> R<Expr> {
        let [r, t, a, b] = args else {
            return Err(
                "usage: polarplot(r, phi, from, to): the curve at distance r(phi) from the origin"
                    .into(),
            );
        };
        let tn = name(t, "polarplot: the angle")?;
        let rv = self.eval_hidden(r, std::slice::from_ref(&tn))?;
        let (a, b) = (self.eval(a)?, self.eval(b)?);
        let (a, b) = (real(&a, "polarplot")?, real(&b, "polarplot")?);
        let free = numeric::free(&rv, &[tn.as_str()]);
        if !free.is_empty() {
            return Err(format!(
                "polarplot: give values to {} first",
                free.join(", ")
            ));
        }
        let c = numeric::compile(&rv, &[tn.as_str()]);
        let pts = crate::plot::steps(a, b, crate::plot::SAMPLES)
            .iter()
            .map(|&s| {
                let rr = numeric::run(&c, &[s]);
                (rr * s.cos(), rr * s.sin())
            })
            .collect();
        let s = crate::plot::Series {
            label: format!("r = {}", crate::parser::source(r)),
            points: pts,
            ..Default::default()
        };
        Ok(Expr::Obj(Rc::new(Obj::Figure(crate::plot::Figure::new(
            vec![s],
            "x",
            "y",
            true,
        )))))
    }

    /// sketch(p): a 2D plot as a drawing, equal scales and no axes, ticks or grid
    fn sketch(&mut self, args: &[Node]) -> R<Expr> {
        if args.len() != 1 {
            return Err("usage: sketch(p): the plot p as a drawing, without axes or grid".into());
        }
        let p = self.eval(&args[0])?;
        let Expr::Obj(o) = &p else {
            return Err("sketch: the argument must be a plot".into());
        };
        let Obj::Figure(fig) = &**o else {
            return Err("sketch: only 2D plots can be drawn as a sketch".into());
        };
        if fig.log_x || fig.log_y {
            return Err("sketch: a plot with a logarithmic axis has no equal scales".into());
        }
        let mut g = fig.clone();
        g.equal_aspect = true;
        g.axes = false;
        g.x_label.clear();
        g.y_label.clear();
        Ok(Expr::Obj(Rc::new(Obj::Figure(g))))
    }

    /// window(p, x0, x1, y0, y1): show exactly that part of a 2D plot
    fn window(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: window(p, x0, x1, y0, y1): show x from x0 to x1 and y from y0 to y1";
        if args.len() != 5 {
            return Err(usage.into());
        }
        let p = self.eval(&args[0])?;
        let mut v = vec![];
        for a in &args[1..] {
            v.push(real(&self.eval(a)?, "window")?);
        }
        if !(v[0] < v[1] && v[2] < v[3]) || v.iter().any(|x| !x.is_finite()) {
            return Err("window: need x0 < x1 and y0 < y1".into());
        }
        let Expr::Obj(o) = &p else {
            return Err("window: the first argument must be a plot".into());
        };
        let Obj::Figure(fig) = &**o else {
            return Err("window: only 2D plots have a window".into());
        };
        let mut g = fig.clone();
        // on a log axis the window is given in values, kept as log10
        let lg = |x: f64, log: bool| if log { x.log10() } else { x };
        if (g.log_x && v[0] <= 0.0) || (g.log_y && v[2] <= 0.0) {
            return Err("window: a logarithmic axis needs positive limits".into());
        }
        g.window = Some((
            lg(v[0], g.log_x),
            lg(v[1], g.log_x),
            lg(v[2], g.log_y),
            lg(v[3], g.log_y),
        ));
        Ok(Expr::Obj(Rc::new(Obj::Figure(g))))
    }

    fn labels(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        let usage = match f {
            "labels" => {
                "usage: labels(p, \"x label\", \"y label\") (and a third for z on 3D plots)"
            }
            "legend" => "usage: legend(p, \"first curve\", \"second curve\", ...)",
            _ => {
                "usage: title(p, \"text\"), xlabel(p, \"text\"), ylabel(p, \"text\"), zlabel(p, \"text\")"
            }
        };
        if args.len() < 2 {
            return Err(usage.into());
        }
        let p = self.eval(&args[0])?;
        let mut texts = vec![];
        for a in &args[1..] {
            texts.push(label_text(a, self)?);
        }
        let Expr::Obj(o) = &p else {
            return Err(format!("{}: the first argument must be a plot", f));
        };
        let out = match &**o {
            Obj::Figure(fig) => {
                let mut g = fig.clone();
                match f {
                    "title" => g.title = texts.join(" "),
                    "xlabel" => g.x_label = texts.join(" "),
                    "ylabel" => g.y_label = texts.join(" "),
                    "labels" => {
                        g.x_label = texts[0].clone();
                        if let Some(y) = texts.get(1) {
                            g.y_label = y.clone();
                        }
                    }
                    "legend" => {
                        // a contour plot (labels "f = 1", "f = 2", ...) with one name: "name = 1", ...
                        let split = |l: &str| {
                            l.rsplit_once(" = ")
                                .map(|(a, b)| (a.to_string(), b.to_string()))
                                .or_else(|| {
                                    l.strip_prefix("level ")
                                        .map(|b| ("level".to_string(), b.to_string()))
                                })
                        };
                        let prefix = |l: &str| split(l).map(|p| p.0);
                        let first = g.series.first().and_then(|s| prefix(&s.label));
                        let contour = g.series.len() > 1
                            && first.is_some()
                            && g.series.iter().all(|s| prefix(&s.label) == first);
                        if texts.len() == 1 && contour {
                            for s in g.series.iter_mut() {
                                let level = split(&s.label).map(|p| p.1).unwrap_or_default();
                                s.label = format!("{} = {}", texts[0], level);
                            }
                        } else {
                            for (s, t) in g.series.iter_mut().zip(&texts) {
                                s.label = t.clone();
                            }
                        }
                    }
                    _ => return Err("zlabel needs a 3D plot".into()),
                }
                Obj::Figure(g)
            }
            Obj::Figure3D(fig) => {
                let mut g = fig.clone();
                match f {
                    "title" => g.title = texts.join(" "),
                    "xlabel" => g.labels[0] = texts.join(" "),
                    "ylabel" => g.labels[1] = texts.join(" "),
                    "zlabel" => g.labels[2] = texts.join(" "),
                    "labels" => {
                        for (l, t) in g.labels.iter_mut().zip(&texts) {
                            *l = t.clone();
                        }
                    }
                    "legend" => {
                        let mut it = texts.iter();
                        for s in g.surfaces.iter_mut() {
                            if let Some(t) = it.next() {
                                s.label = t.clone();
                            }
                        }
                        for c in g.curves.iter_mut() {
                            if let Some(t) = it.next() {
                                c.label = t.clone();
                            }
                        }
                    }
                    _ => unreachable!(),
                }
                Obj::Figure3D(g)
            }
            _ => return Err(format!("{}: the first argument must be a plot", f)),
        };
        Ok(Expr::Obj(Rc::new(out)))
    }
}

fn elementwise_num(v: &Expr, f: &str, g: &dyn Fn(f64) -> Expr) -> R<Expr> {
    match v {
        Expr::Matrix(m) => {
            let mut out = vec![];
            for r in m {
                let mut o = vec![];
                for e in r {
                    o.push(elementwise_num(e, f, g)?);
                }
                out.push(o);
            }
            Ok(Expr::Matrix(out))
        }
        // a complex number: each part on its own, round(2.46 - 1.73i, 1) = 2.5 - 1.7i
        e if e.contains_const_i() => {
            let (re, im) = crate::extra_cmd::tidy_parts(e)?;
            let (a, b) = (g(real(&re, f)?), g(real(&im, f)?));
            Ok(simplify(&crate::build::add2(
                a,
                crate::build::mul2(b, Expr::Const(crate::expr::Const::I)),
            )))
        }
        e => Ok(g(real(e, f)?)),
    }
}

/// A polynomial with ring coefficients (low to high), written with their
/// representatives
pub(crate) fn ff_poly(c: &[crate::ffield::Elem], x: &str) -> Expr {
    let xv = Expr::sym(x);
    let terms: Vec<Expr> = c
        .iter()
        .enumerate()
        .rev()
        .filter(|(_, e)| !e.is_zero())
        .map(|(k, e)| {
            let co = e.lift();
            match k {
                0 => co,
                1 => mul2(co, xv.clone()),
                _ => mul2(co, pow(xv.clone(), Expr::int(k as i128))),
            }
        })
        .collect();
    if terms.is_empty() {
        Expr::zero()
    } else {
        simplify(&add(terms))
    }
}

/// det(A - x I), expanded
pub(crate) fn charpoly(m: &[Vec<Expr>], x: &str) -> R<Expr> {
    let (r, c) = linalg::dims(&m.to_vec());
    if r != c {
        return Err("charpoly needs a square matrix".into());
    }
    let xv = Expr::sym(x);
    let a: Vec<Vec<Expr>> = (0..r)
        .map(|i| {
            (0..r)
                .map(|j| {
                    if i == j {
                        sub(m[i][j].clone(), xv.clone())
                    } else {
                        m[i][j].clone()
                    }
                })
                .collect()
        })
        .collect();
    let d = linalg::det(&a)?;
    let p = calc::expand(&d);
    Ok(match cas::poly_coeffs(&p, x) {
        Some(c) => add(c
            .iter()
            .enumerate()
            .map(|(k, v)| mul2(simplify(v), pow(xv.clone(), Expr::int(k as i128))))
            .collect()),
        None => p,
    })
}

/// definite integral; splits at singular points inside the interval
/// c x^p e^(-k x) integrated from 0 to inf = c gamma(p+1) / k^(p+1)
/// The integral over the whole line of P(x) e^(Q(x)), P a polynomial and Q
/// quadratic with negative leading coefficient (symbolic leading coefficients
/// are taken to make it so): with Q = -a x^2 + b x + c, it is
/// e^(c + b^2/(4a)) sqrt(pi/a) E[P(m + Z)], m = b/(2a), Z normal with variance 1/(2a).
pub(crate) fn gaussian_integral(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if is_inf(a) != -1 || is_inf(b) != 1 {
        return None;
    }
    let fs = match fx {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    };
    let mut q = vec![];
    let mut rest = vec![];
    for f in fs {
        match &f {
            Expr::Pow(base, e)
                if **base == Expr::Const(crate::expr::Const::E) && e.contains_sym(x) =>
            {
                q.push((**e).clone())
            }
            _ => rest.push(f),
        }
    }
    if q.is_empty() {
        return None;
    }
    let co = cas::poly_coeffs(&calc::expand(&add(q)), x)?;
    if co.len() != 3 {
        return None;
    }
    let aa = calc::simplify(&neg(co[2].clone()));
    let av = numeric::value(&aa);
    if av.is_finite() && av <= 0.0 || crate::assume::sign(&aa) == Some(-1) {
        return None;
    }
    let pc = cas::poly_coeffs(&calc::expand(&mul(rest)), x)?;
    let m = div(co[1].clone(), mul2(Expr::int(2), aa.clone()));
    let var = div(Expr::one(), mul2(Expr::int(2), aa.clone()));
    // E[(m + Z)^n] = sum_j C(n, j) m^(n-j) E[Z^j], E[Z^(2i)] = (2i-1)!! var^i
    let mut terms = vec![];
    for (n, c) in pc.iter().enumerate() {
        if cas::is_zero(c) {
            continue;
        }
        let mut binom: i128 = 1;
        for j in 0..=n {
            if j > 0 {
                binom = binom * (n + 1 - j) as i128 / j as i128;
            }
            if j % 2 == 1 {
                continue;
            }
            let dfact: i128 = (1..j as i128).step_by(2).product();
            terms.push(mul(vec![
                c.clone(),
                Expr::int(binom * dfact.max(1)),
                pow(m.clone(), Expr::int((n - j) as i128)),
                pow(var.clone(), Expr::int(j as i128 / 2)),
            ]));
        }
    }
    let front = mul2(
        exp(add2(
            co[0].clone(),
            div(
                pow(co[1].clone(), Expr::int(2)),
                mul2(Expr::int(4), aa.clone()),
            ),
        )),
        sqrt(div(Expr::Const(crate::expr::Const::Pi), aa)),
    );
    let r = calc::simplify(&calc::expand(&mul2(front, add(terms))));
    let f = calc::factor(&r);
    Some(if f.size() < r.size() { f } else { r })
}

fn gamma_integral(fx: &Expr, x: &str, a: &Expr, b: &Expr) -> Option<Expr> {
    if !a.is_zero() || is_inf(b) != 1 {
        return None;
    }
    let fs = match fx {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    };
    let (mut p, mut k) = (None, None);
    let mut c = vec![];
    for f in fs {
        match &f {
            Expr::Sym(s) if s == x && p.is_none() => p = Some(Expr::one()),
            Expr::Pow(base, e)
                if matches!(&**base, Expr::Sym(s) if s == x)
                    && !e.contains_sym(x)
                    && p.is_none() =>
            {
                p = Some((**e).clone())
            }
            Expr::Pow(base, q)
                if **base == Expr::Const(crate::expr::Const::E)
                    && q.contains_sym(x)
                    && k.is_none() =>
            {
                let co = cas::poly_coeffs(q, x)?;
                if co.len() != 2 || !co[0].is_zero() {
                    return None;
                }
                k = Some(neg(co[1].clone()));
            }
            _ if !f.contains_sym(x) => c.push(f),
            _ => return None,
        }
    }
    let (p, k) = (p.unwrap_or_else(Expr::zero), k?);
    let pv = numeric::value(&p);
    let kv = numeric::value(&k);
    // whole p: the antiderivative already gives p!; need p > -1 and k > 0
    // (a symbolic p is taken to be > -1, the condition for the integral to exist)
    if pv.is_finite() && (pv <= -1.0 || pv.fract() == 0.0) || kv.is_finite() && kv <= 0.0 {
        return None;
    }
    let p1 = add2(p, Expr::one());
    Some(crate::ratfun::tidy(&mul(vec![
        mul(c),
        crate::special::apply("gamma", vec![p1.clone()]),
        pow(k, neg(p1)),
    ])))
}

/// u = p x + q with numbers p != 0, q: the root -q/p
fn linear_root(u: &Expr, x: &str) -> Option<(f64, Expr, Expr)> {
    let c = cas::poly_coeffs(u, x)?;
    if c.len() != 2 || !c[0].symbols().is_empty() || !c[1].symbols().is_empty() || c[1].is_zero() {
        return None;
    }
    let r = simplify(&neg(div(c[0].clone(), c[1].clone())));
    Some((numeric::value(&r), r, c[1].clone()))
}

/// arguments of heaviside, sign and abs (kinks) and of dirac (spikes)
fn kinks(e: &Expr, x: &str, out: &mut Vec<Expr>, spikes: &mut Vec<Expr>) {
    match e {
        Expr::Apply(f, a)
            if a.len() == 1 && (f == "heaviside" || f == "sign") && a[0].contains_sym(x) =>
        {
            out.push(a[0].clone())
        }
        Expr::Apply(f, a) if a.len() == 1 && f == "dirac" && a[0].contains_sym(x) => {
            spikes.push(a[0].clone())
        }
        Expr::Func(crate::expr::Func::Abs, a) if a.contains_sym(x) => {
            out.push((**a).clone());
            kinks(a, x, out, spikes)
        }
        Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) => {
            v.iter().for_each(|t| kinks(t, x, out, spikes))
        }
        Expr::Pow(p, q) => {
            kinks(p, x, out, spikes);
            kinks(q, x, out, spikes)
        }
        Expr::Func(_, a) => kinks(a, x, out, spikes),
        _ => {}
    }
}

/// replace heaviside(u), sign(u), abs(u) by their values where u has sign sg
fn fix_signs(e: &Expr, x: &str, at: f64) -> Expr {
    let sg = |u: &Expr| -> f64 {
        let v = numeric::value(&calc::subst(u, x, &Expr::float(at)));
        if v > 0.0 { 1.0 } else { -1.0 }
    };
    match e {
        Expr::Apply(f, a)
            if a.len() == 1 && (f == "heaviside" || f == "sign") && a[0].contains_sym(x) =>
        {
            let s = sg(&a[0]);
            match (f.as_str(), s > 0.0) {
                ("heaviside", true) => Expr::one(),
                ("heaviside", false) => Expr::zero(),
                (_, true) => Expr::one(),
                _ => Expr::int(-1),
            }
        }
        Expr::Func(crate::expr::Func::Abs, a) if a.contains_sym(x) => {
            let inner = fix_signs(a, x, at);
            if sg(a) > 0.0 { inner } else { neg(inner) }
        }
        Expr::Add(v) => add(v.iter().map(|t| fix_signs(t, x, at)).collect()),
        Expr::Mul(v) => mul(v.iter().map(|t| fix_signs(t, x, at)).collect()),
        Expr::Pow(p, q) => pow(fix_signs(p, x, at), fix_signs(q, x, at)),
        Expr::Func(f, a) => func(*f, fix_signs(a, x, at)),
        Expr::Apply(f, v) => {
            Expr::Apply(f.clone(), v.iter().map(|t| fix_signs(t, x, at)).collect())
        }
        o => o.clone(),
    }
}

/// piecewise integrands: split at the kinks of heaviside, sign and abs, and
/// sift out dirac(u): the integral of h(x) dirac(p x + q) is h(x0) / |p|
fn piecewise_definite(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> Option<R<Expr>> {
    let (mut ks, mut spikes) = (vec![], vec![]);
    kinks(fx, x, &mut ks, &mut spikes);
    if ks.is_empty() && spikes.is_empty() {
        return None;
    }
    let (lo, hi) = (real(a, "integrate").ok()?, real(b, "integrate").ok()?);
    if lo > hi {
        return Some(definite(fx, x, b, a, depth).map(neg));
    }
    if let Some(u) = spikes.first() {
        let (x0, r, p) = linear_root(u, x)?;
        let d = Expr::sym("dirac__");
        let marked = replace_apply(fx, "dirac", u, &d);
        let h = simplify(&calc::deriv(&marked, "dirac__"));
        if h.contains_sym("dirac__") {
            return Some(Err(
                "integrate: dirac must appear linearly (h(x) dirac(x - a))".into(),
            ));
        }
        let rest = simplify(&calc::subst(&marked, "dirac__", &Expr::zero()));
        let w = if x0 > lo && x0 < hi {
            Expr::one()
        } else if x0 == lo || x0 == hi {
            Expr::Num(Number::rat(1, 2).unwrap())
        } else {
            Expr::zero()
        };
        let pick = simplify(&mul(vec![
            w,
            calc::subst(&h, x, &r),
            pow(func(crate::expr::Func::Abs, p), Expr::int(-1)),
        ]));
        let base = if cas::is_zero(&rest) {
            Ok(Expr::zero())
        } else {
            definite(&rest, x, a, b, depth + 1)
        };
        return Some(base.map(|v| simplify(&add2(v, pick))));
    }
    let mut cuts: Vec<(f64, Expr)> = ks
        .iter()
        .filter_map(|u| linear_root(u, x))
        .filter(|(v, _, _)| *v > lo && *v < hi)
        .map(|(v, r, _)| (v, r))
        .collect();
    if cuts.len() < ks.len() && ks.iter().any(|u| linear_root(u, x).is_none()) {
        return None;
    }
    cuts.sort_by(|p, q| p.0.partial_cmp(&q.0).unwrap());
    cuts.dedup_by(|p, q| (p.0 - q.0).abs() < 1e-12);
    if depth > 6 {
        return None;
    }
    let mut pts = vec![(lo, a.clone())];
    pts.extend(cuts);
    pts.push((hi, b.clone()));
    let mut parts = vec![];
    for w in pts.windows(2) {
        let (l, h) = (w[0].0, w[1].0);
        let mid = match (l.is_finite(), h.is_finite()) {
            (true, true) => (l + h) / 2.0,
            (true, false) => l + 1.0,
            (false, true) => h - 1.0,
            _ => 0.0,
        };
        let piece = simplify(&fix_signs(fx, x, mid));
        match definite(&piece, x, &w[0].1, &w[1].1, depth + 1) {
            Ok(v) => parts.push(v),
            Err(e) => return Some(Err(e)),
        }
    }
    Some(Ok(simplify(&add(parts))))
}

fn replace_apply(e: &Expr, name: &str, arg: &Expr, by: &Expr) -> Expr {
    match e {
        Expr::Apply(f, a) if f == name && a.len() == 1 && a[0] == *arg => by.clone(),
        Expr::Add(v) => add(v.iter().map(|t| replace_apply(t, name, arg, by)).collect()),
        Expr::Mul(v) => mul(v.iter().map(|t| replace_apply(t, name, arg, by)).collect()),
        Expr::Pow(p, q) => pow(
            replace_apply(p, name, arg, by),
            replace_apply(q, name, arg, by),
        ),
        Expr::Func(f, a) => func(*f, replace_apply(a, name, arg, by)),
        o => o.clone(),
    }
}

fn contains_i(e: &Expr) -> bool {
    match e {
        Expr::Const(crate::expr::Const::I) => true,
        Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) => v.iter().any(contains_i),
        Expr::Pow(a, b) => contains_i(a) || contains_i(b),
        Expr::Func(_, a) => contains_i(a),
        _ => false,
    }
}

/// abs(c) of a real number c: c or -c
fn drop_const_abs(e: &Expr) -> Expr {
    use crate::expr::Func;
    let e = e.map_children(&mut |c| drop_const_abs(c));
    match &e {
        Expr::Func(Func::Abs, u) if u.symbols().is_empty() && !contains_i(u) => {
            let v = numeric::value(u);
            if v.is_finite() && v != 0.0 {
                simplify(&if v > 0.0 {
                    (**u).clone()
                } else {
                    neg((**u).clone())
                })
            } else {
                e
            }
        }
        _ => e,
    }
}

/// log(u) -> log(abs(u)) where u depends on x
fn abs_logs(e: &Expr, x: &str) -> Expr {
    use crate::expr::Func;
    let e = e.map_children(&mut |c| abs_logs(c, x));
    match &e {
        Expr::Func(Func::Log, u)
            if u.contains_sym(x) && !matches!(&**u, Expr::Func(Func::Abs, _)) =>
        {
            func(Func::Log, func(Func::Abs, (**u).clone()))
        }
        _ => e,
    }
}

/// F(a) by substitution, when F is continuous at the finite point a (checked in complex
/// arithmetic on both sides): for antiderivatives the limit rules can't take, such as
/// polylog(2, i*x) at x = 1
fn continuous_value(big_f: &Expr, x: &str, a: &Expr) -> Option<Expr> {
    if is_inf(a) != 0 || !a.symbols().is_empty() {
        return None;
    }
    let av = crate::cnum::ceval(a, &[])?;
    let at = |d: f64| {
        crate::cnum::ceval(big_f, &[(x, crate::cnum::C::new(av.re + d, av.im))])
            .filter(|c| c.is_finite())
    };
    let (l, r) = (at(-1e-7)?, at(1e-7)?);
    if l.sub(r).abs() > 1e-5 * (1.0 + l.abs()) {
        return None;
    }
    let v = simplify(&calc::subst(big_f, x, a));
    let c = crate::cnum::ceval(&v, &[]).filter(|c| c.is_finite())?;
    (c.sub(l).abs() <= 1e-5 * (1.0 + l.abs())).then_some(v)
}

pub(crate) fn definite(fx: &Expr, x: &str, a: &Expr, b: &Expr, depth: usize) -> R<Expr> {
    // factors free of x come out in front: the integral of f(theta)*g(r) over r is f(theta) times that of g(r)
    if let Expr::Mul(v) = fx {
        let (outside, inside): (Vec<Expr>, Vec<Expr>) =
            v.iter().cloned().partition(|f| !f.contains_sym(x));
        if !inside.is_empty() && outside.iter().any(|f| !f.symbols().is_empty()) {
            let g = definite(&mul(inside), x, a, b, depth)?;
            return Ok(simplify(&mul2(mul(outside), g)));
        }
    }
    // abs, sign, max, min: split where a branch changes
    if depth < 4 {
        if let Some(g) = crate::defint3::piecewise(fx, x, a, b, &|f, lo, hi| {
            definite(f, x, lo, hi, depth + 1).ok()
        }) {
            return Ok(g);
        }
    }
    if let Some(g) = gamma_integral(fx, x, a, b) {
        return Ok(g);
    }
    if let Some(g) = gaussian_integral(fx, x, a, b) {
        return Ok(g);
    }
    if let Some(g) = crate::defint2::laplace_table(fx, x, a, b) {
        return Ok(simplify(&g));
    }
    // a full period of a rational function of cos and sin
    if let (Ok(lo), Ok(hi)) = (real(a, "integrate"), real(b, "integrate")) {
        if (hi - lo - 2.0 * std::f64::consts::PI).abs() < 1e-12 {
            if let Some(g) = crate::laurent::period_integral(fx, x) {
                return Ok(g);
            }
        }
    }
    if is_inf(b) == 1 && (is_inf(a) == -1 || a.is_zero()) {
        if let Some(g) = crate::laurent::fourier_integral(fx, x, a.is_zero()) {
            return Ok(g);
        }
    }
    if let Some(r) = piecewise_definite(fx, x, a, b, depth) {
        return r;
    }
    let free = numeric::free(fx, &[x]);
    let (an, bn) = (real(a, "integrate").ok(), real(b, "integrate").ok());
    let numeric_ok = free.is_empty() && an.is_some() && bn.is_some();
    // singularities strictly inside: zeros of the denominator
    if let (Some(lo), Some(hi)) = (an, bn) {
        if depth < 4 {
            let (_, d) = calc::num_den(&calc::together(fx));
            if d.contains_sym(x) {
                if let Ok(roots) = cas::solve(&d, x) {
                    let (l, h) = if lo < hi { (lo, hi) } else { (hi, lo) };
                    let mut inside: Vec<(f64, Expr)> = roots
                        .into_iter()
                        .filter(|r| r.symbols().is_empty())
                        .filter_map(|r| {
                            let v = numeric::value(&r);
                            (v.is_finite() && v > l && v < h).then_some((v, r))
                        })
                        .collect();
                    inside.sort_by(|p, q| p.0.partial_cmp(&q.0).unwrap());
                    if !inside.is_empty() {
                        let mut cuts = vec![if lo < hi { a.clone() } else { b.clone() }];
                        cuts.extend(inside.into_iter().map(|p| p.1));
                        cuts.push(if lo < hi { b.clone() } else { a.clone() });
                        let mut parts = vec![];
                        for w in cuts.windows(2) {
                            parts.push(definite(fx, x, &w[0], &w[1], depth + 1)?);
                        }
                        let s = simplify(&add(parts));
                        return Ok(if lo < hi { s } else { neg(s) });
                    }
                }
            }
        }
    }
    let quad = || -> R<f64> {
        let (lo, hi) = (an.unwrap(), bn.unwrap());
        end_singular_quad(fx, x, a, b, lo, hi).unwrap_or_else(|| cas::nintegrate(fx, x, lo, hi))
    };
    let forward = match (an, bn) {
        (Some(p), Some(q)) => p <= q,
        _ => true,
    };
    let qopt = || if numeric_ok { quad().ok() } else { None };
    if let Some(r) = crate::defint3::exact_forms(fx, x, a, b) {
        return Ok(r);
    }
    if let Some(r) = crate::defint::patterns(fx, x, a, b, &qopt) {
        return Ok(r);
    }
    if let Some(r) = crate::defint2::rules(fx, x, a, b, &qopt) {
        return Ok(r);
    }
    if numeric_ok && a.is_zero() && b.is_one() {
        if let Some(r) = beta_definite(fx, x, &quad) {
            return Ok(r);
        }
    }
    // log(x)^m P(x)/(1 -+ x^q) on [0, 1] is a series summed term by term. Try it before the
    // search for an antiderivative, which for these integrands is long and finds nothing
    if numeric_ok
        && depth < 4
        && a.is_zero()
        && b.is_one()
        && fx.contains_func(crate::expr::Func::Log)
    {
        if let Some(r) = series_definite(fx, x, a, b, &quad) {
            return Ok(r);
        }
    }
    let mut numeric_fallback = None;
    if let Some(big_f) = cas::antiderivative(fx, x) {
        // log(u) in an antiderivative stands for log|u|: on a real interval take it so
        let big_f = if numeric_ok && !contains_i(fx) {
            abs_logs(&big_f, x)
        } else {
            big_f
        };
        let (sa, sb) = if forward {
            (Side::Right, Side::Left)
        } else {
            (Side::Left, Side::Right)
        };
        let fa = cas::limit(&big_f, x, &point(a, sa))
            .or_else(|e| continuous_value(&big_f, x, a).ok_or(e));
        let fb = cas::limit(&big_f, x, &point(b, sb))
            .or_else(|e| continuous_value(&big_f, x, b).ok_or(e));
        if let (Ok(fa), Ok(fb)) = (fa, fb) {
            if is_inf(&fa) != 0 || is_inf(&fb) != 0 {
                return Err("integrate: the integral diverges".into());
            }
            let mut res = simplify(&sub(fb, fa));
            if !free.is_empty() {
                // 0^(k + 1) left by a lower limit of 0: the integral converges only when it is 0
                fn zero_powers(e: &Expr) -> Expr {
                    if let Expr::Pow(b, p) = e {
                        if b.is_zero() && !p.symbols().is_empty() {
                            return Expr::zero();
                        }
                    }
                    e.map_children(&mut zero_powers)
                }
                let z = zero_powers(&res);
                if z != res {
                    res = simplify(&z);
                }
            }
            if numeric_ok {
                if let Ok(q) = quad() {
                    let v = numeric::value(&res);
                    if !v.is_finite() || (v - q).abs() > 1e-6 * (1.0 + q.abs()) {
                        numeric_fallback = Some(q);
                    }
                }
            }
            if numeric_fallback.is_none() {
                let res = drop_const_abs(&res);
                // logs of algebraic numbers that need not be there: a symmetry may give a shorter form
                if numeric_ok
                    && depth == 0
                    && res.contains_func(crate::expr::Func::Log)
                    && !fx.contains_func(crate::expr::Func::Log)
                {
                    if let Some(r) = symmetric_definite(fx, x, a, b, &quad) {
                        if show(&r).len() < show(&res).len() {
                            return Ok(r);
                        }
                    }
                }
                return Ok(res);
            }
        }
    }
    if numeric_ok || depth > 0 {
        if let Some(r) = crate::defint::transforms(fx, x, a, b, depth, &qopt) {
            return Ok(r);
        }
    }
    if numeric_ok || depth > 0 {
        if let Some(r) = crate::defint2::rewrites(fx, x, a, b, depth, &qopt) {
            return Ok(r);
        }
    }
    if let Some(q) = numeric_fallback {
        return Ok(Expr::float(q));
    }
    if numeric_ok && depth == 0 {
        if let Some(r) = symmetric_definite(fx, x, a, b, &quad) {
            return Ok(r);
        }
    }
    if numeric_ok && depth < 4 {
        if let Some(r) = series_definite(fx, x, a, b, &quad) {
            return Ok(r);
        }
    }
    if numeric_ok {
        return quad()
            .map(Expr::float)
            .map_err(|e| format!("integrate: {}", e));
    }
    if !free.is_empty() {
        return Err(format!(
            "integrate: can't integrate {} symbolically; give values to {} to get a number",
            show(fx),
            free.join(", ")
        ));
    }
    Err(format!(
        "integrate: can't integrate {} from {} to {}",
        show(fx),
        show(a),
        show(b)
    ))
}

/// The terms (coefficient, exponents) of an expanded polynomial in vars with
/// coefficients in the ring r
fn poly_terms(
    e: &Expr,
    vars: &[String],
    r: &std::rc::Rc<crate::ffield::Ring>,
) -> Option<Vec<(crate::ffield::Elem, Vec<u32>)>> {
    let terms: Vec<&Expr> = match e {
        Expr::Add(v) => v.iter().collect(),
        o => vec![o],
    };
    let mut out = vec![];
    for t in terms {
        let factors: Vec<&Expr> = match t {
            Expr::Mul(v) => v.iter().collect(),
            o => vec![o],
        };
        let mut c = r.int(1.into());
        let mut ex = vec![0u32; vars.len()];
        for f in factors {
            let (base, k) = match f {
                Expr::Pow(b, k) => (
                    &**b,
                    k.num()
                        .filter(|n| n.is_integer())
                        .and_then(|n| n.as_int())?,
                ),
                o => (o, 1),
            };
            match base {
                Expr::Sym(s) if k >= 0 => {
                    let i = vars.iter().position(|v| v == s)?;
                    ex[i] += k as u32;
                }
                _ => {
                    let v = r.from_expr(f).ok()?;
                    c = c.mul(&v);
                }
            }
        }
        out.push((c, ex));
    }
    Some(out)
}

/// 0^e with a symbolic e replaced by 0; the exponents are collected
fn zero_powers(e: &Expr, out: &mut Vec<Expr>) -> Expr {
    if let Expr::Pow(b, p) = e {
        if b.is_zero() && !p.symbols().is_empty() {
            if !out.contains(p) {
                out.push((**p).clone());
            }
            return Expr::zero();
        }
    }
    e.map_children(&mut |c| zero_powers(c, out))
}

/// Factors of a (held, uncancelled) expression whose vanishing sends it to infinity or
/// leaves it undefined — the denominators that bar a solve root, so x^2/x = 0 drops x = 0.
///
/// A division flips the roles of its two sides, so nesting is handled honestly: in
/// 1/(sigma/delta) the delta is a numerator, not a denominator, so delta = 0 makes the whole
/// thing 0 (a valid root, the Kerr horizons) rather than undefined. `poles` collects factors
/// that blow the expression up; `zeros` collects factors that drive it to 0; each reciprocal
/// swaps which is which.
pub(crate) fn pole_factors(e: &Expr) -> Vec<Expr> {
    use crate::expr::Hop;
    fn zeros(e: &Expr, out: &mut Vec<Expr>) {
        match e {
            Expr::Mul(v) => v.iter().for_each(|c| zeros(c, out)),
            Expr::Held(Hop::Mul | Hop::EMul, v) => v.iter().for_each(|c| zeros(c, out)),
            // a/b is 0 where a is 0 or b is infinite
            Expr::Held(Hop::Div | Hop::EDiv, v) if v.len() == 2 => {
                zeros(&v[0], out);
                poles(&v[1], out);
            }
            // b^(-n) is 0 where b is infinite; b^n is 0 where b is 0
            Expr::Pow(b, k) if k.is_negative_term() => poles(b, out),
            Expr::Pow(b, _) => zeros(b, out),
            Expr::Held(Hop::Pow | Hop::EPow, v) if v.len() == 2 && v[1].is_negative_term() => {
                poles(&v[0], out)
            }
            Expr::Held(Hop::Pow | Hop::EPow, v) if v.len() == 2 => zeros(&v[0], out),
            // a sum, a function, a symbol: it is 0 exactly where the whole of it is 0
            _ => out.push(e.clone()),
        }
    }
    fn poles(e: &Expr, out: &mut Vec<Expr>) {
        match e {
            Expr::Mul(v) => v.iter().for_each(|c| poles(c, out)),
            Expr::Add(v) => v.iter().for_each(|c| poles(c, out)),
            // a system [f1, f2]: each equation's own denominators
            Expr::Matrix(m) => m.iter().flatten().for_each(|c| poles(c, out)),
            Expr::Held(Hop::Mul | Hop::EMul | Hop::Add | Hop::Sub | Hop::Neg, v) => {
                v.iter().for_each(|c| poles(c, out))
            }
            // a/b blows up where a does or where b is 0
            Expr::Held(Hop::Div | Hop::EDiv, v) if v.len() == 2 => {
                poles(&v[0], out);
                zeros(&v[1], out);
            }
            // b^(-n) blows up where b is 0; b^n blows up where b does
            Expr::Pow(b, k) if k.is_negative_term() => zeros(b, out),
            Expr::Pow(b, _) => poles(b, out),
            Expr::Held(Hop::Pow | Hop::EPow, v) if v.len() == 2 && v[1].is_negative_term() => {
                zeros(&v[0], out)
            }
            Expr::Held(Hop::Pow | Hop::EPow, v) if v.len() == 2 => poles(&v[0], out),
            // an atom or a function has no sub-denominator that can blow it up
            _ => {}
        }
    }
    let mut out = vec![];
    poles(e, &mut out);
    out
}

/// a == b as a - b (also entry by entry in [eq1, eq2] and {eq1, eq2}), for solve
pub(crate) fn eq_as_difference(n: &Node) -> Node {
    match n {
        Node::Bin(Op::Eq, l, r) => Node::Bin(Op::Sub, l.clone(), r.clone()),
        Node::Matrix(rows) => Node::Matrix(
            rows.iter()
                .map(|r| r.iter().map(eq_as_difference).collect())
                .collect(),
        ),
        Node::List(v) => Node::List(v.iter().map(eq_as_difference).collect()),
        other => other.clone(),
    }
}

/// the most terms a floating-point sum or product runs over
const FLOAT_TERMS: i128 = 50_000_000;

/// a decimal number typed in the node
fn node_has_decimal(n: &Node) -> bool {
    let s = format!("{:?}", n);
    s.split("Num(\"").skip(1).any(|t| {
        let lit = t.split('"').next().unwrap_or("");
        lit.contains('.') || lit.contains('e') || lit.contains('E')
    })
}

/// sum (or product) of f for k = a..b in floating point; None when a term is not a plain number
fn float_sum(f: &Expr, k: &str, a: i128, b: i128, product: bool) -> R<Option<f64>> {
    use crate::cnum::{C, ceval};
    if f.symbols().iter().any(|s| s != k) {
        return Ok(None);
    }
    if b - a >= FLOAT_TERMS {
        return Err(format!(
            "{}: at most {} terms",
            if product { "prod" } else { "sum" },
            FLOAT_TERMS
        ));
    }
    let (mut acc, mut comp) = (if product { 1.0 } else { 0.0 }, 0.0f64);
    for i in a..=b {
        let Some(v) = ceval(f, &[(k, C::new(i as f64, 0.0))]) else {
            return Ok(None);
        };
        if v.im != 0.0 && v.im.abs() > 1e-12 * v.re.abs() {
            return Ok(None);
        }
        if product {
            acc *= v.re;
        } else {
            let y = v.re - comp;
            let z = acc + y;
            comp = (z - acc) - y;
            acc = z;
        }
    }
    Ok(Some(acc))
}

// ---------- definite integrals by a symmetry of the interval ----------
//
// For a substitution s that maps [a, b] onto itself (a + b - x; (1 - x)/(1 + x)
// on [0, 1]; 1/x on [0, inf]) the integral of f equals that of f(s(x)) |s'(x)|,
// so it is half the integral of f + f(s(x)) |s'(x)|. That sum is often simpler:
// log(1 + x)/(1 + x^2) on [0, 1] turns into log(2)/(1 + x^2), x sin(x)/(1 + cos(x)^2)
// on [0, pi] into pi sin(x)/(1 + cos(x)^2).

/// sin, cos, tan of (c pi + r) by the addition formulas, for a rational c
fn trig_shift(e: &Expr) -> Expr {
    use crate::expr::Func;
    let e = e.map_children(&mut |c| trig_shift(c));
    let Expr::Func(f @ (Func::Sin | Func::Cos | Func::Tan), arg) = &e else {
        return e;
    };
    let terms = match calc::expand(arg) {
        Expr::Add(v) => v,
        o => vec![o],
    };
    let pi = Expr::Const(crate::expr::Const::Pi);
    let (shift, rest): (Vec<Expr>, Vec<Expr>) = terms.into_iter().partition(|t| {
        simplify(&div(t.clone(), pi.clone()))
            .num()
            .is_some_and(|n| n.is_exact())
    });
    if shift.is_empty() || rest.is_empty() {
        return e;
    }
    let (c, r) = (add(shift), add(rest));
    let (sc, cc) = (
        simplify(&func(Func::Sin, c.clone())),
        simplify(&func(Func::Cos, c.clone())),
    );
    if sc.contains_func(Func::Sin) || cc.contains_func(Func::Cos) {
        return e;
    }
    let (sr, cr) = (func(Func::Sin, r.clone()), func(Func::Cos, r.clone()));
    match f {
        Func::Sin => add2(mul2(sc, cr), mul2(cc, sr)),
        Func::Cos => sub(mul2(cc, cr), mul2(sc, sr)),
        _ => {
            let tr = func(Func::Tan, r);
            if cc.is_zero() {
                return neg(div(Expr::one(), tr));
            }
            let tc = simplify(&div(sc, cc));
            div(add2(tc.clone(), tr.clone()), sub(Expr::one(), mul2(tc, tr)))
        }
    }
}

/// log(a b / c^n) as log(a) + log(b) - n log(c), on an interval where they are positive
fn log_expand(e: &Expr) -> Expr {
    use crate::expr::Func;
    let e = e.map_children(&mut |c| log_expand(c));
    let Expr::Func(Func::Log, arg) = &e else {
        return e;
    };
    let a = simplify(&calc::together(arg));
    let split = |a: &Expr| -> Expr {
        match a {
            Expr::Pow(b, n) if n.num().is_some() => {
                mul2((**n).clone(), func(Func::Log, (**b).clone()))
            }
            Expr::Num(n) if n.is_exact() && !n.is_integer() && n.to_f64() > 0.0 => sub(
                func(
                    Func::Log,
                    Expr::Num(crate::num::Number::int(n.numer().unwrap_or(1))),
                ),
                func(
                    Func::Log,
                    Expr::Num(crate::num::Number::int(n.denom().unwrap_or(1))),
                ),
            ),
            o => func(Func::Log, o.clone()),
        }
    };
    match &a {
        Expr::Mul(v) => add(v.iter().map(split).collect()),
        o => split(o),
    }
}

pub(crate) fn has_float_num(e: &Expr) -> bool {
    if let Expr::Num(n) = e {
        return !n.is_exact();
    }
    let mut found = false;
    e.map_children(&mut |c| {
        found = found || has_float_num(c);
        c.clone()
    });
    found
}

fn symmetric_definite(
    fx: &Expr,
    x: &str,
    a: &Expr,
    b: &Expr,
    quad: &dyn Fn() -> R<f64>,
) -> Option<Expr> {
    if !fx.contains_func(crate::expr::Func::Log)
        && !fx.contains_func(crate::expr::Func::Sin)
        && !fx.contains_func(crate::expr::Func::Cos)
        && !fx.contains_func(crate::expr::Func::Tan)
    {
        // a rational integrand has an antiderivative already
        return None;
    }
    let xv = Expr::sym(x);
    let mut cands = vec![];
    if is_inf(a) == 0 && is_inf(b) == 0 {
        cands.push(calc::subst(
            fx,
            x,
            &sub(add2(a.clone(), b.clone()), xv.clone()),
        ));
    }
    if a.is_zero() && b.is_one() {
        let s = div(sub(Expr::one(), xv.clone()), add2(Expr::one(), xv.clone()));
        cands.push(mul2(
            calc::subst(fx, x, &s),
            div(
                Expr::int(2),
                pow(add2(Expr::one(), xv.clone()), Expr::int(2)),
            ),
        ));
    }
    if a.is_zero() && is_inf(b) == 1 {
        let s = div(Expr::one(), xv.clone());
        cands.push(div(calc::subst(fx, x, &s), pow(xv.clone(), Expr::int(2))));
    }
    let q = quad().ok()?;
    for g in cands {
        let h = simplify(&log_expand(&simplify(&trig_shift(&add2(fx.clone(), g)))));
        let r = if cas::is_zero(&h) {
            Expr::zero()
        } else {
            if h.size() > 3 * fx.size() + 20 {
                continue;
            }
            match definite(&h, x, a, b, 1) {
                Ok(v) if !has_float_num(&v) && v.symbols().is_empty() => {
                    simplify(&div(v, Expr::int(2)))
                }
                _ => continue,
            }
        };
        let v = numeric::value(&r);
        if v.is_finite() && (v - q).abs() <= 1e-9 * (1.0 + q.abs()) {
            return Some(r);
        }
    }
    None
}

// ---------- definite integrals by a geometric series ----------
//
// log(x)^m P(x)/(1 - s x^q) on [0, 1] (s = 1 or -1) is the sum over k of s^k times
// the integrals of x^(qk + p) log(x)^m = (-1)^m m!/(qk + p + 1)^(m+1);
// x^p/(e^(cx) - s) on [0, inf] is the sum of s^k p!/(c (k + 1))^(p+1).
// The sum over k then has a closed form when sum finds one.

fn series_definite(
    fx: &Expr,
    x: &str,
    a: &Expr,
    b: &Expr,
    quad: &dyn Fn() -> R<f64>,
) -> Option<Expr> {
    use crate::expr::{Const, Func};
    let k = "k__";
    let kv = Expr::sym(k);
    let xv = Expr::sym(x);
    let factorial = |n: i128| Expr::Num(Number::from_bigint(cas::range_product(1, n)));
    let term = if a.is_zero() && b.is_one() {
        // split off log(x)^m
        let factors = match fx {
            Expr::Mul(v) => v.clone(),
            o => vec![o.clone()],
        };
        let logx = func(Func::Log, xv.clone());
        let mut m = 0i128;
        let mut rest = vec![];
        for f in factors {
            match &f {
                _ if f == logx => m += 1,
                Expr::Pow(base, e) if **base == logx && e.num().is_some_and(|n| n.is_integer()) => {
                    m += e.num()?.as_int()?
                }
                _ => rest.push(f),
            }
        }
        if m < 0 || m > 20 {
            return None;
        }
        let r = mul(rest);
        let (n, d) = calc::num_den(&calc::together(&r));
        let nc = cas::poly_coeffs(&calc::expand(&n), x)?;
        let dc = cas::poly_coeffs(&calc::expand(&d), x)?;
        let nz: Vec<usize> = (0..dc.len()).filter(|i| !cas::is_zero(&dc[*i])).collect();
        if nz.len() != 2
            || nz[0] != 0
            || nc.iter().chain(dc.iter()).any(|c| !c.symbols().is_empty())
        {
            return None;
        }
        let q = nz[1] as i128;
        let d0 = dc[0].clone();
        let s = simplify(&neg(div(dc[q as usize].clone(), d0.clone())));
        let sign = match s.num().and_then(|n| n.as_int()) {
            Some(1) => Expr::one(),
            Some(-1) => pow(Expr::int(-1), kv.clone()),
            _ => return None,
        };
        let mut t = vec![];
        for (p, c) in nc.iter().enumerate() {
            if cas::is_zero(c) {
                continue;
            }
            let den = pow(
                add2(mul2(Expr::int(q), kv.clone()), Expr::int(p as i128 + 1)),
                Expr::int(-(m + 1)),
            );
            t.push(mul(vec![c.clone(), den]));
        }
        let sgn = if m % 2 == 0 { 1 } else { -1 };
        mul(vec![
            Expr::int(sgn),
            factorial(m),
            div(Expr::one(), d0),
            sign,
            add(t),
        ])
    } else if a.is_zero() && is_inf(b) == 1 {
        let (n, d) = calc::num_den(&calc::together(fx));
        let nc = cas::poly_coeffs(&calc::expand(&n), x)?;
        let nz: Vec<usize> = (0..nc.len()).filter(|i| !cas::is_zero(&nc[*i])).collect();
        if nz.len() != 1 || !nc[nz[0]].symbols().is_empty() {
            return None;
        }
        let p = nz[0] as i128;
        // d = d1 e^(c x) + d0
        let terms = match calc::expand(&d) {
            Expr::Add(v) => v,
            _ => return None,
        };
        if terms.len() != 2 {
            return None;
        }
        let (mut d0, mut d1, mut c) = (None, None, None);
        for t in &terms {
            if !t.contains_sym(x) {
                d0 = Some(t.clone());
                continue;
            }
            let fs = match t {
                Expr::Mul(v) => v.clone(),
                o => vec![o.clone()],
            };
            let (ex, co): (Vec<Expr>, Vec<Expr>) = fs.into_iter().partition(|f| f.contains_sym(x));
            let [Expr::Pow(base, arg)] = &ex[..] else {
                return None;
            };
            if **base != Expr::Const(Const::E) {
                return None;
            }
            let cc = simplify(&div((**arg).clone(), xv.clone()));
            if cc.contains_sym(x)
                || !cc
                    .num()
                    .is_some_and(|n| n.is_exact() && !n.is_negative() && !n.is_zero())
            {
                return None;
            }
            c = Some(cc);
            d1 = Some(mul(co));
        }
        let (d0, d1, c) = (d0?, d1?, c?);
        let s = simplify(&neg(div(d0, d1.clone())));
        let sign = match s.num().and_then(|n| n.as_int()) {
            Some(1) if p >= 1 => Expr::one(),
            Some(-1) => pow(Expr::int(-1), kv.clone()),
            _ => return None,
        };
        let den = pow(mul2(c, add2(kv.clone(), Expr::one())), Expr::int(-(p + 1)));
        mul(vec![
            nc[p as usize].clone(),
            factorial(p),
            div(Expr::one(), d1),
            sign,
            den,
        ])
    } else {
        return None;
    };
    let r = crate::summation::rational_series(&simplify(&term), k, 0).ok()??;
    let q = quad().ok()?;
    let v = numeric::value(&r);
    (v.is_finite() && (v - q).abs() <= 1e-8 * (1.0 + q.abs())).then_some(r)
}

/// x^p (1-x)^q log(x)^j log(1-x)^k on [0, 1] (j + k >= 1). For p, q > -1 the integral is
/// the derivative d^j/da^j d^k/db^k of the Beta function gamma(a)*gamma(b)/gamma(a+b) at
/// a = p+1, b = q+1, which gives polygamma and zeta values. When a factor 1/x or 1/(1-x)
/// is only tamed by the log next to it (p or q = -1), log(1-x) = -sum x^n/n turns the
/// integral into a rational series instead (one log(1-x) with q = 0, or the mirror image).
fn beta_definite(fx: &Expr, x: &str, quad: &dyn Fn() -> R<f64>) -> Option<Expr> {
    use crate::expr::Func;
    let xv = Expr::sym(x);
    let one_minus = sub(Expr::one(), xv.clone());
    let (logx, log1x) = (
        func(Func::Log, xv.clone()),
        func(Func::Log, one_minus.clone()),
    );
    let factors = match fx {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    };
    let (mut p, mut q) = (Number::zero(), Number::zero());
    let (mut j, mut k) = (0i128, 0i128);
    let mut c = vec![];
    for f in factors {
        let (base, e) = f.base_exp();
        let en = e.num();
        if !f.contains_sym(x) {
            c.push(f);
        } else if base == logx {
            j += en.filter(|n| n.is_integer())?.as_int()?;
        } else if base == log1x {
            k += en.filter(|n| n.is_integer())?.as_int()?;
        } else if base == xv {
            p = p.add(en.filter(|n| n.is_exact())?);
        } else if base == one_minus {
            q = q.add(en.filter(|n| n.is_exact())?);
        } else {
            return None;
        }
    }
    if j < 0 || k < 0 || j + k == 0 || j + k > 8 {
        return None;
    }
    let above = |n: &Number, m: f64| n.to_f64() > m;
    let r = if above(&p, -1.0) && above(&q, -1.0) {
        let (sa, sb) = (Expr::sym("a__"), Expr::sym("b__"));
        let mut d = div(
            mul2(
                crate::special::apply("gamma", vec![sa.clone()]),
                crate::special::apply("gamma", vec![sb.clone()]),
            ),
            crate::special::apply("gamma", vec![add2(sa.clone(), sb.clone())]),
        );
        for _ in 0..j {
            d = calc::deriv(&d, "a__");
        }
        for _ in 0..k {
            d = calc::deriv(&d, "b__");
        }
        let at = |n: &Number| Expr::Num(n.add(Number::one()));
        simplify(&calc::subst(
            &calc::subst(&d, "a__", &at(&p)),
            "b__",
            &at(&q),
        ))
    } else {
        // the series route: one log(1-x) and no (1-x) power, or its mirror image under x -> 1-x
        let (p, j) = if k == 1 && q.is_zero() {
            (p, j)
        } else if j == 1 && p.is_zero() {
            (q, k)
        } else {
            return None;
        };
        if !above(&p, -2.0) {
            return None;
        }
        // -sum over n >= 1 of (1/n) * integral of x^(n+p) log(x)^j = (-1)^j j!/(n+p+1)^(j+1)
        let n = Expr::sym("n__");
        let fact = Expr::Num(Number::from_bigint(cas::range_product(1, j)));
        let sign = if j % 2 == 0 { -1 } else { 1 };
        let term = mul(vec![
            Expr::int(sign),
            fact,
            pow(n.clone(), Expr::int(-1)),
            pow(
                add2(n.clone(), Expr::Num(p.add(Number::one()))),
                Expr::int(-(j + 1)),
            ),
        ]);
        crate::summation::rational_series(&simplify(&term), "n__", 1).ok()??
    };
    let r = simplify(&mul2(mul(c), r));
    let qv = quad().ok()?;
    let v = numeric::value(&r);
    (v.is_finite() && (v - qv).abs() <= 1e-8 * (1.0 + qv.abs())).then_some(r)
}

/// sin, cos, tan of u + k*pi/2 (k whole) in terms of u alone, so that tan(pi/2 - s)
/// becomes 1/tan(s) and can be evaluated for tiny s without cancellation
pub(crate) fn reduce_pi_shift(e: &Expr) -> Expr {
    use crate::expr::{Const, Func};
    let e = e.map_children(&mut |c| reduce_pi_shift(c));
    let Expr::Func(f @ (Func::Sin | Func::Cos | Func::Tan), u) = &e else {
        return e;
    };
    let terms = match calc::expand(u) {
        Expr::Add(v) => v,
        o => vec![o],
    };
    let mut k: Option<i128> = None;
    let mut rest = vec![];
    for t in terms {
        let c = if t == Expr::Const(Const::Pi) {
            Some(Number::one())
        } else if let Expr::Mul(v) = &t {
            if v.len() == 2 && v[1] == Expr::Const(Const::Pi) {
                v[0].num()
            } else {
                None
            }
        } else {
            None
        };
        match c.and_then(|c| c.mul(Number::int(2)).as_int()) {
            Some(n) if k.is_none() => k = Some(n),
            _ => rest.push(t),
        }
    }
    let Some(k) = k else { return e };
    let r = add(rest);
    let m = k.rem_euclid(4);
    let (s, c) = (func(Func::Sin, r.clone()), func(Func::Cos, r.clone()));
    match f {
        Func::Sin => [s, c.clone(), neg(func(Func::Sin, r.clone())), neg(c)][m as usize].clone(),
        Func::Cos => [c, neg(s.clone()), neg(func(Func::Cos, r.clone())), s][m as usize].clone(),
        _ => {
            if m % 2 == 0 {
                func(Func::Tan, r)
            } else {
                neg(pow(func(Func::Tan, r), Expr::int(-1)))
            }
        }
    }
}

/// A numeric integral over [a, b] whose integrand blows up at an exact end such
/// as pi/2: in floating point x can't come closer to pi/2 than 1e-16, which loses
/// the last 1e-8 of an integrable singularity like sqrt(tan(x)). Each half is
/// integrated in the distance s from its end, with f(b - s) rewritten exactly.
fn end_singular_quad(fx: &Expr, x: &str, a: &Expr, b: &Expr, lo: f64, hi: f64) -> Option<R<f64>> {
    if !(lo.is_finite() && hi.is_finite()) || lo >= hi {
        return None;
    }
    let c = numeric::compile(fx, &[x]);
    let bad = |t: f64| {
        let v = numeric::run(&c, &[t]);
        !v.is_finite() || v.abs() > 1e6
    };
    let exact =
        |e: &Expr| !numeric::value(e).is_nan() && !matches!(e, Expr::Num(n) if !n.is_exact());
    let sing_a = exact(a) && !exact_end(a) && bad(lo);
    let sing_b = exact(b) && !exact_end(b) && bad(hi);
    if !sing_a && !sing_b {
        return None;
    }
    let s = Expr::sym("\u{1d460}");
    let half = (hi - lo) / 2.0;
    let piece = |end: &Expr, sign: i128| -> R<f64> {
        let g = reduce_pi_shift(&simplify(&calc::subst(
            fx,
            x,
            &add2(end.clone(), mul2(Expr::int(sign), s.clone())),
        )));
        cas::nintegrate(&g, "\u{1d460}", 0.0, half)
    };
    Some((|| Ok(piece(a, 1)? + piece(b, -1)?))())
}

/// an end that is a plain rational, where x itself is exact in floating point near 0
fn exact_end(e: &Expr) -> bool {
    e.is_zero()
}

/// the angle of an elliptic integral E(phi | 2) or F(phi | 2) inside an antiderivative
fn elliptic2(e: &Expr) -> Option<Expr> {
    if let Expr::Apply(n, a) = e {
        if (n == "elliptice" || n == "ellipticf")
            && a.len() == 2
            && a[1].num().is_some_and(|m| m.as_int() == Some(2))
        {
            return Some(a[0].clone());
        }
    }
    let mut found = None;
    e.map_children(&mut |c| {
        if found.is_none() {
            found = elliptic2(c);
        }
        c.clone()
    });
    found
}

/// the special functions an answer uses, for a note
fn special_names(e: &Expr) -> String {
    fn go(e: &Expr, out: &mut Vec<String>) {
        if let Expr::Apply(n, _) = e {
            if !out.contains(n) {
                out.push(n.clone());
            }
        }
        e.map_children(&mut |c| {
            go(c, out);
            c.clone()
        });
    }
    let mut v = vec![];
    go(e, &mut v);
    if v.is_empty() {
        "a special function".into()
    } else {
        v.join(", ")
    }
}
