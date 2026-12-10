//! Matrices whose entries are polynomials over a finite ring, such as
//! zmod(7, [x, 1; 2, x^2]). Arithmetic, powers, det, charpoly, trace and inv
//! (when the determinant is a unit) work without dividing, by Berkowitz's
//! algorithm; subs, d and lift work entry by entry.

use crate::expr::Expr;
use crate::ffield::{self as ff, Ring};
use crate::parser::Op;
use crate::rpoly::{self as rp, RPoly};
use num_bigint::BigInt;
use num_traits::{One, Signed, Zero};
use std::rc::Rc;

pub type R<T> = Result<T, String>;
pub type PM = Vec<Vec<RPoly>>;

/// Some(ring) when an entry is a polynomial over a ring (and every other
/// entry is an element of that ring or an exact number)
pub fn ring_of(m: &[Vec<Expr>]) -> R<Option<Rc<Ring>>> {
    let Some(p) = m.iter().flatten().find_map(rp::as_poly) else {
        return Ok(None);
    };
    let r = p.ring.clone();
    for e in m.iter().flatten() {
        if let Some(o) = rp::ring_of(e) {
            if o != r {
                return Err(format!(
                    "a matrix can't mix entries of {} and {}",
                    r.name(),
                    o.name()
                ));
            }
        } else if !e.num().is_some_and(|n| n.is_exact()) {
            return Err(format!(
                "a matrix over {} can only hold its elements, polynomials over it and whole numbers, not {}",
                r.name(),
                crate::print::show(e)
            ));
        }
    }
    Ok(Some(r))
}

pub fn ring_of_expr(e: &Expr) -> R<Option<Rc<Ring>>> {
    match e {
        Expr::Matrix(m) => ring_of(m),
        _ => Ok(None),
    }
}

pub fn lift(m: &[Vec<Expr>], r: &Rc<Ring>) -> R<PM> {
    m.iter()
        .map(|row| row.iter().map(|e| rp::to_poly(r, e, false)).collect())
        .collect()
}

pub fn expr(m: &PM) -> Expr {
    Expr::Matrix(
        m.iter()
            .map(|r| r.iter().map(|x| rp::value(x.clone())).collect())
            .collect(),
    )
}

fn dims(m: &PM) -> (usize, usize) {
    (m.len(), m.first().map_or(0, |r| r.len()))
}

fn one(r: &Rc<Ring>) -> RPoly {
    RPoly::constant(r.int(BigInt::one()))
}

fn identity(r: &Rc<Ring>, n: usize) -> PM {
    (0..n)
        .map(|i| {
            (0..n)
                .map(|j| if i == j { one(r) } else { RPoly::zero(r) })
                .collect()
        })
        .collect()
}

fn square(a: &PM, what: &str) -> R<usize> {
    let (n, m) = dims(a);
    if n != m || n == 0 {
        return Err(format!("{} needs a square matrix", what));
    }
    Ok(n)
}

pub fn mul(a: &PM, b: &PM, r: &Rc<Ring>) -> R<PM> {
    let ((n, k), (k2, m)) = (dims(a), dims(b));
    if k != k2 {
        return Err(format!(
            "matrix product: {}x{} times {}x{} (the inner sizes differ)",
            n, k, k2, m
        ));
    }
    let mut out = vec![vec![RPoly::zero(r); m]; n];
    for i in 0..n {
        for j in 0..m {
            let mut s = RPoly::zero(r);
            for t in 0..k {
                s = s.add(&a[i][t].mul(&b[t][j])?)?;
            }
            out[i][j] = s;
        }
    }
    Ok(out)
}

fn zip(a: &PM, b: &PM, f: impl Fn(&RPoly, &RPoly) -> R<RPoly>) -> R<PM> {
    if dims(a) != dims(b) {
        return Err(format!(
            "the sizes differ ({}x{} and {}x{})",
            dims(a).0,
            dims(a).1,
            dims(b).0,
            dims(b).1
        ));
    }
    a.iter()
        .zip(b)
        .map(|(x, y)| x.iter().zip(y).map(|(p, q)| f(p, q)).collect())
        .collect()
}

fn map(a: &PM, f: impl Fn(&RPoly) -> R<RPoly>) -> R<PM> {
    a.iter().map(|r| r.iter().map(&f).collect()).collect()
}

/// Coefficients of det(t I - A), highest first (Berkowitz, no division)
fn berkowitz(a: &PM, r: &Rc<Ring>) -> R<Vec<RPoly>> {
    let n = square(a, "det")?;
    let mut v = vec![one(r)];
    for k in 1..=n {
        let s: PM = (0..k - 1).map(|i| a[i][..k - 1].to_vec()).collect();
        let row: Vec<RPoly> = a[k - 1][..k - 1].to_vec();
        let mut col: Vec<RPoly> = (0..k - 1).map(|i| a[i][k - 1].clone()).collect();
        let mut t = vec![one(r), a[k - 1][k - 1].neg()];
        for _ in 0..k - 1 {
            let mut d = RPoly::zero(r);
            for (x, y) in row.iter().zip(&col) {
                d = d.add(&x.mul(y)?)?;
            }
            t.push(d.neg());
            col = (0..k - 1)
                .map(|i| {
                    let mut s2 = RPoly::zero(r);
                    for j in 0..k - 1 {
                        s2 = s2.add(&s[i][j].mul(&col[j])?)?;
                    }
                    Ok(s2)
                })
                .collect::<R<Vec<_>>>()?;
        }
        let mut w = vec![RPoly::zero(r); k + 1];
        for (i, wi) in w.iter_mut().enumerate() {
            for (j, vj) in v.iter().enumerate().take(i + 1) {
                if i - j < t.len() {
                    *wi = wi.add(&t[i - j].mul(vj)?)?;
                }
            }
        }
        v = w;
    }
    Ok(v)
}

pub fn det(a: &PM, r: &Rc<Ring>) -> R<RPoly> {
    let n = square(a, "det")?;
    let v = berkowitz(a, r)?;
    Ok(if n % 2 == 0 { v[n].clone() } else { v[n].neg() })
}

/// det(A - t I) as a polynomial in t
pub fn charpoly(a: &PM, r: &Rc<Ring>, t: &str) -> R<RPoly> {
    let n = square(a, "charpoly")?;
    let tv = RPoly::var(r, t);
    let mut b = a.clone();
    for (i, row) in b.iter_mut().enumerate().take(n) {
        row[i] = row[i].sub(&tv)?;
    }
    det(&b, r)
}

pub fn trace(a: &PM, r: &Rc<Ring>) -> R<RPoly> {
    let n = square(a, "trace")?;
    (0..n).try_fold(RPoly::zero(r), |acc, i| acc.add(&a[i][i]))
}

/// The inverse when the determinant is a unit, by Cayley–Hamilton:
/// A^-1 = -(A^(n-1) + c1 A^(n-2) + ... + c(n-1) I) / cn
pub fn inverse(a: &PM, r: &Rc<Ring>) -> R<PM> {
    let n = square(a, "inv")?;
    let v = berkowitz(a, r)?;
    let d = if n % 2 == 0 { v[n].clone() } else { v[n].neg() };
    let unit = d.as_const().filter(|c| c.is_unit());
    let Some(_) = unit else {
        return Err(format!(
            "the matrix has no inverse: its determinant {} is not a unit of {}; a matrix of polynomials is invertible only when its determinant is a nonzero constant with an inverse",
            d.text(),
            r.name()
        ));
    };
    let cn_inv = v[n].as_const().unwrap().inv()?;
    // Horner: B = A^(n-1) + c1 A^(n-2) + ... + c(n-1) I
    let mut b = identity(r, n);
    for vk in v.iter().take(n).skip(1) {
        b = mul(&b, a, r)?;
        for (i, row) in b.iter_mut().enumerate() {
            row[i] = row[i].add(vk)?;
        }
    }
    map(&b, |p| Ok(p.scale(&cn_inv).neg()))
}

pub fn pow(a: &PM, e: &BigInt, r: &Rc<Ring>) -> R<PM> {
    let n = square(a, "a matrix power")?;
    let (mut base, mut e) = if e.is_negative() {
        (inverse(a, r)?, -e)
    } else {
        (a.clone(), e.clone())
    };
    let mut acc = identity(r, n);
    while !e.is_zero() {
        if e.bit(0) {
            acc = mul(&acc, &base, r)?;
        }
        e >>= 1;
        if !e.is_zero() {
            base = mul(&base, &base, r)?;
        }
    }
    Ok(acc)
}

/// Arithmetic when a side is a matrix of polynomials over r
pub fn arith(op: Op, a: &Expr, b: &Expr, r: &Rc<Ring>) -> R<Expr> {
    let side = |e: &Expr| -> R<Result<PM, RPoly>> {
        match e {
            Expr::Matrix(m) => Ok(Ok(lift(m, r)?)),
            _ => Ok(Err(rp::to_poly(r, e, false)?)),
        }
    };
    let (x, y) = (side(a)?, side(b)?);
    let out = match (op, x, y) {
        (Op::Add, Ok(p), Ok(q)) => zip(&p, &q, |s, t| s.add(t))?,
        (Op::Sub, Ok(p), Ok(q)) => zip(&p, &q, |s, t| s.sub(t))?,
        (Op::Mul, Ok(p), Ok(q)) => mul(&p, &q, r)?,
        (Op::EMul, Ok(p), Ok(q)) => zip(&p, &q, |s, t| s.mul(t))?,
        (Op::Mul | Op::EMul, Ok(p), Err(c)) | (Op::Mul | Op::EMul, Err(c), Ok(p)) => {
            map(&p, |s| s.mul(&c))?
        }
        (Op::Div | Op::EDiv, Ok(p), Err(c)) => map(&p, |s| s.div(&c))?,
        (Op::Pow, Ok(p), Err(_)) => pow(&p, &rp::exponent(b)?, r)?,
        (Op::Add | Op::Sub, _, _) => return Err(
            "a matrix and a single value can't be added; multiply the value by an identity matrix"
                .into(),
        ),
        _ => {
            return Err(
                "this operation is not available for matrices of polynomials over a ring".into(),
            );
        }
    };
    Ok(expr(&out))
}

/// The entries written as integer polynomials, for printing as zmod(n, [..])
pub fn lift_entry(e: &Expr) -> Option<Expr> {
    ff::as_elem(e)
        .map(|x| x.lift())
        .or_else(|| rp::as_poly(e).map(|p| p.lift()))
}
