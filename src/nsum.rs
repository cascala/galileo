//! The value of an infinite series to many digits, without adding up
//! millions of terms.
//!
//! The terms are looked at first (in floats) to pick a method:
//! - terms that shrink geometrically (1/2^k, 1/k!) are added until they vanish;
//! - alternating terms ((-1)^k/k^2) go through the Cohen–Villegas–Zagier
//!   acceleration, about 1.3 digits per term;
//! - slowly shrinking terms of one sign (1/(k^2 + 1)) give partial sums
//!   S(n) = S + c1/n + c2/n^2 + ..., and Richardson extrapolation of S(n)
//!   to n = infinity finds S.
//!
//! Each method is run twice with more terms, and a value is given only when
//! the two agree to the digits asked for.

use crate::expr::Expr;
use num_bigint::BigInt;
use num_rational::BigRational;
use num_traits::{One, Signed, Zero};

type R<T> = Result<T, String>;
type Q = BigRational;

/// working precision in bits for `digits` decimal digits plus `extra` guard digits
fn bits_for(digits: u32, extra: u32) -> u64 {
    ((digits + extra) as f64 * std::f64::consts::LOG2_10) as u64 + 64
}

struct Terms<'a> {
    f: &'a Expr,
    k: &'a str,
    a: i128,
    bits: u64,
    cache: Vec<Q>,
}

impl Terms<'_> {
    /// the term for k = a + j
    fn get(&mut self, j: usize) -> R<Q> {
        while self.cache.len() <= j {
            let n = self.a + self.cache.len() as i128;
            let t = crate::calc::subst(self.f, self.k, &Expr::int(n));
            let v = crate::prec::value_rat(&t, self.bits)
                .map_err(|e| format!("sum: the term at {} = {}: {}", self.k, n, e))?;
            self.cache.push(v);
        }
        Ok(self.cache[j].clone())
    }
}

#[derive(Debug, PartialEq)]
enum Kind {
    Geometric,
    Alternating,
    Slow,
}

/// how the terms behave, from floats far out in the series
fn kind(f: &Expr, k: &str, a: i128) -> R<Kind> {
    let code = crate::numeric::compile(f, &[k]);
    let t = |n: i128| crate::numeric::run(&code, &[n as f64]);
    let (n1, n2) = (a + 40, a + 200);
    let (u1, u2) = (t(n1), t(n2));
    if !u1.is_finite() || !u2.is_finite() {
        // terms too large or too small for floats: decide from the ratio of logs
        return Ok(Kind::Geometric);
    }
    if u2 == 0.0 {
        return Ok(Kind::Geometric);
    }
    let alt = |n: i128| t(n) * t(n + 1) < 0.0 && t(n + 1) * t(n + 2) < 0.0;
    if alt(n1) && alt(n2) {
        if u2.abs() >= u1.abs() {
            return Err("sum: the series diverges (its terms do not shrink)".into());
        }
        return Ok(Kind::Alternating);
    }
    if (t(n2 + 1) / u2).abs() < 0.95 && (t(n1 + 1) / u1).abs() < 0.97 {
        return Ok(Kind::Geometric);
    }
    // terms of one sign that shrink like a power of k: 1/k^p sums for p > 1
    let p = (u1.abs() / u2.abs()).ln() / ((n2 as f64) / (n1 as f64)).ln();
    if !(p > 1.05) {
        return Err(if u2.abs() >= u1.abs() {
            "sum: the series diverges (its terms do not shrink)".into()
        } else {
            "sum: the series diverges or converges too slowly (its terms shrink like 1/k or slower)"
                .into()
        });
    }
    Ok(Kind::Slow)
}

/// partial sums added term by term until the terms vanish at this precision
fn geometric(t: &mut Terms, digits: u32) -> R<Q> {
    let mut s = Q::zero();
    let tiny = Q::new(BigInt::one(), BigInt::one() << t.bits);
    let mut j = 0;
    let mut small = 0;
    loop {
        let u = t.get(j)?;
        s += &u;
        // a few vanishing terms in a row, in case of a term that is 0 by chance
        if u.abs() <= &tiny * s.abs().max(Q::one()) {
            small += 1;
            if small >= 3 {
                return Ok(s);
            }
        } else {
            small = 0;
        }
        j += 1;
        if j > 200_000 + 20 * digits as usize {
            return Err("sum: the series converges too slowly to find that many digits".into());
        }
    }
}

/// sum of (-1)^j b_j for j >= 0 with n terms (Cohen, Villegas, Zagier, Algorithm 1)
fn cvz(t: &mut Terms, n: usize) -> R<Q> {
    // b_j = (-1)^j t_j, so that sum t_j = sum (-1)^j b_j
    let sign0 = t.get(0)?.is_negative();
    // d = ((3 + sqrt 8)^n + (3 - sqrt 8)^n)/2, a whole number: Chebyshev T_n(3)
    let (mut d0, mut d1) = (BigInt::one(), BigInt::from(3));
    for _ in 1..n {
        let d2 = BigInt::from(6) * &d1 - &d0;
        d0 = d1;
        d1 = d2;
    }
    let d = Q::from_integer(if n == 0 { d0 } else { d1 });
    let mut b = Q::from_integer(BigInt::from(-1));
    let mut c = -d.clone();
    let mut s = Q::zero();
    let nn = n as i64;
    for j in 0..n {
        c = &b - &c;
        let mut tj = t.get(j)?;
        // b_j has the sign of the first term times (-1)^j taken out
        if (j % 2 == 1) != sign0 {
            tj = -tj;
        }
        s += &c * tj;
        let jj = j as i64;
        b = b * Q::new(
            BigInt::from((jj + nn) * (jj - nn)) * 2,
            BigInt::from((2 * jj + 1) * (jj + 1)),
        );
        // keep the rationals small: the precision is fixed anyway
        s = trim(&s, t.bits + 64);
    }
    let r = s / d;
    Ok(if sign0 { -r } else { r })
}

/// a rational rounded to a fixed point with `bits` bits after the point
fn trim(x: &Q, bits: u64) -> Q {
    let scale = BigInt::one() << bits;
    let v = (x * Q::from_integer(scale.clone())).round();
    Q::new(v.to_integer(), scale)
}

/// Richardson extrapolation of order m on partial sums S(n0), ..., S(n0 + m):
/// S(n) = L + c1/n + ... + cm/n^m makes n^m S(n) a polynomial of degree m in n
/// with leading coefficient L, so L = Δ^m[n^m S(n)]/m!
///
/// n counts from the first index a, so S(n) = L - (tail from k = a + n on):
/// in powers of 1/(a + n) when a >= 1
fn richardson(t: &mut Terms, m: usize) -> R<Q> {
    let n0 = m.max(4);
    let shift = (t.a - 1).max(0) as usize;
    let mut s = Q::zero();
    for j in 0..n0 {
        s += t.get(j)?;
    }
    let mut acc = Q::zero();
    let mut binom = BigInt::one(); // C(m, i)
    let mut fact = BigInt::one();
    for i in 1..=m {
        fact *= BigInt::from(i);
    }
    for i in 0..=m {
        if i > 0 {
            s += t.get(n0 + i - 1)?;
            binom = binom * BigInt::from(m - i + 1) / BigInt::from(i);
        }
        // S(n) is the sum of the first n terms
        let n = BigInt::from(n0 + i + shift);
        let w = &binom * num_traits::pow(n, m);
        let term = &s * Q::from_integer(w);
        if (m - i) % 2 == 0 {
            acc += term;
        } else {
            acc -= term;
        }
    }
    Ok(acc / Q::from_integer(fact))
}

/// do two values agree to `digits` significant digits (with a little room)?
fn agree(x: &Q, y: &Q, digits: u32) -> bool {
    let scale = x.abs().max(y.abs());
    if scale.is_zero() {
        return true;
    }
    let tol = Q::new(
        BigInt::one(),
        num_traits::pow(BigInt::from(10), digits as usize + 2),
    );
    (x - y).abs() <= scale * tol
}

/// sum of f for k = a, a + 1, ... to `digits` significant digits, as an exact rational
/// close to the value (round it to the digits)
pub fn nsum(f: &Expr, k: &str, a: i128, digits: u32) -> R<Q> {
    let kind = kind(f, k, a)?;
    match kind {
        Kind::Geometric => {
            let mut t = Terms {
                f,
                k,
                a,
                bits: bits_for(digits, 10),
                cache: vec![],
            };
            let s1 = geometric(&mut t, digits)?;
            let mut t2 = Terms {
                f,
                k,
                a,
                bits: bits_for(digits, 20),
                cache: vec![],
            };
            let s2 = geometric(&mut t2, digits)?;
            if agree(&s1, &s2, digits) {
                return Ok(s2);
            }
            Err("sum: the series does not settle to that many digits".into())
        }
        Kind::Alternating => {
            let mut t = Terms {
                f,
                k,
                a,
                bits: bits_for(digits, 10),
                cache: vec![],
            };
            let n = (digits as f64 * 1.31) as usize + 10;
            let s1 = cvz(&mut t, n)?;
            let s2 = cvz(&mut t, n + 12)?;
            if agree(&s1, &s2, digits) {
                return Ok(s2);
            }
            // terms that alternate but are not smooth enough for the acceleration
            Err("sum: this alternating series does not settle to that many digits".into())
        }
        Kind::Slow => {
            // order m loses about m digits to cancellation in the weights
            let mut m = 8usize;
            let mut prev: Option<Q> = None;
            let max_m = (3 * digits as usize).max(60).min(1200);
            while m <= max_m {
                // the weights C(m, i) N^m / m! add up to about 2^m N^m / m!
                let nmax = (m.max(4) + m) as f64 + (a - 1).max(0) as f64;
                let loss = m as f64 * (2.0 * nmax * std::f64::consts::E / m as f64).log10();
                let mut t = Terms {
                    f,
                    k,
                    a,
                    bits: bits_for(digits, 10 + loss.max(0.0) as u32),
                    cache: vec![],
                };
                let s = richardson(&mut t, m)?;
                if let Some(p) = &prev {
                    if agree(p, &s, digits) {
                        return Ok(s);
                    }
                }
                prev = Some(s);
                m = m * 3 / 2 + 2;
            }
            Err("sum: the series converges too slowly to find that many digits (its partial sums do not settle as a power series in 1/n)".into())
        }
    }
}

/// sum of f for k = a, ..., b with many terms, to `digits` digits: the series from a
/// minus the series from b + 1, when the series converges. None when it does not.
pub fn nsum_range(f: &Expr, k: &str, a: i128, b: i128, digits: u32) -> Option<Q> {
    let mut extra = 6;
    for _ in 0..3 {
        let from_a = nsum(f, k, a, digits + extra).ok()?;
        let from_b = nsum(f, k, b + 1, digits + extra).ok()?;
        let r = &from_a - &from_b;
        // digits lost when the two series are much larger than their difference
        let big = from_a.abs().max(from_b.abs());
        if r.is_zero() || big.is_zero() {
            return Some(r);
        }
        let ratio = num_traits::ToPrimitive::to_f64(&(big / r.abs())).unwrap_or(f64::INFINITY);
        let lost = if ratio.is_finite() {
            ratio.log10().max(0.0).ceil() as u32
        } else {
            10_000
        };
        if lost + 2 <= extra {
            return Some(r);
        }
        if lost > 10 * digits + 100 {
            return None;
        }
        extra = lost + 6;
    }
    None
}
