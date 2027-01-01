//! Exact linear relations in integer and fraction sequences.
//!
//! `recurrence` looks for polynomials p_0, ..., p_r with
//! p_r(n) a(n+r) + ... + p_0(n) a(n) = 0 in every place the given terms can
//! show it. The unknown coefficients solve a linear system with more equations
//! than unknowns; it is solved modulo 62-bit primes, put together with the Chinese
//! remainder theorem and rational reconstruction, and then checked exactly on
//! every equation. The generating functions of ogf.rs use the same solver.
//! So a relation that is returned holds for all the terms given;
//! that it goes on holding is what the surplus equations suggest, not a proof.

use crate::build::*;
use crate::expr::Expr;
use crate::num::Number;
use num_bigint::BigInt;
use num_integer::Integer;
use num_rational::BigRational;
use num_traits::{One, Signed, ToPrimitive, Zero};

/// equations beyond the unknowns that a relation must also satisfy
pub fn margin(unknowns: usize) -> usize {
    3.max(unknowns / 8)
}

/// more unknown coefficients than this are not tried
const MAX_UNKNOWNS: usize = 160;

fn mulm(a: u64, b: u64, p: u64) -> u64 {
    (a as u128 * b as u128 % p as u128) as u64
}

fn invm(a: u64, p: u64) -> u64 {
    let (mut r, mut b, mut e) = (1u64, a, p - 2);
    while e > 0 {
        if e & 1 == 1 {
            r = mulm(r, b, p);
        }
        b = mulm(b, b, p);
        e >>= 1;
    }
    r
}

/// primes going down from 2^62
struct Primes(u64);

impl Iterator for Primes {
    type Item = u64;
    fn next(&mut self) -> Option<u64> {
        loop {
            self.0 -= 2;
            if crate::numtheory::is_prime(&BigInt::from(self.0)) {
                return Some(self.0);
            }
        }
    }
}

fn primes() -> Primes {
    Primes((1 << 62) + 1)
}

fn reduce(rows: &[Vec<BigInt>], p: u64) -> Vec<Vec<u64>> {
    let bp = BigInt::from(p);
    rows.iter()
        .map(|r| {
            r.iter()
                .map(|v| v.mod_floor(&bp).to_u64().unwrap())
                .collect()
        })
        .collect()
}

/// The first dependent column of a matrix mod p, written in terms of the columns
/// before it: v with M v = 0 and a 1 in the last nonzero place. None: full rank.
fn null_mod(mut m: Vec<Vec<u64>>, p: u64) -> Option<Vec<u64>> {
    let cols = m.first()?.len();
    for c in 0..cols {
        let Some(piv) = (c..m.len()).find(|&i| m[i][c] != 0) else {
            // the columns before c are pivots of rows 0..c, already reduced
            let mut v = vec![0; cols];
            v[c] = 1;
            for i in 0..c {
                v[i] = (p - m[i][c]) % p;
            }
            return Some(v);
        };
        m.swap(c, piv);
        let inv = invm(m[c][c], p);
        for x in m[c][c..].iter_mut() {
            *x = mulm(*x, inv, p);
        }
        let pr = m[c].clone();
        for (i, row) in m.iter_mut().enumerate() {
            let f = row[c];
            if i != c && f != 0 {
                let f = p - f;
                for (x, y) in row[c..].iter_mut().zip(&pr[c..]) {
                    *x = ((*x as u128 + f as u128 * *y as u128) % p as u128) as u64;
                }
            }
        }
    }
    None
}

/// num/den = a mod m with both below sqrt(m/2)
fn reconstruct(a: &BigInt, m: &BigInt) -> Option<BigRational> {
    let bound = (m / 2u32).sqrt();
    let (mut r0, mut r1) = (m.clone(), a.mod_floor(m));
    let (mut s0, mut s1) = (BigInt::zero(), BigInt::one());
    while r1 > bound {
        let q = &r0 / &r1;
        let r2 = &r0 - &q * &r1;
        let s2 = &s0 - &q * &s1;
        (r0, r1, s0, s1) = (r1, r2, s1, s2);
    }
    (!s1.is_zero() && s1.abs() <= bound).then(|| BigRational::new(r1, s1))
}

/// A vector of integers without a common factor that every row is orthogonal to, and
/// how many rows confirm it beyond those that fix it; None if those are too few
pub fn null_vector(rows: &[Vec<BigInt>]) -> Option<(Vec<BigInt>, usize)> {
    let holds = |v: &[BigInt]| {
        rows.iter().all(|r| {
            r.iter()
                .zip(v)
                .map(|(a, b)| a * b)
                .sum::<BigInt>()
                .is_zero()
        })
    };
    let (mut acc, mut modulus): (Vec<BigInt>, BigInt) = (vec![], BigInt::one());
    let mut last = 0;
    for (k, p) in primes().take(200).enumerate() {
        let v = null_mod(reduce(rows, p), p)?;
        let pos = v.iter().rposition(|x| *x != 0)?;
        if k == 0 || pos > last {
            // a dependency that appeared only mod the earlier primes: start again
            last = pos;
            acc = v.iter().map(|x| BigInt::from(*x)).collect();
            modulus = BigInt::from(p);
        } else if pos < last {
            continue;
        } else {
            let inv = invm((&modulus % p).to_u64().unwrap(), p);
            for (a, x) in acc.iter_mut().zip(&v) {
                let am = (&*a % p).to_u64().unwrap();
                *a += &modulus * mulm((x + p - am) % p, inv, p);
            }
            modulus *= p;
        }
        let Some(q) = acc
            .iter()
            .map(|a| reconstruct(a, &modulus))
            .collect::<Option<Vec<_>>>()
        else {
            continue;
        };
        let den = q.iter().fold(BigInt::one(), |l, x| {
            if x.is_zero() { l } else { l.lcm(x.denom()) }
        });
        let mut w: Vec<BigInt> = q.iter().map(|x| x.numer() * (&den / x.denom())).collect();
        let g = w.iter().fold(BigInt::zero(), |g, x| g.gcd(x));
        for x in w.iter_mut() {
            *x /= &g;
        }
        if holds(&w) {
            let used: Vec<usize> = (0..w.len()).filter(|&j| !w[j].is_zero()).collect();
            let tested = rows
                .iter()
                .filter(|r| used.iter().any(|&j| !r[j].is_zero()))
                .count();
            let spare = (tested + 1).checked_sub(w.len())?;
            return (spare >= margin(w.len())).then_some((w, spare));
        }
    }
    None
}

/// A linear recurrence with polynomial coefficients
#[derive(Clone, Debug, PartialEq)]
pub struct Recurrence {
    /// coeffs[i][j] is the coefficient of n^j a(n + i); the last one is not zero
    pub coeffs: Vec<Vec<BigInt>>,
    /// places where the terms confirm it beyond the coefficients it needed
    pub spare: usize,
}

impl Recurrence {
    pub fn order(&self) -> usize {
        self.coeffs.len() - 1
    }

    pub fn constant(&self) -> bool {
        self.coeffs.iter().all(|p| p.len() <= 1)
    }

    /// p_r(n) a(n+r) == -p_0(n) a(n) - ... - p_(r-1)(n) a(n+r-1)
    pub fn equation(&self, a: &str, n: &str) -> Expr {
        let term = |i: usize, flip: bool| {
            let nv = Expr::sym(n);
            let p = add(self.coeffs[i]
                .iter()
                .enumerate()
                .map(|(j, c)| {
                    let c = if flip { -c } else { c.clone() };
                    mul2(
                        Expr::Num(Number::from_bigint(c)),
                        pow(nv.clone(), Expr::int(j as i128)),
                    )
                })
                .collect());
            let p = crate::factor_cmd::factor_poly(&p).unwrap_or(p);
            mul2(
                p,
                Expr::Apply(a.into(), vec![add2(nv, Expr::int(i as i128))]),
            )
        };
        let r = self.order();
        Expr::Apply(
            "==".into(),
            vec![
                term(r, false),
                add((0..r).rev().map(|i| term(i, true)).collect()),
            ],
        )
    }
}

/// the equations sum c_ij n^j a(n+i) = 0, one row per place, in whole numbers
fn equations(a: &[BigInt], n0: i128, r: usize, d: usize) -> Vec<Vec<BigInt>> {
    (0..a.len() - r)
        .map(|m| {
            let n = BigInt::from(n0 + m as i128);
            let mut row = Vec::with_capacity((r + 1) * (d + 1));
            for v in &a[m..=m + r] {
                let mut t = v.clone();
                for _ in 0..=d {
                    row.push(t.clone());
                    t *= &n;
                }
            }
            row
        })
        .collect()
}

/// The relation of lowest order r, and then lowest degree d, among the rows that
/// `rows(r, d)` builds with (r+1)(d+1) unknowns each: (r, coefficients, spare).
/// `blind(r, d, v)` counts the rows where the relation v leaves its newest term
/// free (its coefficient polynomial vanishes there): those rows confirm nothing,
/// or a relation could learn the exceptions of a sequence as roots of its
/// coefficients, p(n) a(n+1) == p(n) a(n)/2 with p zero where the rule breaks.
pub fn lowest(
    terms: usize,
    gap: usize,
    rows: impl Fn(usize, usize) -> Vec<Vec<BigInt>>,
    blind: impl Fn(usize, usize, &[BigInt]) -> usize,
) -> Option<(usize, Vec<BigInt>, usize)> {
    let p = primes().next()?;
    for r in 1..terms {
        let have = informative(&rows(r, 0)) + 1;
        let enough = |d: usize| {
            let u = (r + 1) * (d + 1);
            u <= MAX_UNKNOWNS && have >= u + margin(u)
        };
        let Some(dmax) = (0..=MAX_UNKNOWNS).take_while(|&d| enough(d)).last() else {
            break;
        };
        let related = |d: usize| null_mod(reduce(&rows(r, d), p), p).is_some();
        if !related(dmax) {
            continue;
        }
        for d in 0..=dmax {
            if !related(d) {
                continue;
            }
            let Some((v, spare)) = null_vector(&rows(r, d)) else {
                continue;
            };
            // without its first or last part it is a relation of lower order that
            // fewer places confirm
            let part = |i: usize| {
                v[i * (d + 1)..(i + 1) * (d + 1)]
                    .iter()
                    .all(|c| c.is_zero())
            };
            if part(r) || gap > 0 && part(0) {
                continue;
            }
            let Some(spare) = spare
                .checked_sub(blind(r, d, &v))
                .filter(|&s| s >= margin(v.len()))
            else {
                continue;
            };
            return Some((r, v, spare));
        }
    }
    None
}

/// c_0 + c_1 n + c_2 n^2 + ...
pub fn poly_at(c: &[BigInt], n: &BigInt) -> BigInt {
    c.iter().rev().fold(BigInt::zero(), |acc, x| acc * n + x)
}

fn informative(rows: &[Vec<BigInt>]) -> usize {
    rows.iter()
        .filter(|r| r.iter().any(|x| !x.is_zero()))
        .count()
}

/// The recurrence of lowest order (and then lowest degree) that all the terms
/// a(n0), a(n0+1), ... obey, with equations to spare; None if there is none
pub fn recurrence(terms: &[BigRational], n0: i128) -> Option<Recurrence> {
    // a common factor of the whole sequence does not change the relation
    let den = terms.iter().fold(BigInt::one(), |l, x| l.lcm(x.denom()));
    let a: Vec<BigInt> = terms
        .iter()
        .map(|x| x.numer() * (&den / x.denom()))
        .collect();
    // the place n fixes a(n+r) only where p_r(n) is not 0
    let blind = |r: usize, d: usize, v: &[BigInt]| {
        let lead = &v[r * (d + 1)..];
        (0..a.len() - r)
            .filter(|&m| poly_at(lead, &BigInt::from(n0 + m as i128)).is_zero())
            .count()
    };
    let (r, v, spare) = lowest(a.len(), 1, |r, d| equations(&a, n0, r, d), blind)?;
    let mut coeffs: Vec<Vec<BigInt>> = v
        .chunks(v.len() / (r + 1))
        .map(|c| {
            let k = c.iter().rposition(|x| !x.is_zero()).map_or(0, |k| k + 1);
            c[..k].to_vec()
        })
        .collect();
    if coeffs[r].last()?.is_negative() {
        for c in coeffs.iter_mut().flatten() {
            *c = -&*c;
        }
    }
    Some(Recurrence { coeffs, spare })
}
