//! ogf(s, x): the ordinary generating function sum a(n) x^n of a list of exact terms;
//! ogf(A, [x y]) and ogf(T, [x y z]) for arrays, sum a(n, k) x^n y^k.
//!
//! Tried in this order, each by solving exactly for the coefficients of a relation
//! that every known power of the variables confirms (holonomic.rs):
//!   Q F = P                       a rational function,
//!   A F^2 + B F + C = 0           solved for F with a square root,
//!   a(n+1)/a(n) rational          a hypergeometric function (one variable),
//!   a polynomial of degree 3 or 4 in F,
//!   a linear differential equation with polynomial coefficients (one variable).

use crate::build::*;
use crate::calc;
use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::holonomic::{self, Recurrence, margin};
use crate::num::Number;
use crate::numeric;
use crate::parser::Node;
use num_bigint::BigInt;
use num_integer::Integer;
use num_rational::BigRational;
use num_traits::{One, Signed, ToPrimitive, Zero};

const USAGE: &str = "usage: ogf(s, x) for a list of terms s = [a(0) a(1) a(2) ...]; ogf(A, [x y]) for a matrix with a(n, k) in row n+1, column k+1; ogf({A0, A1, ...}, [x y z]) for a list of such matrices";

/// more terms than this are not used
const MAX_TERMS: usize = 3000;

/// unknown coefficients tried in one relation
const MAX_UNKNOWNS: usize = 64;

/// A box of coefficients: v[i] belongs to the powers `at(i)` of the variables
#[derive(Clone)]
struct Series {
    dims: Vec<usize>,
    v: Vec<BigInt>,
}

/// all index tuples of a box, the last index running fastest
fn boxed(dims: &[usize]) -> Vec<Vec<usize>> {
    dims.iter().fold(vec![vec![]], |acc, &d| {
        acc.iter()
            .flat_map(|p| {
                (0..d).map(move |i| {
                    let mut q = p.clone();
                    q.push(i);
                    q
                })
            })
            .collect()
    })
}

impl Series {
    fn pos(&self, at: &[usize]) -> usize {
        at.iter().zip(&self.dims).fold(0, |p, (i, d)| p * d + i)
    }

    /// the coefficient at `at` of x^shift times the series
    fn shifted(&self, at: &[usize], shift: &[usize]) -> BigInt {
        if at.iter().zip(shift).any(|(a, s)| a < s) {
            return BigInt::zero();
        }
        let i: Vec<usize> = at.iter().zip(shift).map(|(a, s)| a - s).collect();
        self.v[self.pos(&i)].clone()
    }

    /// the product, as far as the box shows it
    fn times(&self, o: &Series) -> Series {
        let all = boxed(&self.dims);
        let mut v = vec![BigInt::zero(); self.v.len()];
        for (i, a) in all
            .iter()
            .enumerate()
            .filter(|(i, _)| !self.v[*i].is_zero())
        {
            for (j, b) in all.iter().enumerate().filter(|(j, _)| !o.v[*j].is_zero()) {
                let s: Vec<usize> = a.iter().zip(b).map(|(x, y)| x + y).collect();
                if s.iter().zip(&self.dims).all(|(x, d)| x < d) {
                    v[self.pos(&s)] += &self.v[i] * &o.v[j];
                }
            }
        }
        Series {
            dims: self.dims.clone(),
            v,
        }
    }
}

/// a polynomial as a list of (powers, coefficient)
type Poly = Vec<(Vec<usize>, BigInt)>;

fn whole(c: &BigInt) -> Expr {
    Expr::Num(Number::from_bigint(c.clone()))
}

fn poly_expr(p: &Poly, vars: &[Expr]) -> Expr {
    add(p
        .iter()
        .map(|(e, c)| {
            let mut f = vec![whole(c)];
            f.extend(
                vars.iter()
                    .zip(e)
                    .map(|(x, k)| pow(x.clone(), Expr::int(*k as i128))),
            );
            mul(f)
        })
        .collect())
}

/// constant and factors
fn factors(p: &Poly, vars: &[Expr]) -> (Number, Vec<(Expr, u32)>) {
    let e = poly_expr(p, vars);
    crate::factor_cmd::factor_parts(&e).unwrap_or_else(|| match e {
        Expr::Num(n) => (n, vec![]),
        e => (Number::one(), vec![(e, 1)]),
    })
}

/// constant and factors, each factor with a positive value at 0 where it has one:
/// 1 - x - x^2 rather than x^2 + x - 1
fn from_one(p: &Poly, vars: &[Expr]) -> (Number, Vec<(Expr, u32)>) {
    let (mut k, fs) = factors(p, vars);
    let fs = fs
        .into_iter()
        .map(|(f, m)| {
            let at0 = vars.iter().fold(f.clone(), |f, x| {
                calc::subst(&f, &crate::print::show(x), &Expr::zero())
            });
            if at0.num().is_some_and(|n| n.is_negative()) {
                if m % 2 == 1 {
                    k = k.neg();
                }
                (calc::expand(&neg(f)), m)
            } else {
                (f, m)
            }
        })
        .collect();
    (k, fs)
}

fn product(k: Number, fs: &[(Expr, u32)]) -> Expr {
    let mut v = vec![Expr::Num(k)];
    v.extend(
        fs.iter()
            .map(|(f, m)| pow(f.clone(), Expr::int(*m as i128))),
    );
    mul(v)
}

/// P/Q with common factors cancelled
fn quotient(p: &Poly, q: &Poly, vars: &[Expr]) -> Expr {
    let ((kp, mut fp), (kq, mut fq)) = (from_one(p, vars), from_one(q, vars));
    for (f, m) in fp.iter_mut() {
        if let Some((_, k)) = fq.iter_mut().find(|(g, _)| g == f) {
            let c = (*m).min(*k);
            *m -= c;
            *k -= c;
        }
    }
    let k = kp.div(&kq).unwrap_or(kp);
    div(product(k, &fp), product(Number::one(), &fq))
}

/// sum over k of polys[k] F^k = 0, confirmed by `spare` coefficients too many
struct Relation {
    polys: Vec<Poly>,
    spare: usize,
}

/// The smallest relation of degree `deg` in F with polynomial coefficients
fn relation(powers: &[Series]) -> Option<Relation> {
    let dims = &powers[0].dims;
    let all = boxed(dims);
    let limit: Vec<usize> = dims.iter().map(|d| usize::div_ceil(*d, 2)).collect();
    let mut shapes = boxed(&limit);
    let size = |s: &Vec<usize>| s.iter().map(|d| d + 1).product::<usize>();
    shapes.retain(|s| size(s) * powers.len() <= MAX_UNKNOWNS);
    shapes.sort_by_key(|s| (size(s), s.iter().max().copied()));
    for s in shapes {
        let mons = boxed(&s.iter().map(|d| d + 1).collect::<Vec<_>>());
        let u = mons.len() * powers.len();
        // the degree of the free term: up to 2 more than the others, if enough is left to
        // test, or 1 less
        for extra in (-1..=2).rev() {
            let inside = |at: &Vec<usize>| {
                at.iter()
                    .zip(&s)
                    .all(|(a, d)| *a as i64 <= *d as i64 + extra)
            };
            let rows: Vec<Vec<BigInt>> = all
                .iter()
                .filter(|at| !inside(at))
                .map(|at| {
                    powers
                        .iter()
                        .flat_map(|f| mons.iter().map(|m| f.shifted(at, m)))
                        .collect()
                })
                .collect();
            if rows.len() + 1 < u + margin(u) {
                continue;
            }
            let Some((v, spare)) = holonomic::null_vector(&rows) else {
                break; // fewer unknowns in the free term cannot help
            };
            let mut polys: Vec<Poly> = v
                .chunks(mons.len())
                .map(|c| {
                    mons.iter()
                        .cloned()
                        .zip(c.iter().cloned())
                        .filter(|(_, c)| !c.is_zero())
                        .collect()
                })
                .collect();
            let free: Poly = all
                .iter()
                .filter(|at| inside(at))
                .map(|at| {
                    let c: BigInt = polys
                        .iter()
                        .zip(powers)
                        .flat_map(|(p, f)| p.iter().map(|(m, c)| c * f.shifted(at, m)))
                        .sum();
                    (at.clone(), -c)
                })
                .filter(|(_, c)| !c.is_zero())
                .collect();
            polys.insert(0, free);
            // (F - 1)^4 = 0 "holds" for 1 + 2 x^3 + ... in too short a box: a change of F
            // must show, so the derivative of the relation at F decides what was tested
            let blind = all
                .iter()
                .filter(|at| {
                    let mut c = BigInt::zero();
                    for (k, p) in polys.iter().enumerate().skip(1) {
                        for (m, q) in p {
                            if k == 1 {
                                if m == *at {
                                    c += q;
                                }
                            } else {
                                c += BigInt::from(k) * q * powers[k - 2].shifted(at, m);
                            }
                        }
                    }
                    !c.is_zero()
                })
                .map(|at| at.iter().sum::<usize>())
                .min();
            let Some(spare) = blind.and_then(|b| spare.checked_sub(b)) else {
                break;
            };
            if spare < margin(u) {
                break;
            }
            if polys.last().is_some_and(|p| !p.is_empty()) {
                return Some(Relation { polys, spare });
            }
        }
    }
    None
}

/// k = s^2 e with e free of small squares
fn split_square(k: &BigInt) -> (BigInt, BigInt) {
    let (mut s, mut e) = (BigInt::one(), k.clone());
    for p in 2..1000u32 {
        let q = BigInt::from(p * p);
        while !e.is_zero() && e.is_multiple_of(&q) {
            e /= &q;
            s *= p;
        }
    }
    let r = e.abs().sqrt();
    if !e.is_negative() && &r * &r == e {
        (s * r, BigInt::one())
    } else {
        (s, e)
    }
}

/// F from C + B F + A F^2 = 0, on the branch the series follows
fn quadratic(r: &Relation, g: &Series, vars: &[Expr], names: &[String]) -> Option<Expr> {
    let e: Vec<Expr> = r.polys.iter().map(|p| poly_expr(p, vars)).collect();
    let (c, b, a) = (&e[0], &e[1], &e[2]);
    let disc = calc::expand(&sub(
        pow(b.clone(), Expr::int(2)),
        mul(vec![Expr::int(4), a.clone(), c.clone()]),
    ));
    let (k, fs) = crate::factor_cmd::factor_parts(&disc)
        .or_else(|| disc.num().map(|n| (n.clone(), vec![])))?;
    let (s, k) = split_square(&k.as_bigint()?);
    let mut outside = vec![whole(&s)];
    let mut inside = vec![whole(&k)];
    for (f, m) in &fs {
        outside.push(pow(f.clone(), Expr::int((*m / 2) as i128)));
        if m % 2 == 1 {
            inside.push(f.clone());
        }
    }
    let root = mul2(mul(outside), sqrt(calc::expand(&mul(inside))));
    // small steps, so that the known terms give the sum to many digits
    let all = boxed(&g.dims);
    let growth = all
        .iter()
        .zip(&g.v)
        .filter(|(at, _)| at.iter().sum::<usize>() > 0)
        .map(|(at, c)| {
            let c = c.abs().to_f64().unwrap_or(f64::MAX).max(1.0);
            c.powf(1.0 / at.iter().sum::<usize>() as f64)
        })
        .fold(1.0, f64::max);
    [1, -1]
        .into_iter()
        .map(|sign| {
            div(
                sub(mul2(Expr::int(sign), root.clone()), b.clone()),
                mul2(Expr::int(2), a.clone()),
            )
        })
        .find(|cand| {
            [0.03, -0.03].iter().all(|t| {
                // different steps for the variables, so that no factor x - y vanishes
                let at: Vec<f64> = (0..vars.len())
                    .map(|i| t / growth * (1.0 - 0.27 * i as f64))
                    .collect();
                let nm: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
                let got = numeric::run(&numeric::compile(cand, &nm), &at);
                let want: f64 = all
                    .iter()
                    .zip(&g.v)
                    .map(|(e, c)| {
                        let p: f64 = e.iter().zip(&at).map(|(k, x)| x.powi(*k as i32)).product();
                        c.to_f64().unwrap_or(0.0) * p
                    })
                    .sum();
                (got - want).abs() <= 1e-6 * want.abs().max(1e-3)
            })
        })
        .map(|f| calc::simplify(&f))
}

/// the numbers r with p = c * product (n + r), if they are all fractions
fn shifts_of(p: &[BigInt]) -> Option<(BigInt, Vec<BigRational>)> {
    let (mut lead, fs) = crate::algfactor::factor_zpoly(p)?;
    let mut out = vec![];
    for (f, m) in fs {
        let [c, l] = f.as_slice() else { return None };
        for _ in 0..m {
            lead *= l;
            out.push(BigRational::new(c.clone(), l.clone()));
        }
    }
    Some((lead, out))
}

/// a(0) sum of products of (n + a_i)/(n + b_j) z x: a power, exp or a
/// hypergeometric function with at most two upper and one lower parameter
fn hypergeometric(r: &Recurrence, a0: &Expr, x: &Expr) -> Option<Expr> {
    if r.order() != 1 {
        return None;
    }
    let (k0, mut up) = shifts_of(&r.coeffs[0])?;
    let (k1, mut low) = shifts_of(&r.coeffs[1])?;
    let one = BigRational::one();
    match low.iter().position(|b| *b == one) {
        Some(i) => {
            low.remove(i);
        }
        None => up.push(one),
    }
    let q = |v: &BigRational| Expr::Num(Number::from_big(v.clone()));
    let z = mul2(q(&-BigRational::new(k0, k1)), x.clone());
    up.sort();
    let f = match (up.as_slice(), low.as_slice()) {
        ([], []) => exp(z),
        ([a], []) => pow(sub(Expr::one(), z), q(&-a)),
        ([], [b]) => crate::special::apply("hyp0f1", vec![q(b), z]),
        ([a], [b]) => crate::special::apply("hyp1f1", vec![q(a), q(b), z]),
        ([a, b], [c]) => {
            let half = BigRational::new(1.into(), 2.into());
            if *a == half && *b == half && c.is_one() {
                mul(vec![
                    Expr::int(2),
                    pow(pi(), Expr::int(-1)),
                    crate::special::apply("elliptick", vec![z]),
                ])
            } else {
                crate::special::apply("hyp2f1", vec![q(a), q(b), q(c), z])
            }
        }
        _ => return None,
    };
    Some(mul2(a0.clone(), f))
}

/// sum of q_k(x) d^k F/dx^k = 0 of lowest order and then lowest degree, as the
/// polynomials q_k, with the number of spare confirmations
fn differential(g: &Series) -> Option<(Vec<Poly>, usize)> {
    let rows = |r: usize, d: usize| -> Vec<Vec<BigInt>> {
        // x^j (x d/dx)^i F has the coefficient (n - j)^i a(n - j) at x^n
        (0..g.v.len())
            .map(|n| {
                let mut row = Vec::with_capacity((r + 1) * (d + 1));
                for i in 0..=r {
                    for j in 0..=d {
                        row.push(if n < j {
                            BigInt::zero()
                        } else {
                            BigInt::from(n - j).pow(i as u32) * &g.v[n - j]
                        });
                    }
                }
                row
            })
            .collect()
    };
    // at x^n the relation reads sum over j of P_j(n) a(n - j) == 0 with
    // P_j(n) = sum over i of v_ij (n - j)^i: the place n fixes its newest term
    // a(n - j0), j0 the first j with P_j not 0, only where P_j0(n) is not 0;
    let blind = |r: usize, d: usize, v: &[BigInt]| {
        let p = |j: usize, n: usize| -> BigInt {
            (0..=r)
                .map(|i| &v[i * (d + 1) + j] * BigInt::from(n - j).pow(i as u32))
                .sum()
        };
        let Some(j0) = (0..=d).find(|&j| (0..=r).any(|i| !v[i * (d + 1) + j].is_zero())) else {
            return 0;
        };
        // the first d places see only part of the window, as start values do
        (d.max(j0)..g.v.len())
            .filter(|&n| p(j0, n).is_zero())
            .count()
    };
    let (r, v, spare) = holonomic::lowest(g.v.len(), 0, rows, blind)?;
    let d = v.len() / (r + 1) - 1;
    // (x d/dx)^i = sum over k of S(i, k) x^k d^k/dx^k, Stirling numbers of the second kind
    let mut stirling = vec![vec![BigInt::zero(); r + 1]; r + 1];
    stirling[0][0] = BigInt::one();
    for i in 1..=r {
        for k in 1..=i {
            stirling[i][k] = &stirling[i - 1][k] * BigInt::from(k) + &stirling[i - 1][k - 1];
        }
    }
    let mut q = vec![vec![BigInt::zero(); d + r + 1]; r + 1];
    for (i, p) in v.chunks(d + 1).enumerate() {
        for (j, c) in p.iter().enumerate() {
            for k in 0..=i {
                q[k][j + k] += &stirling[i][k] * c;
            }
        }
    }
    let low = q
        .iter()
        .filter_map(|p| p.iter().position(|c| !c.is_zero()))
        .min()?;
    let mut common = q.iter().flatten().fold(BigInt::zero(), |g, c| g.gcd(c));
    let first = q[r].iter().find(|c| !c.is_zero())?;
    if first.is_negative() {
        common = -common;
    }
    let polys = q
        .iter()
        .map(|p| {
            p.iter()
                .enumerate()
                .filter(|(_, c)| !c.is_zero())
                .map(|(j, c)| (vec![j - low], c / &common))
                .collect()
        })
        .collect();
    Some((polys, spare))
}

/// the terms, with one more dimension for each level of lists
fn read(e: &Expr, vars: usize) -> R<(Vec<usize>, Vec<BigRational>)> {
    let bad = |v: &Expr| {
        format!(
            "ogf: the terms must be exact numbers, found {}",
            crate::print::show(v)
        )
    };
    let num = |v: &Expr| {
        v.num()
            .filter(|n| n.is_exact())
            .and_then(|n| n.big())
            .ok_or_else(|| bad(v))
    };
    if let Expr::Obj(o) = e
        && let Obj::List(items) = &**o
    {
        if vars == 1 {
            return Ok((vec![items.len()], items.iter().map(num).collect::<R<_>>()?));
        }
        let mut dims = vec![];
        let mut out = vec![];
        for item in items {
            let (d, v) = read(item, vars - 1)?;
            if !dims.is_empty() && dims != d {
                return Err("ogf: the arrays in the list must all have the same size".into());
            }
            dims = d;
            out.extend(v);
        }
        dims.insert(0, items.len());
        return Ok((dims, out));
    }
    let Expr::Matrix(m) = e else {
        return Err(USAGE.into());
    };
    let flat = m.iter().flatten().map(num).collect::<R<Vec<_>>>()?;
    match vars {
        1 if m.len() == 1 || m[0].len() == 1 => Ok((vec![flat.len()], flat)),
        1 => Err("ogf: a matrix of terms a(n, k) needs two variables, as in ogf(A, [x y])".into()),
        2 => Ok((vec![m.len(), m[0].len()], flat)),
        _ => Err("ogf: three variables need a list of matrices {A0, A1, ...}, with a(n, k, m) in row k+1, column m+1 of the matrix for n".into()),
    }
}

impl Session {
    pub(crate) fn ogf_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let [terms, vars] = args else {
            return Err(USAGE.into());
        };
        let nodes = match vars {
            Node::Matrix(m) if m.len() == 1 => m[0].clone(),
            Node::List(v) => v.clone(),
            v => vec![v.clone()],
        };
        let mut names: Vec<String> = vec![];
        for n in &nodes {
            match n {
                Node::Ident(s) if !names.contains(s) => names.push(s.clone()),
                _ => {
                    return Err(format!(
                        "ogf: the variables must be different names; {}",
                        USAGE
                    ));
                }
            }
        }
        if names.is_empty() || names.len() > 3 {
            return Err("ogf: give one, two or three variables".into());
        }
        let data = self.eval(terms)?;
        let (dims, a) = read(&data, names.len())?;
        let count = a.len();
        if count > MAX_TERMS {
            return Err(format!(
                "ogf: {} terms are too many, use at most {}",
                count, MAX_TERMS
            ));
        }
        if a.iter().all(|c| c.is_zero()) {
            return Ok(Expr::zero());
        }
        // whole numbers without a common factor; the scale goes back in at the end
        let den = a.iter().fold(BigInt::one(), |l, c| l.lcm(c.denom()));
        let v: Vec<BigInt> = a.iter().map(|c| c.numer() * (&den / c.denom())).collect();
        let common = v.iter().fold(BigInt::zero(), |g, c| g.gcd(c));
        let g = Series {
            dims,
            v: v.iter().map(|c| c / &common).collect(),
        };
        let scale = Expr::Num(Number::from_big(BigRational::new(common, den)));
        let syms: Vec<Expr> = names.iter().map(|s| Expr::sym(s)).collect();
        let index = &["n", "k", "m"][..names.len()];
        let what = format!(
            "The sum of a({}) {} over the terms given (counted from 0).",
            index.join(", "),
            index
                .iter()
                .zip(&names)
                .map(|(i, x)| format!("{}^{}", x, i))
                .collect::<Vec<_>>()
                .join(" ")
        );
        let fits = |kind: &str, spare: usize| {
            format!(
                "{} {} It agrees with all {} terms, {} more than were needed to find it: evidence, not a proof, for the terms after them{}.",
                what,
                kind,
                count,
                spare,
                if spare < 6 {
                    ", so try it with more terms"
                } else {
                    ""
                }
            )
        };

        let r1 = relation(std::slice::from_ref(&g));
        if let Some(r) = r1 {
            self.note(fits("A rational function.", r.spare));
            let minus: Poly = r.polys[0].iter().map(|(e, c)| (e.clone(), -c)).collect();
            return Ok(mul2(scale, quotient(&minus, &r.polys[1], &syms)));
        }
        // a polynomial, when most of the array is zeros after it
        let all = boxed(&g.dims);
        let support: Poly = all
            .into_iter()
            .zip(g.v.iter().cloned())
            .filter(|(_, c)| !c.is_zero())
            .collect();
        let inside: usize = (0..names.len())
            .map(|i| support.iter().map(|(e, _)| e[i]).max().unwrap_or(0) + 1)
            .product();
        if inside + 4 <= count && 2 * inside <= count {
            self.note(fits("A polynomial: all later terms are 0.", count - inside));
            return Ok(mul2(scale, poly_expr(&support, &syms)));
        }
        let mut powers = vec![g.clone()];
        powers.push(g.times(&g));
        if let Some(r) = relation(&powers)
            && let Some(f) = quadratic(&r, &g, &syms, &names)
        {
            self.note(fits(
                "Found from a quadratic equation for the function, on the branch the terms follow.",
                r.spare,
            ));
            return Ok(mul2(scale, f));
        }
        if names.len() == 1 {
            let skip = g.v.iter().position(|c| !c.is_zero()).unwrap_or(0);
            let tail: Vec<BigRational> = g.v[skip..]
                .iter()
                .map(|c| BigRational::from_integer(c.clone()))
                .collect();
            if let Some(r) = holonomic::recurrence(&tail, 0)
                && let Some(f) = hypergeometric(&r, &whole(&g.v[skip]), &syms[0])
            {
                self.note(fits(
                    "The ratio of consecutive terms is a rational function of n, which makes the sum hypergeometric.",
                    r.spare,
                ));
                return Ok(mul(vec![
                    scale,
                    pow(syms[0].clone(), Expr::int(skip as i128)),
                    f,
                ]));
            }
        }
        // no formula: an equation for the function, called y (or f, g if y is taken)
        let unknown = ["y", "f", "g", "h"]
            .into_iter()
            .find(|s| !names.iter().any(|n| n == s))
            .unwrap();
        let zero = |e: Expr| Expr::Apply("==".into(), vec![e, Expr::zero()]);
        let back = pow(scale.clone(), Expr::int(-1));
        for deg in 3..=4 {
            let next = powers[powers.len() - 1].times(&g);
            powers.push(next);
            if let Some(r) = relation(&powers) {
                self.note(fits(
                    &format!("No formula with square roots; the function {unknown} satisfies this polynomial equation of degree {deg}."),
                    r.spare,
                ));
                let y = mul2(back, Expr::sym(unknown));
                return Ok(zero(add(r
                    .polys
                    .iter()
                    .enumerate()
                    .map(|(k, p)| {
                        let (c, fs) = factors(p, &syms);
                        mul2(product(c, &fs), pow(y.clone(), Expr::int(k as i128)))
                    })
                    .collect())));
            }
        }
        if names.len() == 1
            && let Some((q, spare)) = differential(&g)
        {
            self.note(fits(
                &format!("No closed form found; the function {unknown} satisfies this linear differential equation of order {}.", q.len() - 1),
                spare,
            ));
            let x = &syms[0];
            return Ok(zero(add(q
                .iter()
                .enumerate()
                .filter(|(_, p)| !p.is_empty())
                .map(|(k, p)| {
                    let (c, fs) = factors(p, &syms);
                    let y = match k {
                        0 => Expr::sym(unknown),
                        _ => Expr::Apply(format!("{}{}", unknown, "'".repeat(k)), vec![x.clone()]),
                    };
                    mul2(product(c, &fs), y)
                })
                .collect())));
        }
        Err(format!(
            "ogf: no generating function found that is rational, algebraic{} and confirmed by these {} terms; more terms allow larger ones",
            if names.len() == 1 {
                " or the solution of a linear differential equation"
            } else {
                ""
            },
            count
        ))
    }
}
