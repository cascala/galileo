//! The Risch algorithm for transcendental elementary functions.
//!
//! Given f built from x, constants, exp, log, sin, cos, tan, their hyperbolic
//! versions, atan and atanh, by + - * / and whole powers, `risch` either finds
//! an elementary antiderivative or proves that there is none. Roots (algebraic
//! functions) and other special functions are out of its scope: it answers
//! Unknown for them, and also when a step it needs is not implemented (some
//! residues outside Q(i), parametric cases) or the work budget runs out.

pub mod conv;
pub mod field;
pub mod integ;
pub mod tower;

use crate::build as eb;
use crate::expr::{Expr, Func};
use conv::{Builder, Stop, to_expr};
use field::*;
use tower::{Anti, Tower};

#[derive(Debug, Clone, PartialEq)]
pub enum Verdict {
    /// an elementary antiderivative (not yet checked by differentiation)
    Elementary(Expr),
    /// elementary, but the answer is left to the rules (trigonometric and
    /// hyperbolic integrands: the exponential form does not come back to tidy
    /// sines and cosines)
    ElementaryNoForm,
    /// a proof that no elementary antiderivative exists
    NonElementary,
    /// out of scope or undecided
    Unknown,
}

/// the tower for f and f in it
fn build(f: &Expr, x: &str) -> Option<(Tower, F, bool, bool)> {
    let mut params: Vec<Expr> = vec![];
    let mut bases: Vec<Expr> = vec![];
    for _ in 0..12 {
        let res = Builder::new(x, &params, &bases).and_then(|mut b| {
            let v = b.conv(f)?;
            Ok((b, v))
        });
        match res {
            Ok((b, v)) => return Some((b.tw, v, b.safe, b.rewritten)),
            Err(Stop::Param(e)) => {
                if params.contains(&e) {
                    return None;
                }
                params.push(e);
            }
            Err(Stop::Base(e)) => {
                if bases.contains(&e) {
                    return None;
                }
                bases.push(e);
            }
            Err(Stop::Unk) => return None,
        }
    }
    None
}

thread_local! {
    static LAST: std::cell::RefCell<Option<(Expr, String, Verdict)>> =
        const { std::cell::RefCell::new(None) };
}

/// the verdict for f, remembered for the last integrand asked about
pub fn decide(f: &Expr, x: &str) -> Verdict {
    if let Some(v) = LAST.with(|l| {
        l.borrow()
            .as_ref()
            .filter(|(g, y, _)| g == f && y == x)
            .map(|(_, _, v)| v.clone())
    }) {
        return v;
    }
    let v = risch(f, x);
    LAST.with(|l| *l.borrow_mut() = Some((f.clone(), x.to_string(), v.clone())));
    v
}

/// true when the Risch algorithm proved that f has no elementary antiderivative
pub fn proved_nonelementary(f: &Expr, x: &str) -> bool {
    decide(f, x) == Verdict::NonElementary
}

pub fn risch(f: &Expr, x: &str) -> Verdict {
    if !f.contains_sym(x) {
        return Verdict::Unknown;
    }
    let Some((tw, v, safe, rewritten)) = build(f, x) else {
        return Verdict::Unknown;
    };
    if tw.lv.len() == tw.x + 1 {
        // a rational function: always elementary, and ratint writes it best
        return Verdict::Unknown;
    }
    match tw.integrate(&v) {
        Ok(Some(_)) if rewritten => Verdict::ElementaryNoForm,
        Ok(Some(anti)) => Verdict::Elementary(output(&tw, &anti)),
        Ok(None) if safe => Verdict::NonElementary,
        _ => Verdict::Unknown,
    }
}

/// the antiderivative as an expression; conjugate pairs of logarithms become
/// a logarithm and an arctangent
fn output(tw: &Tower, a: &Anti) -> Expr {
    let mut terms = vec![to_expr(tw, &a.g)];
    let mut used = vec![false; a.logs.len()];
    for i in 0..a.logs.len() {
        if used[i] {
            continue;
        }
        used[i] = true;
        let (c, w) = &a.logs[i];
        let (cc, wc) = (conj(c), conj(w));
        let pair = if wc == *w {
            None
        } else {
            (i + 1..a.logs.len()).find(|&j| !used[j] && a.logs[j].0 == cc && a.logs[j].1 == wc)
        };
        match pair {
            None => terms.push(eb::mul2(
                to_expr(tw, c),
                eb::func(Func::Log, to_expr(tw, w)),
            )),
            Some(j) => {
                used[j] = true;
                // c log(P + iQ) + conj(c) log(P - iQ) = re(c) log(P^2 + Q^2) - 2 im(c) atan(Q/P)
                let half = F::C(G::rat(crate::num::Number::rat(1, 2).unwrap()));
                let p = mul(&add(w, &wc), &half);
                let q = mul(&sub(w, &wc), &div(&half, &F::C(G::i())));
                let re = mul(&add(c, &cc), &half);
                let im = mul(&sub(c, &cc), &div(&half, &F::C(G::i())));
                if !re.is_zero() {
                    let n = add(&mul(&p, &p), &mul(&q, &q));
                    terms.push(eb::mul2(
                        to_expr(tw, &re),
                        eb::func(Func::Log, to_expr(tw, &n)),
                    ));
                }
                if !im.is_zero() {
                    let two_im = mul(&im, &F::int(2));
                    let t = if q.level().is_none() {
                        eb::mul2(
                            to_expr(tw, &two_im),
                            eb::func(Func::Atan, to_expr(tw, &div(&p, &q))),
                        )
                    } else {
                        eb::neg(eb::mul2(
                            to_expr(tw, &two_im),
                            eb::func(Func::Atan, to_expr(tw, &div(&q, &p))),
                        ))
                    };
                    terms.push(t);
                }
            }
        }
    }
    crate::calc::simplify(&eb::add(terms))
}
