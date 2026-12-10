//! Assumptions about symbols: assume(a > 0), assume(n, integer), assume(u < 1).
//! They let limits, integrals and simplification decide signs and
//! integer multiples of pi: exp(-a t) -> 0 at infinity when a > 0,
//! sqrt(a^2) = a, sin(n pi) = 0 and cos(n pi) = (-1)^n for an integer n.
//! Bounds, assume(0 < u, u < 1), give the signs of whole expressions:
//! 1 - u^2 and 1 - u*v are then positive, so sqrt(1 - u^2) comes out of a
//! square root. A bound against another symbol, assume(v < c), is kept as a
//! relation and decides the sign of what it compares, c - v and (c - v)/c.

use crate::expr::{Const, Expr, Func};
use crate::num::Number;
use std::cell::{Cell, RefCell};
use std::collections::BTreeMap;

/// One end of a range: the value and whether it is excluded (u < 1 is strict)
pub type Bound = (Number, bool);

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Facts {
    /// Some(1) positive, Some(-1) negative
    pub sign: Option<i32>,
    pub integer: bool,
    /// assume(x, real): x takes real values only
    pub real: bool,
    /// assume(x > lo): lower end of the range x lives in
    pub lo: Option<Bound>,
    /// assume(x < hi): upper end of the range x lives in
    pub hi: Option<Bound>,
}

thread_local! {
    static FACTS: RefCell<BTreeMap<String, Facts>> = const { RefCell::new(BTreeMap::new()) };
    /// assumed inequalities between expressions, each as "expr > 0" (strict) or
    /// "expr >= 0", from assume(v < c)
    static RELS: RefCell<Vec<(Expr, bool)>> = const { RefCell::new(Vec::new()) };
    /// depth guard: deducing a sign may simplify, which asks for signs again
    static DEPTH: Cell<u32> = const { Cell::new(0) };
}

pub fn clear() {
    FACTS.with(|f| f.borrow_mut().clear());
    RELS.with(|r| r.borrow_mut().clear());
}

pub fn forget(name: &str) {
    FACTS.with(|f| {
        f.borrow_mut().remove(name);
    });
    RELS.with(|r| {
        r.borrow_mut()
            .retain(|(e, _)| !e.symbols().iter().any(|s| s == name))
    });
}

pub fn set_sign(name: &str, s: i32) {
    FACTS.with(|f| f.borrow_mut().entry(name.to_string()).or_default().sign = Some(s));
}

/// assume(x > v) / assume(x >= v) with a number v: record the range
pub fn set_lower(name: &str, v: Number, strict: bool) {
    FACTS.with(|f| {
        let mut m = f.borrow_mut();
        let e = m.entry(name.to_string()).or_default();
        if e.lo.as_ref().is_none_or(|(old, os)| {
            matches!(v.cmp_value(old), std::cmp::Ordering::Greater) || (v == *old && strict && !os)
        }) {
            e.lo = Some((v, strict));
        }
    });
}

/// assume(x < v) / assume(x <= v) with a number v: record the range
pub fn set_upper(name: &str, v: Number, strict: bool) {
    FACTS.with(|f| {
        let mut m = f.borrow_mut();
        let e = m.entry(name.to_string()).or_default();
        if e.hi.as_ref().is_none_or(|(old, os)| {
            matches!(v.cmp_value(old), std::cmp::Ordering::Less) || (v == *old && strict && !os)
        }) {
            e.hi = Some((v, strict));
        }
    });
}

/// assume(v < c) with symbols on both sides: keep c - v > 0 as a relation
pub fn set_relation(positive: Expr, strict: bool) {
    RELS.with(|r| {
        let mut v = r.borrow_mut();
        if !v.iter().any(|(e, s)| *e == positive && *s == strict) {
            v.push((positive, strict));
        }
    });
}

pub fn relations() -> Vec<(Expr, bool)> {
    RELS.with(|r| r.borrow().clone())
}

pub fn set_integer(name: &str) {
    FACTS.with(|f| f.borrow_mut().entry(name.to_string()).or_default().integer = true);
}

pub fn set_real(name: &str) {
    FACTS.with(|f| f.borrow_mut().entry(name.to_string()).or_default().real = true);
}

/// whether e takes real values only: numbers, pi and e, symbols assumed real (or with a
/// sign, or integer), and sums, products, whole powers and real functions of those
pub fn is_real(e: &Expr) -> bool {
    match e {
        Expr::Num(_) => true,
        Expr::Const(c) => *c != Const::I,
        Expr::Sym(s) => {
            let f = facts(s);
            f.real || f.sign.is_some() || f.integer || f.lo.is_some() || f.hi.is_some()
        }
        Expr::Add(v) | Expr::Mul(v) => v.iter().all(is_real),
        Expr::Pow(b, k) => {
            let whole = k.num().is_some_and(|n| n.is_integer());
            is_real(b) && is_real(k) && (whole || sign(b) == Some(1))
        }
        Expr::Func(f, a) => match f {
            Func::Sin
            | Func::Cos
            | Func::Tan
            | Func::Sinh
            | Func::Cosh
            | Func::Tanh
            | Func::Atan
            | Func::Asinh
            | Func::Abs => is_real(a),
            Func::Log => is_real(a) && sign(a) == Some(1),
            _ => false,
        },
        _ => false,
    }
}

/// put back facts saved with facts(name), as when a scope that assumed something ends
pub fn restore(name: &str, f: Facts) {
    FACTS.with(|m| {
        let mut m = m.borrow_mut();
        if f == Facts::default() {
            m.remove(name);
        } else {
            m.insert(name.to_string(), f);
        }
    });
}

/// e is real and >= 0 under the assumptions: a positive or zero sign, an even power of a
/// real, abs, and sums and products of those
pub fn nonneg(e: &Expr) -> bool {
    if sign(e).is_some_and(|s| s >= 0) {
        return true;
    }
    match e {
        Expr::Pow(b, k) => {
            k.num().is_some_and(|n| {
                n.is_integer() && !n.is_negative() && n.as_int().is_some_and(|i| i % 2 == 0)
            }) && is_real(b)
                || nonneg(b) && is_real(k) && sign(b) == Some(1)
        }
        Expr::Func(Func::Abs, a) => is_real(a),
        Expr::Add(v) | Expr::Mul(v) => v.iter().all(nonneg) || deduce_nonneg(e),
        _ => deduce_nonneg(e),
    }
}

pub fn facts(name: &str) -> Facts {
    FACTS.with(|f| f.borrow().get(name).cloned().unwrap_or_default())
}

pub fn any() -> bool {
    FACTS.with(|f| !f.borrow().is_empty()) || RELS.with(|r| !r.borrow().is_empty())
}

/// whether any range or relation is assumed, so that deducing a sign is worth trying
pub fn has_bounds() -> bool {
    bounded()
}

fn bounded() -> bool {
    FACTS.with(|f| {
        f.borrow()
            .values()
            .any(|x| x.lo.is_some() || x.hi.is_some())
    }) || RELS.with(|r| !r.borrow().is_empty())
}

/// all assumptions, readable: ["0 < u < 1", "n integer", "c - v > 0"]
pub fn list() -> Vec<String> {
    let mut out: Vec<String> = FACTS.with(|f| {
        f.borrow()
            .iter()
            .flat_map(|(n, x)| {
                let mut v = vec![];
                let show = |b: &Bound| crate::print::show(&Expr::Num(b.0.clone()));
                // a sign is a bound at 0 for the reader: x > 0 with x < 1 is 0 < x < 1
                let zero = Some((num(0), true));
                let lo = x.lo.clone().or_else(|| {
                    if x.sign == Some(1) {
                        zero.clone()
                    } else {
                        None
                    }
                });
                let hi =
                    x.hi.clone()
                        .or_else(|| if x.sign == Some(-1) { zero } else { None });
                match (&lo, &hi) {
                    // a range on both sides reads as one line, 0 < u < 1
                    (Some(lo), Some(hi)) => v.push(format!(
                        "{} {} {} {} {}",
                        show(lo),
                        if lo.1 { "<" } else { "<=" },
                        n,
                        if hi.1 { "<" } else { "<=" },
                        show(hi)
                    )),
                    (Some(lo), None) => v.push(format!(
                        "{} {} {}",
                        n,
                        if lo.1 { ">" } else { ">=" },
                        show(lo)
                    )),
                    (None, Some(hi)) => v.push(format!(
                        "{} {} {}",
                        n,
                        if hi.1 { "<" } else { "<=" },
                        show(hi)
                    )),
                    (None, None) => {}
                }
                if x.integer {
                    v.push(format!("{} integer", n));
                }
                if x.real && x.sign.is_none() && !x.integer && lo.is_none() && hi.is_none() {
                    v.push(format!("{} real", n));
                }
                v
            })
            .collect()
    });
    out.extend(RELS.with(|r| {
        r.borrow()
            .iter()
            .map(|(e, strict)| {
                format!(
                    "{} {} 0",
                    crate::print::show(e),
                    if *strict { ">" } else { ">=" }
                )
            })
            .collect::<Vec<_>>()
    }));
    out
}

/// The sign of e when the assumptions decide it: 1, -1, or None. The sign of
/// each part first (sign_basic), then, when ranges or relations are assumed,
/// what they say about the whole expression (deduce_sign).
pub fn sign(e: &Expr) -> Option<i32> {
    match sign_basic(e) {
        Some(s) => Some(s),
        None => deduce_sign(e),
    }
}

fn sign_basic(e: &Expr) -> Option<i32> {
    match e {
        Expr::Num(n) => {
            if n.is_zero() {
                Some(0)
            } else if crate::build::gauss(e).is_some_and(|g| !g.1.is_zero()) {
                None
            } else if n.is_negative() {
                Some(-1)
            } else {
                Some(1)
            }
        }
        Expr::Sym(s) if s.starts_with('`') => Some(1),
        Expr::Sym(s) => facts(s).sign,
        Expr::Const(Const::Pi | Const::E | Const::EulerGamma | Const::Catalan) => Some(1),
        Expr::Mul(v) => {
            let mut s = 1;
            for f in v {
                s *= sign(f)?;
            }
            Some(s)
        }
        Expr::Add(v) => {
            // a positive term plus terms >= 0, such as d^2 + y^2 with d > 0 and y real
            if v.iter().any(|t| sign(t) == Some(1)) && v.iter().all(nonneg) {
                return Some(1);
            }
            let signs: Option<Vec<i32>> = v.iter().map(sign).collect();
            let signs = signs?;
            if signs.iter().all(|&s| s >= 0) && signs.iter().any(|&s| s > 0) {
                Some(1)
            } else if signs.iter().all(|&s| s <= 0) && signs.iter().any(|&s| s < 0) {
                Some(-1)
            } else {
                None
            }
        }
        Expr::Pow(b, x) => {
            if **b == Expr::Const(Const::E) {
                return Some(1);
            }
            let sb = sign(b)?;
            if sb > 0 {
                return Some(1);
            }
            let k = x.num()?.as_int()?;
            if sb == 0 {
                return if k > 0 { Some(0) } else { None };
            }
            Some(if k % 2 == 0 { 1 } else { -1 })
        }
        Expr::Func(Func::Abs, x) => {
            if sign(x).is_some_and(|s| s != 0) {
                Some(1)
            } else {
                None
            }
        }
        Expr::Func(Func::Cosh, _) => Some(1),
        _ => None,
    }
}

/// e is an integer under the assumptions (integer numbers, integer symbols,
/// and sums and products of them)
pub fn is_integer(e: &Expr) -> bool {
    match e {
        Expr::Num(n) => n.is_integer(),
        Expr::Sym(s) => facts(s).integer,
        Expr::Add(v) | Expr::Mul(v) => v.iter().all(is_integer),
        Expr::Pow(b, x) => {
            is_integer(b) && x.num().is_some_and(|k| k.is_integer() && !k.is_negative())
        }
        _ => false,
    }
}

/// x = k*pi with k an integer expression containing an integer symbol: Some(k)
pub fn integer_pi_multiple(x: &Expr) -> Option<Expr> {
    if !any() {
        return None;
    }
    let Expr::Mul(v) = x else { return None };
    if !v.contains(&Expr::Const(Const::Pi)) {
        return None;
    }
    let rest: Vec<Expr> = v
        .iter()
        .filter(|f| **f != Expr::Const(Const::Pi))
        .cloned()
        .collect();
    let k = crate::build::mul(rest);
    if k.symbols().is_empty() || !is_integer(&k) {
        return None;
    }
    Some(k)
}

/// (-1)^k for an integer expression k: 1 when k is even, (-1)^m when k = (odd)*m
pub fn minus_one_power(k: &Expr) -> Expr {
    use crate::build::*;
    // split off an integer coefficient
    let (c, rest) = match k {
        Expr::Mul(v)
            if v.first()
                .is_some_and(|f| f.num().is_some_and(|n| n.is_integer())) =>
        {
            (
                v[0].num().unwrap().as_int().unwrap_or(1),
                mul(v[1..].to_vec()),
            )
        }
        _ => (1, k.clone()),
    };
    if c % 2 == 0 {
        Expr::one()
    } else {
        pow(Expr::int(-1), rest)
    }
}

/// sample positive values for the assumed-positive symbols in e (and negative
/// ones for the negative symbols); None when e has other free symbols
pub fn samples(e: &Expr, avoid: &str) -> Option<Vec<Vec<(String, Expr)>>> {
    let syms: Vec<String> = e.symbols().into_iter().filter(|s| s != avoid).collect();
    if syms.is_empty() {
        return None;
    }
    let mut signs = vec![];
    for s in &syms {
        signs.push(facts(s).sign?);
    }
    let vals = [
        [
            Expr::Num(crate::num::Number::rat(7, 10).unwrap()),
            Expr::int(2),
            Expr::Num(crate::num::Number::rat(37, 10).unwrap()),
        ],
        [
            Expr::Num(crate::num::Number::rat(13, 10).unwrap()),
            Expr::Num(crate::num::Number::rat(1, 3).unwrap()),
            Expr::int(5),
        ],
    ];
    Some(
        (0..3)
            .map(|k| {
                syms.iter()
                    .zip(&signs)
                    .enumerate()
                    .map(|(i, (s, &sg))| {
                        let v = vals[i % 2][k].clone();
                        (s.clone(), if sg < 0 { crate::build::neg(v) } else { v })
                    })
                    .collect()
            })
            .collect(),
    )
}

// ---------- what ranges and relations say about a whole expression ----------

/// A range of values: each end is a value with "excluded?", None for unbounded.
#[derive(Clone, Debug)]
struct Iv {
    lo: Option<Bound>,
    hi: Option<Bound>,
}

fn num(i: i128) -> Number {
    Number::int(i)
}

impl Iv {
    fn point(n: Number) -> Iv {
        Iv {
            lo: Some((n.clone(), false)),
            hi: Some((n, false)),
        }
    }
    fn all() -> Iv {
        Iv { lo: None, hi: None }
    }
    fn above(n: Number, strict: bool) -> Iv {
        Iv {
            lo: Some((n, strict)),
            hi: None,
        }
    }
    fn between(a: i128, b: i128, strict: bool) -> Iv {
        Iv {
            lo: Some((num(a), strict)),
            hi: Some((num(b), strict)),
        }
    }
    /// 1 when every value is > 0, -1 when every value is < 0, 0 when the only
    /// value is 0, None otherwise
    fn sign_known(&self) -> Option<i32> {
        if let (Some((a, _)), Some((b, _))) = (&self.lo, &self.hi) {
            if a.is_zero() && b.is_zero() {
                return Some(0);
            }
        }
        if let Some((a, strict)) = &self.lo {
            if !a.is_negative() && (*strict || !a.is_zero()) {
                return Some(1);
            }
        }
        if let Some((b, strict)) = &self.hi {
            if (b.is_negative() || b.is_zero()) && (*strict || !b.is_zero()) {
                return Some(-1);
            }
        }
        None
    }
    /// every value is >= 0
    fn nonneg(&self) -> bool {
        self.lo.as_ref().is_some_and(|(a, _)| !a.is_negative())
    }
}

fn bound_add(a: &Bound, b: &Bound) -> Bound {
    (a.0.add(&b.0), a.1 || b.1)
}

/// product of two ends, with "excluded?" kept: an excluded end stays excluded
/// unless the other factor can be exactly 0
fn bound_mul(a: &Bound, b: &Bound) -> Bound {
    let strict = (a.1 && (!b.0.is_zero() || b.1)) || (b.1 && (!a.0.is_zero() || a.1));
    (a.0.mul(&b.0), strict)
}

fn pick(c: Vec<Bound>, least: bool) -> Bound {
    let mut best = c[0].0.clone();
    for (v, _) in &c[1..] {
        let takes = if least {
            v.cmp_value(&best) == std::cmp::Ordering::Less
        } else {
            v.cmp_value(&best) == std::cmp::Ordering::Greater
        };
        if takes {
            best = v.clone();
        }
    }
    // the end is excluded only when every pair that reaches it is excluded
    let strict = c.iter().filter(|(v, _)| *v == best).all(|(_, s)| *s);
    (best, strict)
}

fn iv_add(a: &Iv, b: &Iv) -> Iv {
    Iv {
        lo: match (&a.lo, &b.lo) {
            (Some(x), Some(y)) => Some(bound_add(x, y)),
            _ => None,
        },
        hi: match (&a.hi, &b.hi) {
            (Some(x), Some(y)) => Some(bound_add(x, y)),
            _ => None,
        },
    }
}

fn iv_mul(a: &Iv, b: &Iv) -> Option<Iv> {
    // a number times a range: scale it
    for (p, q) in [(a, b), (b, a)] {
        if let (Some((lo, false)), Some((hi, false))) = (&p.lo, &p.hi) {
            if lo == hi {
                let c = lo.clone();
                if c.is_zero() {
                    return Some(Iv::point(num(0)));
                }
                let scaled = Iv {
                    lo: q.lo.as_ref().map(|x| bound_mul(x, &(c.clone(), false))),
                    hi: q.hi.as_ref().map(|x| bound_mul(x, &(c.clone(), false))),
                };
                return Some(if c.is_negative() {
                    Iv {
                        lo: scaled.hi,
                        hi: scaled.lo,
                    }
                } else {
                    scaled
                });
            }
        }
    }
    // two ranges with both ends known: the four corner products
    let (al, ah, bl, bh) = (
        a.lo.as_ref()?,
        a.hi.as_ref()?,
        b.lo.as_ref()?,
        b.hi.as_ref()?,
    );
    let corners: Vec<Bound> = vec![
        bound_mul(al, bl),
        bound_mul(al, bh),
        bound_mul(ah, bl),
        bound_mul(ah, bh),
    ];
    Some(Iv {
        lo: Some(pick(corners.clone(), true)),
        hi: Some(pick(corners, false)),
    })
}

fn iv_pow(b: &Iv, k: i128) -> Option<Iv> {
    if k == 0 {
        return Some(Iv::point(num(1)));
    }
    if k < 0 {
        // only a range of one sign can be inverted
        let s = b.sign_known()?;
        if s == 0 {
            return None;
        }
        let inv = |x: &Bound| -> Option<Bound> { Some((x.0.recip()?, x.1)) };
        let (lo, hi) = (b.lo.as_ref(), b.hi.as_ref());
        let (nlo, nhi) = if s > 0 {
            (
                match hi {
                    Some(h) if !h.0.is_zero() => inv(h)?,
                    _ => (num(0), true),
                },
                match lo {
                    Some(l) if !l.0.is_zero() => Some(inv(l)?),
                    _ => None,
                },
            )
        } else {
            (
                match hi {
                    Some(h) if !h.0.is_zero() => Some(inv(h)?),
                    _ => None,
                }
                .map_or((num(0), true), |x| x),
                match lo {
                    Some(l) if !l.0.is_zero() => Some(inv(l)?),
                    _ => None,
                },
            )
        };
        let one_over = if s > 0 {
            Iv {
                lo: Some(nlo),
                hi: nhi,
            }
        } else {
            Iv {
                lo: nhi,
                hi: Some(nlo),
            }
        };
        return iv_pow(&one_over, -k);
    }
    if k > 12 {
        return None;
    }
    // an even power of a range through 0 is >= 0 whatever the ends are
    if k % 2 == 0 && b.sign_known().is_none() {
        let far = |x: &Option<Bound>| x.as_ref().map(|(v, s)| (v.abs(), *s));
        let hi = match (far(&b.lo), far(&b.hi)) {
            (Some(x), Some(y)) => Some(pick(vec![x, y], false)),
            _ => None,
        };
        let hi = hi.and_then(|(v, s)| Some((v.pow(&num(k))?, s)));
        return Some(Iv {
            lo: Some((num(0), false)),
            hi,
        });
    }
    let mut r = b.clone();
    for _ in 1..k {
        r = iv_mul(&r, b)?;
    }
    Some(r)
}

/// the range e lives in, from the assumed ranges of its symbols
fn iv(e: &Expr) -> Option<Iv> {
    match e {
        Expr::Num(n) => {
            if crate::build::gauss(e).is_some_and(|g| !g.1.is_zero()) {
                return None;
            }
            n.big().map(|_| Iv::point(n.clone()))
        }
        Expr::Sym(s) if s.starts_with('`') => Some(Iv::above(num(0), true)),
        Expr::Sym(s) => {
            let f = facts(s);
            if f.lo.is_some() || f.hi.is_some() {
                let lo = f.lo.clone().or(match f.sign {
                    Some(1) => Some((num(0), true)),
                    _ => None,
                });
                let hi = f.hi.clone().or(match f.sign {
                    Some(-1) => Some((num(0), true)),
                    _ => None,
                });
                Some(Iv { lo, hi })
            } else if let Some(s) = f.sign {
                Some(if s > 0 {
                    Iv::above(num(0), true)
                } else {
                    Iv {
                        lo: None,
                        hi: Some((num(0), true)),
                    }
                })
            } else if f.real || f.integer {
                Some(Iv::all())
            } else {
                None
            }
        }
        Expr::Const(Const::Pi) => Some(Iv::between(3, 4, true)),
        Expr::Const(Const::E) => Some(Iv::between(2, 3, true)),
        Expr::Const(Const::EulerGamma | Const::Catalan) => Some(Iv::between(0, 1, true)),
        Expr::Add(v) => {
            let mut r = Iv::point(num(0));
            for t in v {
                r = iv_add(&r, &iv(t)?);
            }
            Some(r)
        }
        Expr::Mul(v) => {
            let mut r = Iv::point(num(1));
            for f in v {
                r = iv_mul(&r, &iv(f)?)?;
            }
            Some(r)
        }
        Expr::Pow(b, k) => {
            if **b == Expr::Const(Const::E) {
                return Some(Iv::above(num(0), true));
            }
            let base = iv(b)?;
            let kn = k.num()?;
            if let Some(i) = kn.as_int().filter(|_| kn.is_integer()) {
                return iv_pow(&base, i);
            }
            // a root or fractional power: only of a range that stays >= 0
            if base.nonneg() && !kn.is_negative() {
                return Some(Iv::above(
                    num(0),
                    base.lo.is_some_and(|(v, s)| s || !v.is_zero()),
                ));
            }
            None
        }
        Expr::Func(Func::Abs, x) => {
            let b = iv(x)?;
            Some(match b.sign_known() {
                Some(1) => b,
                Some(-1) => iv_mul(&b, &Iv::point(num(-1)))?,
                _ => Iv {
                    lo: Some((num(0), false)),
                    hi: None,
                },
            })
        }
        Expr::Func(Func::Sin | Func::Cos, _) => Some(Iv::between(-1, 1, false)),
        Expr::Func(Func::Cosh, _) => Some(Iv::above(num(1), false)),
        Expr::Func(Func::Tanh, _) => Some(Iv::between(-1, 1, true)),
        _ => None,
    }
}

/// e as a linear form: coefficient per symbol plus a constant
fn linear_form(e: &Expr) -> Option<(BTreeMap<String, Number>, Number)> {
    let mut m: BTreeMap<String, Number> = BTreeMap::new();
    let mut c = num(0);
    let terms: Vec<Expr> = match e {
        Expr::Add(v) => v.clone(),
        other => vec![other.clone()],
    };
    let bump = |m: &mut BTreeMap<String, Number>, s: &str, k: &Number| {
        let e = m.entry(s.to_string()).or_insert_with(|| num(0));
        *e = e.add(k);
    };
    for t in terms {
        match &t {
            Expr::Num(n) => c = c.add(n),
            Expr::Sym(s) => bump(&mut m, s, &num(1)),
            Expr::Mul(v) => {
                let [Expr::Num(k), Expr::Sym(s)] = &v[..] else {
                    return None;
                };
                bump(&mut m, s, k);
            }
            _ => return None,
        }
    }
    m.retain(|_, v| !v.is_zero());
    Some((m, c))
}

/// The sign an assumed relation gives e: for v < c (so c - v > 0), e = c - v is
/// positive and e = (v - c)/2 is negative. strict_only drops a relation that
/// allows equality.
fn rel_sign(e: &Expr, strict_only: bool) -> Option<i32> {
    let (em, ec) = linear_form(e)?;
    if em.is_empty() {
        return None;
    }
    for (p, strict) in relations() {
        if strict_only && !strict {
            continue;
        }
        let Some((pm, pc)) = linear_form(&p) else {
            continue;
        };
        if pm.len() != em.len() || pm.is_empty() {
            continue;
        }
        // e = c * p for one number c?
        let Some((name, pv)) = pm.iter().next() else {
            continue;
        };
        let Some(ev) = em.get(name) else { continue };
        let Some(scale) = ev.div(pv) else { continue };
        if scale.is_zero() {
            continue;
        }
        let same = pm
            .iter()
            .all(|(n, v)| em.get(n).is_some_and(|w| *w == v.mul(&scale)))
            && ec == pc.mul(&scale);
        if same {
            return Some(if scale.is_negative() { -1 } else { 1 });
        }
    }
    None
}

/// The sign of a whole expression from the assumed ranges and relations, when
/// the sign of its parts alone does not settle it.
fn deduce_sign(e: &Expr) -> Option<i32> {
    if !bounded() || e.symbols().is_empty() {
        return None;
    }
    if let Some(s) = iv(e).and_then(|v| v.sign_known()) {
        return Some(s);
    }
    if let Some(s) = rel_sign(e, true) {
        return Some(s);
    }
    if DEPTH.get() >= 2 {
        return None;
    }
    DEPTH.set(DEPTH.get() + 1);
    let r = rewrite_sign(e);
    DEPTH.set(DEPTH.get() - 1);
    r
}

/// Last resort: put e over a common denominator and factor it, then multiply
/// the signs of the pieces. (c - v)/c with c > 0 and v < c is positive this way.
fn rewrite_sign(e: &Expr) -> Option<i32> {
    let t = crate::calc::together(e);
    let (n, d) = crate::calc::num_den(&t);
    if !matches!(&d, Expr::Num(x) if x.is_one()) {
        let (a, b) = (sign(&n)?, sign(&d)?);
        if a != 0 && b != 0 {
            return Some(a * b);
        }
        return None;
    }
    let (c, fs) = crate::factor_cmd::factor_parts(&n)?;
    if fs.iter().map(|(_, m)| *m).sum::<u32>() < 2 {
        return None;
    }
    let mut s = if c.is_negative() { -1 } else { 1 };
    for (f, m) in fs {
        if f == n {
            return None;
        }
        let fs = sign(&f)?;
        if fs == 0 {
            return None;
        }
        if m % 2 == 1 {
            s *= fs;
        }
    }
    Some(s)
}

/// e is >= 0 from the assumed ranges and relations
fn deduce_nonneg(e: &Expr) -> bool {
    if !bounded() || e.symbols().is_empty() {
        return false;
    }
    iv(e).is_some_and(|v| v.nonneg()) || rel_sign(e, false) == Some(1)
}
