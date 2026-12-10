//! Polynomials whose coefficients live in a finite ring, zmod(n) or gf(q):
//! `R = zmod(97); R((x + 50)^2)` or `R(5)*x + 1`. Every coefficient is reduced
//! in the ring, so the polynomial prints as `zmod(97, x^2 + 3*x + 75)`, which
//! reads back as input.
//!
//! This file also holds the conversion that the wrap form `R(expr)` uses for
//! values: numbers become ring elements, letters become polynomial variables,
//! and + - * / and whole-number powers are carried out in the ring.

use crate::expr::{Expr, Hop, Obj};
use crate::ffield::{self as ff, Elem, Ring};
use crate::parser::Op;
use num_bigint::BigInt;
use num_integer::Integer;
use num_traits::{One, Signed, ToPrimitive, Zero};
use std::collections::BTreeMap;
use std::rc::Rc;

pub type R<T> = Result<T, String>;

/// largest total degree a polynomial may reach
const MAX_DEG: u64 = 100_000;

#[derive(Clone, Debug, PartialEq)]
pub struct RPoly {
    pub ring: Rc<Ring>,
    /// variable names, sorted; each one occurs in some term
    pub vars: Vec<String>,
    /// exponent vector (aligned with vars) to a nonzero coefficient
    pub terms: BTreeMap<Vec<u32>, Elem>,
}

impl RPoly {
    pub fn zero(ring: &Rc<Ring>) -> RPoly {
        RPoly {
            ring: ring.clone(),
            vars: vec![],
            terms: BTreeMap::new(),
        }
    }
    pub fn constant(c: Elem) -> RPoly {
        let mut p = RPoly::zero(&c.ring);
        if !c.is_zero() {
            p.terms.insert(vec![], c);
        }
        p
    }
    pub fn var(ring: &Rc<Ring>, x: &str) -> RPoly {
        let mut p = RPoly::zero(ring);
        p.vars = vec![x.to_string()];
        p.terms.insert(vec![1], ring.int(BigInt::one()));
        p
    }
    pub fn is_zero(&self) -> bool {
        self.terms.is_empty()
    }
    /// the constant, when no variable is left
    pub fn as_const(&self) -> Option<Elem> {
        if self.vars.is_empty() {
            Some(
                self.terms
                    .get(&vec![])
                    .cloned()
                    .unwrap_or_else(|| self.ring.int(BigInt::zero())),
            )
        } else {
            None
        }
    }
    fn zero_elem(&self) -> Elem {
        self.ring.int(BigInt::zero())
    }

    /// The same polynomial written over the variables `vars` (a superset)
    fn widen(&self, vars: &[String]) -> BTreeMap<Vec<u32>, Elem> {
        let pos: Vec<usize> = self
            .vars
            .iter()
            .map(|v| vars.iter().position(|w| w == v).unwrap())
            .collect();
        self.terms
            .iter()
            .map(|(e, c)| {
                let mut f = vec![0u32; vars.len()];
                for (i, &k) in e.iter().enumerate() {
                    f[pos[i]] = k;
                }
                (f, c.clone())
            })
            .collect()
    }

    /// Drop zero coefficients and variables that no term uses
    fn normal(ring: &Rc<Ring>, vars: Vec<String>, terms: BTreeMap<Vec<u32>, Elem>) -> RPoly {
        let terms: BTreeMap<Vec<u32>, Elem> =
            terms.into_iter().filter(|(_, c)| !c.is_zero()).collect();
        let used: Vec<usize> = (0..vars.len())
            .filter(|&i| terms.keys().any(|e| e[i] > 0))
            .collect();
        if used.len() == vars.len() {
            return RPoly {
                ring: ring.clone(),
                vars,
                terms,
            };
        }
        let terms = terms
            .into_iter()
            .map(|(e, c)| (used.iter().map(|&i| e[i]).collect(), c))
            .collect();
        RPoly {
            ring: ring.clone(),
            vars: used.iter().map(|&i| vars[i].clone()).collect(),
            terms,
        }
    }

    fn same(&self, o: &RPoly) -> R<()> {
        if self.ring == o.ring {
            Ok(())
        } else {
            Err(format!(
                "can't combine polynomials over {} and {}",
                self.ring.name(),
                o.ring.name()
            ))
        }
    }

    fn joint(&self, o: &RPoly) -> Vec<String> {
        let mut v = self.vars.clone();
        for x in &o.vars {
            if !v.contains(x) {
                v.push(x.clone());
            }
        }
        v.sort();
        v
    }

    pub fn add(&self, o: &RPoly) -> R<RPoly> {
        self.same(o)?;
        let vars = self.joint(o);
        let mut t = self.widen(&vars);
        for (e, c) in o.widen(&vars) {
            let s = match t.get(&e) {
                Some(d) => d.add(&c),
                None => c,
            };
            t.insert(e, s);
        }
        Ok(RPoly::normal(&self.ring, vars, t))
    }
    pub fn neg(&self) -> RPoly {
        RPoly {
            ring: self.ring.clone(),
            vars: self.vars.clone(),
            terms: self
                .terms
                .iter()
                .map(|(e, c)| (e.clone(), c.neg()))
                .collect(),
        }
    }
    pub fn sub(&self, o: &RPoly) -> R<RPoly> {
        self.add(&o.neg())
    }
    pub fn mul(&self, o: &RPoly) -> R<RPoly> {
        self.same(o)?;
        let vars = self.joint(o);
        let (a, b) = (self.widen(&vars), o.widen(&vars));
        let mut t: BTreeMap<Vec<u32>, Elem> = BTreeMap::new();
        for (e1, c1) in &a {
            for (e2, c2) in &b {
                let e: Vec<u32> = e1.iter().zip(e2).map(|(x, y)| x + y).collect();
                let c = c1.mul(c2);
                let s = match t.get(&e) {
                    Some(d) => d.add(&c),
                    None => c,
                };
                t.insert(e, s);
            }
        }
        let p = RPoly::normal(&self.ring, vars, t);
        if p.total_degree() > MAX_DEG {
            return Err(format!(
                "the polynomial would have degree above {}",
                MAX_DEG
            ));
        }
        Ok(p)
    }
    pub fn scale(&self, c: &Elem) -> RPoly {
        RPoly::normal(
            &self.ring,
            self.vars.clone(),
            self.terms
                .iter()
                .map(|(e, d)| (e.clone(), d.mul(c)))
                .collect(),
        )
    }
    pub fn pow(&self, e: &BigInt) -> R<RPoly> {
        if let Some(c) = self.as_const() {
            return Ok(RPoly::constant(c.pow(e)?));
        }
        if e.is_negative() {
            return Err(format!(
                "{} has no inverse among polynomials over {}: only a nonzero constant can be divided by",
                self.text(),
                self.ring.name()
            ));
        }
        let td = BigInt::from(self.total_degree()) * e;
        if td > BigInt::from(MAX_DEG) {
            return Err(format!(
                "the polynomial would have degree {}, above {}",
                td, MAX_DEG
            ));
        }
        let mut acc = RPoly::constant(self.ring.int(BigInt::one()));
        let mut base = self.clone();
        let mut e = e.clone();
        while !e.is_zero() {
            if e.is_odd() {
                acc = acc.mul(&base)?;
            }
            e >>= 1;
            if !e.is_zero() {
                base = base.mul(&base)?;
            }
        }
        Ok(acc)
    }

    pub fn total_degree(&self) -> u64 {
        self.terms
            .keys()
            .map(|e| e.iter().map(|&k| k as u64).sum::<u64>())
            .max()
            .unwrap_or(0)
    }
    pub fn degree_in(&self, x: &str) -> u64 {
        match self.vars.iter().position(|v| v == x) {
            Some(i) => self.terms.keys().map(|e| e[i] as u64).max().unwrap_or(0),
            None => 0,
        }
    }

    /// d/dx, coefficient by coefficient
    pub fn deriv(&self, x: &str) -> RPoly {
        let Some(i) = self.vars.iter().position(|v| v == x) else {
            return RPoly::zero(&self.ring);
        };
        let t = self
            .terms
            .iter()
            .filter(|(e, _)| e[i] > 0)
            .map(|(e, c)| {
                let mut f = e.clone();
                f[i] -= 1;
                (f, c.mul(&self.ring.int(BigInt::from(e[i]))))
            })
            .collect();
        RPoly::normal(&self.ring, self.vars.clone(), t)
    }

    /// Put values in for variables, all at once
    pub fn subs(&self, map: &[(String, RPoly)]) -> R<RPoly> {
        let mut acc = RPoly::zero(&self.ring);
        for (e, c) in &self.terms {
            let mut t = RPoly::constant(c.clone());
            for (i, &k) in e.iter().enumerate() {
                if k == 0 {
                    continue;
                }
                let x = &self.vars[i];
                let base = match map.iter().find(|(n, _)| n == x) {
                    Some((_, v)) => v.clone(),
                    None => RPoly::var(&self.ring, x),
                };
                t = t.mul(&base.pow(&BigInt::from(k))?)?;
            }
            acc = acc.add(&t)?;
        }
        Ok(acc)
    }

    /// Coefficients in x, low to high, each a polynomial in the other variables
    pub fn coeffs_in(&self, x: &str) -> Vec<RPoly> {
        let n = self.degree_in(x) as usize;
        let Some(i) = self.vars.iter().position(|v| v == x) else {
            return vec![self.clone()];
        };
        let mut out: Vec<BTreeMap<Vec<u32>, Elem>> = vec![BTreeMap::new(); n + 1];
        for (e, c) in &self.terms {
            let mut f = e.clone();
            let k = f[i] as usize;
            f[i] = 0;
            out[k].insert(f, c.clone());
        }
        out.into_iter()
            .map(|t| RPoly::normal(&self.ring, self.vars.clone(), t))
            .collect()
    }

    /// Dense coefficients, low to high, when x is the only variable
    pub fn dense(&self, x: &str) -> Option<Vec<Elem>> {
        if self.vars.iter().any(|v| v != x) {
            return None;
        }
        Some(
            self.coeffs_in(x)
                .iter()
                .map(|c| c.as_const().unwrap())
                .collect(),
        )
    }
    pub fn from_dense(ring: &Rc<Ring>, x: &str, v: &[Elem]) -> RPoly {
        let t = v
            .iter()
            .enumerate()
            .map(|(k, c)| (vec![k as u32], c.clone()))
            .collect();
        RPoly::normal(ring, vec![x.to_string()], t)
    }

    /// Division with remainder by a divisor in one variable whose leading
    /// coefficient is a unit
    pub fn divrem(&self, d: &RPoly) -> R<(RPoly, RPoly)> {
        self.same(d)?;
        if let Some(c) = d.as_const() {
            let inv = c.inv()?;
            return Ok((self.scale(&inv), RPoly::zero(&self.ring)));
        }
        if d.vars.len() != 1 {
            return Err(format!(
                "division by {}: the divisor must be a polynomial in one variable",
                d.text()
            ));
        }
        let x = d.vars[0].clone();
        let dc = d.dense(&x).unwrap();
        let n = dc.len() - 1;
        let lc = dc[n].clone();
        let linv = lc.inv().map_err(|_| {
            format!(
                "division by {}: its leading coefficient {} is not a unit of {}",
                d.text(),
                lc.text(),
                self.ring.name()
            )
        })?;
        let mut rem = self.clone();
        let mut quo = RPoly::zero(&self.ring);
        let xv = RPoly::var(&self.ring, &x);
        loop {
            let k = rem.degree_in(&x) as usize;
            if rem.is_zero() || k < n {
                break;
            }
            let top = rem.coeffs_in(&x).pop().unwrap();
            let t = top.scale(&linv).mul(&xv.pow(&BigInt::from(k - n))?)?;
            quo = quo.add(&t)?;
            rem = rem.sub(&t.mul(d)?)?;
        }
        Ok((quo, rem))
    }

    /// Exact division, or an error when the divisor leaves a remainder
    pub fn div(&self, d: &RPoly) -> R<RPoly> {
        let (q, r) = self.divrem(d)?;
        if !r.is_zero() {
            return Err(format!(
                "{} does not divide {} over {} (remainder {}); a fraction of polynomials has no value in the ring: polydiv(f, g) gives quotient and remainder, quotientring(g, x, R) computes modulo g",
                d.text(),
                self.text(),
                self.ring.name(),
                r.text()
            ));
        }
        Ok(q)
    }

    /// The polynomial with each coefficient written as an integer (zmod, gf(p))
    /// or a polynomial in a (gf(p^k))
    pub fn lift(&self) -> Expr {
        use crate::build::*;
        let mut ts: Vec<(&Vec<u32>, &Elem)> = self.terms.iter().collect();
        // highest total degree first
        ts.sort_by(|a, b| {
            let da: u32 = a.0.iter().sum();
            let db: u32 = b.0.iter().sum();
            db.cmp(&da).then(b.0.cmp(a.0))
        });
        let terms: Vec<Expr> = ts
            .into_iter()
            .map(|(e, c)| {
                let mut fs = vec![c.lift()];
                for (i, &k) in e.iter().enumerate() {
                    match k {
                        0 => {}
                        1 => fs.push(Expr::sym(&self.vars[i])),
                        _ => fs.push(pow(Expr::sym(&self.vars[i]), Expr::int(k as i128))),
                    }
                }
                mul(fs)
            })
            .collect();
        if terms.is_empty() {
            Expr::zero()
        } else {
            add(terms)
        }
    }

    pub fn text(&self) -> String {
        let size = if self.ring.gf {
            self.ring.size()
        } else {
            self.ring.n.clone()
        };
        format!(
            "{}({}, {})",
            if self.ring.gf { "gf" } else { "zmod" },
            size,
            crate::print::show(&self.lift())
        )
    }
}

pub fn as_poly(e: &Expr) -> Option<&RPoly> {
    match e {
        Expr::Obj(o) => match &**o {
            Obj::RPoly(p) => Some(p),
            _ => None,
        },
        _ => None,
    }
}

/// A polynomial as a value: a constant becomes a ring element
pub fn value(p: RPoly) -> Expr {
    match p.as_const() {
        Some(c) => ff::value(c),
        None => Expr::Obj(Rc::new(Obj::RPoly(p))),
    }
}

/// The ring an element or polynomial lives in
pub fn ring_of(e: &Expr) -> Option<Rc<Ring>> {
    ff::as_elem(e)
        .map(|x| x.ring.clone())
        .or_else(|| as_poly(e).map(|p| p.ring.clone()))
}

/// Moving an element from zmod(m) to zmod(n) is reducing mod n, allowed when n divides m
fn reduce_elem(r: &Rc<Ring>, x: &Elem, explicit: bool) -> R<Elem> {
    if x.ring == *r {
        return Ok(x.clone());
    }
    if explicit && x.ring.k == 1 && r.k == 1 && (&x.ring.n % &r.n).is_zero() {
        return Ok(r.int(x.v.first().cloned().unwrap_or_default()));
    }
    let why = if explicit && x.ring.k == 1 && r.k == 1 {
        format!(
            "; a value moves from zmod(m) to zmod(n) only when n divides m, and {} does not divide {}",
            r.n, x.ring.n
        )
    } else if explicit {
        String::new()
    } else {
        format!("; write {}(...) to reduce it on purpose", r.name())
    };
    Err(format!(
        "{} is in {}, not {}{}",
        x.text(),
        x.ring.name(),
        r.name(),
        why
    ))
}

fn bad(r: &Rc<Ring>, e: &Expr) -> String {
    format!(
        "{}: can't bring {} into the ring; only numbers, letters, + - * / and whole-number powers have a meaning there",
        r.name(),
        crate::print::show(e)
    )
}

/// A whole-number exponent (never reduced in the ring)
pub fn exponent(e: &Expr) -> R<BigInt> {
    if ff::as_elem(e).is_some() || as_poly(e).is_some() {
        return Err(format!(
            "the exponent {} is a ring element; an exponent counts repetitions, so it must be a whole number (use lift(...) to turn an element into one)",
            crate::print::show(e)
        ));
    }
    e.num()
        .filter(|n| n.is_integer())
        .and_then(|n| n.as_bigint())
        .ok_or_else(|| {
            format!(
                "an exponent must be a whole number, got {}",
                crate::print::show(e)
            )
        })
}

/// A scalar value as a polynomial over r. `explicit` allows reducing from a
/// ring whose modulus is a multiple (zmod(15) to zmod(5)), as R(x) does.
pub fn to_poly(r: &Rc<Ring>, e: &Expr, explicit: bool) -> R<RPoly> {
    if let Some(x) = ff::as_elem(e) {
        return Ok(RPoly::constant(reduce_elem(r, x, explicit)?));
    }
    if let Some(p) = as_poly(e) {
        if p.ring == *r {
            return Ok(p.clone());
        }
        let t = p
            .terms
            .iter()
            .map(|(k, c)| Ok((k.clone(), reduce_elem(r, c, explicit)?)))
            .collect::<R<BTreeMap<_, _>>>()?;
        return Ok(RPoly::normal(r, p.vars.clone(), t));
    }
    let rec = |x: &Expr| to_poly(r, x, explicit);
    match e {
        Expr::Num(n) => {
            if !n.is_exact() {
                return Err(format!(
                    "{}: the decimal {} has no exact value in the ring; write a whole number or a fraction such as 1/2",
                    r.name(),
                    crate::print::show(e)
                ));
            }
            Ok(RPoly::constant(r.from_expr(e)?))
        }
        Expr::Sym(s) if r.k > 1 && s == "a" => Ok(RPoly::constant(r.a())),
        Expr::Sym(s) => Ok(RPoly::var(r, s)),
        Expr::Add(v) => {
            let mut acc = RPoly::zero(r);
            for t in v {
                acc = acc.add(&rec(t)?)?;
            }
            Ok(acc)
        }
        Expr::Mul(v) => {
            let mut acc = RPoly::constant(r.int(BigInt::one()));
            for t in v {
                // a negative power in a product is a division
                if let Expr::Pow(b, k) = t {
                    if let Some(k) = k.num().filter(|n| n.is_integer() && n.is_negative()) {
                        let d = rec(b)?.pow(&-k.as_bigint().unwrap())?;
                        acc = acc.div(&d)?;
                        continue;
                    }
                }
                acc = acc.mul(&rec(t)?)?;
            }
            Ok(acc)
        }
        Expr::Pow(b, k) => {
            let k = exponent(k)?;
            let b = rec(b)?;
            if k.is_negative() {
                let one = RPoly::constant(r.int(BigInt::one()));
                return one.div(&b.pow(&-k)?);
            }
            b.pow(&k)
        }
        Expr::Held(op, v) => {
            let args = v.iter();
            match (op, v.as_slice()) {
                (Hop::Add, _) => {
                    let mut acc = RPoly::zero(r);
                    for t in args {
                        acc = acc.add(&rec(t)?)?;
                    }
                    Ok(acc)
                }
                (Hop::Mul | Hop::EMul, _) => {
                    let mut acc = RPoly::constant(r.int(BigInt::one()));
                    for t in args {
                        acc = acc.mul(&rec(t)?)?;
                    }
                    Ok(acc)
                }
                (Hop::Sub, [a, b]) => rec(a)?.sub(&rec(b)?),
                (Hop::Neg, [a]) => Ok(rec(a)?.neg()),
                (Hop::Div | Hop::EDiv, [a, b]) => rec(a)?.div(&rec(b)?),
                (Hop::Pow | Hop::EPow, [a, b]) => {
                    let k = exponent(b)?;
                    let a = rec(a)?;
                    if k.is_negative() {
                        let one = RPoly::constant(r.int(BigInt::one()));
                        return one.div(&a.pow(&-k)?);
                    }
                    a.pow(&k)
                }
                _ => Err(bad(r, e)),
            }
        }
        _ => Err(bad(r, e)),
    }
}

/// R(value): numbers, letters, matrices and lists brought into r
pub fn to_ring(r: &Rc<Ring>, e: &Expr) -> R<Expr> {
    match e {
        Expr::Matrix(m) => Ok(Expr::Matrix(
            m.iter()
                .map(|row| {
                    row.iter()
                        .map(|x| Ok(value(to_poly(r, x, true)?)))
                        .collect::<R<Vec<_>>>()
                })
                .collect::<R<Vec<_>>>()?,
        )),
        Expr::Obj(o) if matches!(&**o, Obj::List(_)) => {
            let Obj::List(v) = &**o else { unreachable!() };
            Ok(Expr::Obj(Rc::new(Obj::List(
                v.iter().map(|x| to_ring(r, x)).collect::<R<Vec<_>>>()?,
            ))))
        }
        _ => Ok(value(to_poly(r, e, true)?)),
    }
}

/// Is this a value that arithmetic with a ring element can take in (a
/// polynomial with exact coefficients)?
fn polyish(e: &Expr) -> bool {
    match e {
        Expr::Num(n) => n.is_exact(),
        Expr::Sym(_) => true,
        Expr::Add(v) | Expr::Mul(v) => v.iter().all(polyish),
        Expr::Pow(b, k) => polyish(b) && k.num().is_some_and(|n| n.is_integer()),
        Expr::Obj(_) => ff::as_elem(e).is_some() || as_poly(e).is_some(),
        _ => false,
    }
}

/// Should eval::arith send a and b here? (a polynomial over a ring on one
/// side, or a ring element meeting a letter)
pub fn claims(a: &Expr, b: &Expr) -> bool {
    if matches!(a, Expr::Matrix(_)) || matches!(b, Expr::Matrix(_)) {
        return false;
    }
    if as_poly(a).is_some() || as_poly(b).is_some() {
        return true;
    }
    (ff::as_elem(a).is_some()
        && !matches!(b, Expr::Num(_))
        && ff::as_elem(b).is_none()
        && polyish(b))
        || (ff::as_elem(b).is_some()
            && !matches!(a, Expr::Num(_))
            && ff::as_elem(a).is_none()
            && polyish(a))
}

/// Arithmetic with a polynomial over a ring on one side
pub fn arith(op: Op, a: &Expr, b: &Expr) -> R<Expr> {
    let r = ring_of(a).or_else(|| ring_of(b)).unwrap();
    if matches!(op, Op::Pow | Op::EPow) {
        let k = exponent(b)?;
        return Ok(value(to_poly(&r, a, false)?.pow(&k)?));
    }
    let (x, y) = (to_poly(&r, a, false)?, to_poly(&r, b, false)?);
    Ok(value(match op {
        Op::Add => x.add(&y)?,
        Op::Sub => x.sub(&y)?,
        Op::Mul | Op::EMul => x.mul(&y)?,
        Op::Div | Op::EDiv => x.div(&y)?,
        _ => return Err("not an arithmetic operation for polynomials over a ring".into()),
    }))
}

/// a == b when a side is a polynomial over a ring
pub fn equal(a: &Expr, b: &Expr) -> R<bool> {
    let r = ring_of(a).or_else(|| ring_of(b)).unwrap();
    match (to_poly(&r, a, false), to_poly(&r, b, false)) {
        (Ok(x), Ok(y)) => Ok(x.sub(&y)?.is_zero()),
        _ => Ok(false),
    }
}

// ---------- univariate algorithms ----------

/// monic gcd over a field, in one variable
pub fn gcd(a: &RPoly, b: &RPoly, x: &str) -> R<RPoly> {
    if !a.ring.is_field() {
        return Err(format!(
            "gcd: {} is not a field, so polynomial gcds need not exist or be unique; use a prime modulus or gf(q)",
            a.ring.name()
        ));
    }
    let (mut u, mut v) = (a.clone(), b.clone());
    while !v.is_zero() {
        let r = u.divrem(&v)?.1;
        u = v;
        v = r;
    }
    if u.is_zero() {
        return Ok(u);
    }
    let lc = u
        .coeffs_in(x)
        .pop()
        .unwrap()
        .as_const()
        .unwrap_or_else(|| u.zero_elem());
    if lc.is_zero() {
        return Ok(u);
    }
    Ok(u.scale(&lc.inv()?))
}

/// Roots in the ring of a polynomial in one variable
pub fn roots(f: &RPoly, x: &str) -> R<Vec<Elem>> {
    let r = &f.ring;
    let c = f
        .dense(x)
        .ok_or_else(|| format!("solve: {} has variables other than {}", f.text(), x))?;
    if f.is_zero() {
        return Err(format!(
            "solve: the polynomial is 0, so every element of {} is a root",
            r.name()
        ));
    }
    if r.k == 1 {
        let ints: Vec<BigInt> = c
            .iter()
            .map(|e| e.v.first().cloned().unwrap_or_default())
            .collect();
        let s = crate::modsolve::solve(&ints, &r.n)?;
        return Ok(s.roots.iter().map(|v| r.int(v.clone())).collect());
    }
    crate::fmat::roots(&c, r)
}

/// Irreducible factors over gf(p), with multiplicities
pub fn factor(f: &RPoly, x: &str) -> R<(Elem, Vec<(RPoly, u32)>)> {
    let r = &f.ring;
    if !(r.gf || r.is_field()) || r.k > 1 {
        return Err(format!(
            "factor: polynomials factor uniquely over a prime field gf(p); {} is {}",
            r.name(),
            if r.k > 1 {
                "a field with p^k elements, which factor does not handle yet"
            } else {
                "not a field, so a factorization need not be unique"
            }
        ));
    }
    let p =
        r.n.to_u64()
            .filter(|&p| p < (1u64 << 31))
            .ok_or("factor: the prime must be below 2^31")?;
    let c = f
        .dense(x)
        .ok_or_else(|| format!("factor: {} has variables other than {}", f.text(), x))?;
    if c.len() < 2 {
        return Ok((
            c.first().cloned().unwrap_or_else(|| r.int(BigInt::zero())),
            vec![],
        ));
    }
    let ints: Vec<BigInt> = c
        .iter()
        .map(|e| e.v.first().cloned().unwrap_or_default())
        .collect();
    let (lc, fs) =
        crate::algfactor::factor_mod_p(&ints, p).ok_or("factor: the factorization mod p failed")?;
    Ok((
        r.int(BigInt::from(lc)),
        fs.into_iter()
            .map(|(g, m)| {
                let es: Vec<Elem> = g.into_iter().map(|v| r.int(BigInt::from(v))).collect();
                (RPoly::from_dense(r, x, &es), m)
            })
            .collect(),
    ))
}

/// Hensel: lift a simple root r of f mod p^j to a root mod p^k
pub fn hensel(f: &[BigInt], root: &Elem, k: u32) -> R<Elem> {
    let n = &root.ring.n;
    if root.ring.k != 1 {
        return Err("hensel: the root must be an element of zmod(p) or zmod(p^j)".into());
    }
    let fac = crate::numtheory::factorize(n)?;
    let [(p, j)] = fac.as_slice() else {
        return Err(format!(
            "hensel: the root's modulus {} must be a prime power p^j",
            n
        ));
    };
    if k < *j {
        return Err(format!(
            "hensel: the root is already known mod {}^{}; ask for k ≥ {}",
            p, j, j
        ));
    }
    let ev = |x: &BigInt, m: &BigInt| -> BigInt {
        f.iter()
            .rev()
            .fold(BigInt::zero(), |acc, c| (acc * x + c).mod_floor(m))
    };
    let df: Vec<BigInt> = f
        .iter()
        .enumerate()
        .skip(1)
        .map(|(i, c)| c * BigInt::from(i))
        .collect();
    let mut x = root.v.first().cloned().unwrap_or_default();
    if !ev(&x, n).is_zero() {
        return Err(format!(
            "hensel: {} is not a root of the polynomial mod {}",
            root.text(),
            n
        ));
    }
    let d = df
        .iter()
        .rev()
        .fold(BigInt::zero(), |acc, c| (acc * &x + c).mod_floor(p));
    if d.is_zero() {
        return Err(format!(
            "hensel: the derivative vanishes at {} mod {}, so the root is not simple and Newton's step can't divide by it",
            x, p
        ));
    }
    let dinv = crate::numtheory::modinv(&d, p).unwrap();
    let target = num_traits::pow(p.clone(), k as usize);
    let mut m = n.clone();
    while m < target {
        m = (&m * p).min(target.clone());
        // x <- x - f(x) / f'(x0), the inverse of f'(x) mod p is enough one digit at a time
        x = (&x - ev(&x, &m) * &dinv).mod_floor(&m);
    }
    Ok(ff::zmod(&target)?.int(x))
}
