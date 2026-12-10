//! Commands on polynomials over a finite ring (src/rpoly.rs): subs, degree,
//! d/deriv, coeff, gcd, factor, solve, polydiv, lift, and hensel.

use crate::eval::Session;
use crate::expr::{Expr, Obj};
use crate::ffield as ff;
use crate::parser::{Node, Op};
use crate::rpoly::{self as rp, RPoly};
use num_bigint::BigInt;
use std::rc::Rc;

type R<T> = Result<T, String>;

const NAMES: &[&str] = &[
    "subs", "degree", "d", "deriv", "diff", "coeff", "gcd", "factor", "solve", "polydiv", "lift",
];

fn name_of(n: &Node, what: &str) -> R<String> {
    match n {
        Node::Ident(s) => Ok(s.clone()),
        _ => Err(format!("{}: expected a variable name", what)),
    }
}

/// a matrix with a polynomial over a ring among its entries
fn poly_matrix(v: &Expr) -> bool {
    matches!(v, Expr::Matrix(m) if crate::pmat::ring_of(m).ok().flatten().is_some())
}

fn list(v: Vec<Expr>) -> Expr {
    Expr::Obj(Rc::new(Obj::List(v)))
}

impl Session {
    /// Is this node, without working it out, a polynomial over a ring? (a
    /// variable that holds one, or R(...) for a ring R)
    fn rpoly_node(&mut self, n: &Node) -> Option<Expr> {
        match n {
            Node::Ident(s) => {
                let v = self.vars.get(s)?;
                (rp::as_poly(v).is_some() || poly_matrix(v)).then(|| v.clone())
            }
            Node::Call(g, _) if self.vars.get(g).is_some_and(|v| ff::as_ring(v).is_some()) => {
                let v = self.eval(n).ok()?;
                (rp::as_poly(&v).is_some() || poly_matrix(&v)).then_some(v)
            }
            Node::Bin(Op::Eq, l, r) => {
                let a = self.rpoly_node(l);
                let b = if a.is_none() {
                    self.rpoly_node(r)
                } else {
                    None
                };
                let (a, b) = match (a, b) {
                    (Some(a), _) => (a, self.eval(r).ok()?),
                    (None, Some(b)) => (self.eval(l).ok()?, b),
                    _ => return None,
                };
                crate::eval::arith(Op::Sub, a, b).ok()
            }
            // an expression built from ring values: p + q, R(..)*x
            _ if self.mentions_ring(n) => {
                let v = self.eval(n).ok()?;
                (rp::as_poly(&v).is_some() || poly_matrix(&v)).then_some(v)
            }
            _ => None,
        }
    }

    /// Does the node use a ring, a ring element or a polynomial over a ring?
    fn mentions_ring(&self, n: &Node) -> bool {
        let ringy = |s: &str| {
            matches!(s, "zmod" | "gf")
                || self.vars.get(s).is_some_and(|v| {
                    rp::as_poly(v).is_some()
                        || ff::as_ring(v).is_some()
                        || ff::as_elem(v).is_some()
                        || matches!(v, Expr::Matrix(m) if m.iter().flatten().any(|e| rp::ring_of(e).is_some()))
                })
        };
        match n {
            Node::Ident(s) => ringy(s),
            Node::Call(s, args) => ringy(s) || args.iter().any(|a| self.mentions_ring(a)),
            Node::Bin(_, a, b) => self.mentions_ring(a) || self.mentions_ring(b),
            Node::Neg(a) | Node::Transpose(a) => self.mentions_ring(a),
            Node::Pick(a, args) | Node::Index(a, args) => {
                self.mentions_ring(a) || args.iter().any(|x| self.mentions_ring(x))
            }
            _ => false,
        }
    }

    /// Some(result) when f is a command that a polynomial over a ring answers
    pub(crate) fn rpoly_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        if !NAMES.contains(&f) || args.is_empty() {
            return None;
        }
        if self.vars.contains_key(f) || self.funcs.contains_key(f) || self.procs.contains_key(f) {
            return None;
        }
        let first = self.rpoly_node(&args[0]);
        // gcd(g, p) with the polynomial second
        let (p, rest) = match first {
            Some(p) => (p, &args[1..]),
            None if f == "gcd" && args.len() == 2 => {
                let p = self
                    .rpoly_node(&args[1])
                    .filter(|v| rp::as_poly(v).is_some())?;
                let q = match self.eval(&args[0]) {
                    Ok(q) => q,
                    Err(e) => return Some(Err(e)),
                };
                return Some(self.rpoly_gcd(&p, &q));
            }
            None => return None,
        };
        if let Expr::Matrix(m) = &p {
            // entry by entry
            if !matches!(f, "subs" | "d" | "deriv" | "diff" | "lift") {
                return None;
            }
            let r = crate::pmat::ring_of(m).ok()??;
            let mut out = vec![];
            for row in m {
                let mut o = vec![];
                for e in row {
                    let q = match rp::to_poly(&r, e, false) {
                        Ok(q) => q,
                        Err(e) => return Some(Err(e)),
                    };
                    match self.rpoly_cmd(f, &q, rest) {
                        Ok(v) => o.push(v),
                        Err(e) => return Some(Err(e)),
                    }
                }
                out.push(o);
            }
            return Some(Ok(Expr::Matrix(out)));
        }
        let p = rp::as_poly(&p).unwrap().clone();
        Some(self.rpoly_cmd(f, &p, rest))
    }

    fn rpoly_var(&self, p: &RPoly, x: Option<&Node>, what: &str) -> R<String> {
        match x {
            Some(n) => name_of(n, what),
            None if p.vars.len() == 1 => Ok(p.vars[0].clone()),
            None => Err(format!(
                "{}: {} has the variables {}; say which one",
                what,
                p.text(),
                p.vars.join(", ")
            )),
        }
    }

    fn rpoly_gcd(&mut self, p: &Expr, q: &Expr) -> R<Expr> {
        let p = rp::as_poly(p).unwrap();
        let q = rp::to_poly(&p.ring, q, false)?;
        let x = self.rpoly_var(p, None, "gcd")?;
        let g = rp::gcd(p, &q, &x)?;
        self.note(format!(
            "The monic greatest common divisor over {}, found by Euclid's algorithm: divide, keep the remainder, repeat until it is 0.",
            p.ring.name()
        ));
        Ok(rp::value(g))
    }

    fn rpoly_cmd(&mut self, f: &str, p: &RPoly, rest: &[Node]) -> R<Expr> {
        let r = p.ring.clone();
        match f {
            "subs" => {
                let [names, vals] = rest else {
                    return Err("usage: subs(p, x, v) or subs(p, [x y], [v w])".into());
                };
                let names: Vec<String> = match names {
                    Node::Matrix(rows) => rows
                        .iter()
                        .flatten()
                        .map(|n| name_of(n, "subs"))
                        .collect::<R<_>>()?,
                    n => vec![name_of(n, "subs")?],
                };
                let v = self.eval(vals)?;
                let vs: Vec<Expr> = match &v {
                    Expr::Matrix(m)
                        if names.len() > 1 || m.len() * m.first().map_or(0, |r| r.len()) == 1 =>
                    {
                        m.iter().flatten().cloned().collect()
                    }
                    Expr::Obj(o) if matches!(&**o, Obj::List(_)) => {
                        let Obj::List(l) = &**o else { unreachable!() };
                        l.clone()
                    }
                    other => vec![other.clone()],
                };
                if vs.len() != names.len() {
                    return Err(format!(
                        "subs: {} names but {} values",
                        names.len(),
                        vs.len()
                    ));
                }
                let map = names
                    .into_iter()
                    .zip(vs.iter())
                    .map(|(n, v)| Ok((n, rp::to_poly(&r, v, false)?)))
                    .collect::<R<Vec<_>>>()?;
                let out = p.subs(&map)?;
                self.note(format!(
                    "The values were put in and the result worked out in {}.",
                    r.name()
                ));
                Ok(rp::value(out))
            }
            "degree" => {
                let d = match rest {
                    [] => p.total_degree(),
                    [x] => p.degree_in(&name_of(x, "degree")?),
                    _ => return Err("usage: degree(p) or degree(p, x)".into()),
                };
                Ok(Expr::int(d as i128))
            }
            "d" | "deriv" | "diff" => {
                let x = match rest {
                    [x] => name_of(x, f)?,
                    [] => self.rpoly_var(p, None, f)?,
                    _ => return Err(format!("usage: {}(p, x)", f)),
                };
                Ok(rp::value(p.deriv(&x)))
            }
            "coeff" => {
                let [x, k] = rest else {
                    return Err("usage: coeff(p, x, k): the coefficient of x^k".into());
                };
                let x = name_of(x, "coeff")?;
                let k = self.eval(k)?;
                let k = k
                    .num()
                    .filter(|n| n.is_integer() && !n.is_negative())
                    .and_then(|n| n.as_bigint())
                    .and_then(|n| usize::try_from(n).ok())
                    .ok_or("coeff: k must be a whole number")?;
                let cs = p.coeffs_in(&x);
                Ok(rp::value(
                    cs.get(k).cloned().unwrap_or_else(|| RPoly::zero(&r)),
                ))
            }
            "gcd" => {
                let [q] = rest else {
                    return Err("usage: gcd(p, q)".into());
                };
                let q = self.eval(q)?;
                self.rpoly_gcd(&rp::value(p.clone()), &q)
            }
            "lift" => {
                if !rest.is_empty() {
                    return Err("usage: lift(p)".into());
                }
                self.note(format!(
                    "The same polynomial with every coefficient written as {} instead of an element of {}.",
                    if r.k > 1 { "a polynomial in a" } else { "a whole number from 0 up" },
                    r.name()
                ));
                Ok(p.lift())
            }
            "polydiv" => {
                let q = match rest {
                    [q] | [q, _] => self.eval(q)?,
                    _ => return Err("usage: polydiv(p, q) gives {quotient, remainder} with p = quotient*q + remainder".into()),
                };
                let q = rp::to_poly(&r, &q, false)?;
                let (qu, re) = p.divrem(&q)?;
                self.note(format!(
                    "Long division over {}: p = quotient*q + remainder, with the remainder of lower degree than q.",
                    r.name()
                ));
                Ok(list(vec![rp::value(qu), rp::value(re)]))
            }
            "factor" => {
                if !rest.is_empty() {
                    return Err("usage: factor(p)".into());
                }
                let x = self.rpoly_var(p, None, "factor")?;
                let (lc, fs) = rp::factor(p, &x)?;
                let mut parts = vec![];
                if !lc.is_one() || fs.is_empty() {
                    parts.push(ff::value(lc.clone()));
                }
                for (g, m) in &fs {
                    let g = rp::value(g.clone());
                    parts.push(if *m == 1 {
                        g
                    } else {
                        Expr::Pow(Box::new(g), Box::new(Expr::int(*m as i128)))
                    });
                }
                self.note(format!(
                    "Irreducible factors over {}, each monic (leading coefficient 1){}; multiplying them back gives the polynomial.",
                    r.name(),
                    if lc.is_one() { "" } else { ", after the leading coefficient" }
                ));
                Ok(if parts.len() == 1 {
                    parts.pop().unwrap()
                } else {
                    Expr::Mul(parts)
                })
            }
            "solve" => {
                let x =
                    match rest {
                        [x] => name_of(x, "solve")?,
                        [] => self.rpoly_var(p, None, "solve")?,
                        _ => return Err(
                            "usage: solve(p, x) or solve(p == q, x) for a polynomial over a ring"
                                .into(),
                        ),
                    };
                let roots = rp::roots(p, &x)?;
                if r.k == 1 {
                    let c: Vec<BigInt> = p
                        .dense(&x)
                        .unwrap()
                        .iter()
                        .map(|e| e.v.first().cloned().unwrap_or_default())
                        .collect();
                    if let Ok(t) = crate::modsolve::solve(&c, &r.n) {
                        let shown = crate::print::show(&p.lift());
                        let md = crate::modsolve::notes(&t, &shown, &x, self.teaching());
                        self.note(md);
                    }
                } else {
                    self.note(format!(
                        "Every element of {} was tried; {} of them make the polynomial 0.",
                        r.name(),
                        roots.len()
                    ));
                }
                Ok(Expr::Matrix(vec![
                    roots.into_iter().map(ff::value).collect(),
                ]))
            }
            _ => Err(format!("{}: not available for polynomials over a ring", f)),
        }
    }

    /// hensel(f, r, k): a root r of f mod p (or p^j) lifted to a root mod p^k
    pub(crate) fn hensel_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: hensel(f, r, k): lift a root r = zmod(p, ...) of the polynomial f to a root mod p^k";
        let [f, root, k] = args else {
            return Err(usage.into());
        };
        let fv = self.eval(f)?;
        let rv = self.eval(root)?;
        let kv = self.eval(k)?;
        let root = ff::as_elem(&rv).ok_or(usage)?.clone();
        let k = kv
            .num()
            .filter(|n| n.is_integer() && !n.is_negative())
            .and_then(|n| n.as_bigint())
            .and_then(|n| u32::try_from(n).ok())
            .ok_or("hensel: k must be a whole number")?;
        // the polynomial over the integers
        let ints: Vec<BigInt> = if let Some(p) = rp::as_poly(&fv) {
            // the coefficients must be known mod p^k, not only mod p
            let pk = num_traits::pow(
                crate::numtheory::factorize(&root.ring.n)?[0].0.clone(),
                k as usize,
            );
            if p.ring.k != 1 || !num_integer::Integer::is_multiple_of(&p.ring.n, &pk) {
                return Err(format!(
                    "hensel: {} only knows its coefficients mod {}, but lifting to mod {} needs them as whole numbers; give the polynomial with integer coefficients, such as lift(f) when that is meant",
                    p.text(),
                    p.ring.n,
                    pk
                ));
            }
            let x = self.rpoly_var(p, None, "hensel")?;
            p.dense(&x)
                .unwrap()
                .iter()
                .map(|e| e.v.first().cloned().unwrap_or_default())
                .collect()
        } else {
            let syms = fv.symbols();
            let [x] = syms.as_slice() else {
                return Err("hensel: f must be a polynomial in one variable".into());
            };
            let cs = crate::cas::poly_coeffs(&crate::calc::expand(&fv), x)
                .ok_or("hensel: f must be a polynomial with whole-number coefficients")?;
            cs.iter()
                .map(|c| {
                    crate::calc::simplify(c)
                        .num()
                        .filter(|n| n.is_integer())
                        .and_then(|n| n.as_bigint())
                        .ok_or_else(|| "hensel: f must have whole-number coefficients".to_string())
                })
                .collect::<R<_>>()?
        };
        let lifted = rp::hensel(&ints, &root, k)?;
        let p = crate::numtheory::factorize(&root.ring.n)?[0].0.clone();
        let md = if self.teaching() {
            format!(
                "Newton's method one digit in base {p} at a time: if f(x) = 0 mod {p}^i, then x - f(x)/f'(x) is a root mod {p}^(i+1), where 1/f'(x) is the inverse mod {p}. This works because f'(x) is not 0 mod {p} (a simple root). Each step keeps the earlier digits, so the lifted root reduces back to {}.",
                root.text()
            )
        } else {
            format!(
                "Hensel lifting: Newton steps mod {p}, {p}^2, ... up to {p}^{k}; the result reduces back to {}.",
                root.text()
            )
        };
        self.note(md);
        Ok(ff::value(lifted))
    }
}
