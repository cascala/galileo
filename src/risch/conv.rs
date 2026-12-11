//! Expressions to tower elements and back.
//!
//! Each exp(u) and log(v) met in the integrand becomes a new level unless it is
//! already expressible in the tower (the structure theorem): exp(2x) is t^2 when
//! exp(x) = t is there, log(x^2 - 1) is log(x - 1) + log(x + 1) when both are.
//! Sines, cosines and tangents become exponentials of i u; atan and atanh become
//! logarithms.

use super::field::*;
use super::tower::*;
use crate::build as eb;
use crate::expr::{Const, Expr, Func};
use crate::num::Number;

pub enum Stop {
    /// start over with this constant as a level below x
    Param(Expr),
    /// start over with exp(this) as an early exponential
    Base(Expr),
    Unk,
}

impl From<Unk> for Stop {
    fn from(_: Unk) -> Stop {
        Stop::Unk
    }
}

pub struct Builder<'a> {
    pub tw: Tower,
    x: &'a str,
    params: Vec<Expr>,
    /// constants that are not known to be transcendental (sqrt(2)): no proofs then
    pub safe: bool,
    /// the integrand was rewritten in exponentials and logarithms (trigonometric
    /// and hyperbolic functions, atan, atanh): the answer would not come back in
    /// the integrand's own terms
    pub rewritten: bool,
}

impl<'a> Builder<'a> {
    pub fn new(x: &'a str, params: &[Expr], bases: &[Expr]) -> Result<Builder<'a>, Stop> {
        let mut tw = Tower::new();
        for p in params {
            tw.push(Kind::Param, vec![], p.clone());
        }
        tw.push(Kind::X, vec![F::one()], Expr::sym(x));
        let mut b = Builder {
            tw,
            x,
            params: params.to_vec(),
            safe: params.iter().all(safe_constant),
            rewritten: false,
        };
        for e in bases {
            let u = b.conv(e)?;
            b.exp_of(&u)?;
        }
        Ok(b)
    }

    fn param(&mut self, e: &Expr) -> Result<F, Stop> {
        match self.params.iter().position(|p| p == e) {
            Some(i) => Ok(F::var(i)),
            None => Err(Stop::Param(e.clone())),
        }
    }

    pub fn conv(&mut self, e: &Expr) -> Result<F, Stop> {
        self.tw.tick(1)?;
        match e {
            Expr::Num(n) if n.is_exact() => Ok(F::C(G::rat(n.clone()))),
            Expr::Num(_) => Err(Stop::Unk),
            Expr::Const(Const::I) => Ok(F::C(G::i())),
            Expr::Const(_) => self.param(e),
            Expr::Sym(s) if s == self.x => Ok(F::var(self.tw.x)),
            Expr::Sym(_) => self.param(e),
            Expr::Add(ts) => {
                let mut s = F::zero();
                for t in ts {
                    s = add(&s, &self.conv(t)?);
                }
                Ok(s)
            }
            Expr::Mul(fs) => {
                let mut s = F::one();
                for t in fs {
                    s = mul(&s, &self.conv(t)?);
                }
                Ok(s)
            }
            Expr::Pow(b, p) => {
                if **b == Expr::Const(Const::E) {
                    let u = self.conv(p)?;
                    return self.exp_of(&u);
                }
                if let Some(n) = p.num().filter(|n| n.is_exact() && n.is_integer()) {
                    let k = n.as_int().filter(|k| k.abs() <= 64).ok_or(Stop::Unk)?;
                    let v = self.conv(b)?;
                    if v.is_zero() && k < 0 {
                        return Err(Stop::Unk);
                    }
                    return Ok(powi(&v, k as i64));
                }
                if !e.contains_sym(self.x) {
                    return self.param(e);
                }
                if let Expr::Pow(bb, q) = &**b {
                    if **bb == Expr::Const(Const::E) {
                        // (e^u)^p = e^(u p)
                        let u = self.conv(&eb::mul2((**q).clone(), (**p).clone()))?;
                        return self.exp_of(&u);
                    }
                }
                if p.contains_sym(self.x) || p.num().is_none() {
                    // b^p = exp(p log b)
                    let lb = self.conv(b)?;
                    let l = self.log_of(&lb, Some(b))?;
                    let pp = self.conv(p)?;
                    return self.exp_named(&mul(&pp, &l), Some(e));
                }
                Err(Stop::Unk) // an algebraic function such as sqrt(x)
            }
            Expr::Func(f, a) if e.contains_sym(self.x) => {
                let v = self.conv(a)?;
                let i = F::C(G::i());
                if *f != Func::Log {
                    self.rewritten = true;
                }
                match f {
                    Func::Log => self.log_of(&v, Some(a)),
                    Func::Sin | Func::Cos | Func::Tan => {
                        let w = self.exp_of(&mul(&i, &v))?;
                        let wi = inv(&w);
                        Ok(match f {
                            // (w - 1/w) / (2i)
                            Func::Sin => div(&sub(&w, &wi), &mul(&F::int(2), &i)),
                            Func::Cos => div(&add(&w, &wi), &F::int(2)),
                            // (w^2 - 1) / (i (w^2 + 1))
                            _ => {
                                let w2 = mul(&w, &w);
                                div(&sub(&w2, &F::one()), &mul(&i, &add(&w2, &F::one())))
                            }
                        })
                    }
                    Func::Sinh | Func::Cosh | Func::Tanh => {
                        let w = self.exp_of(&v)?;
                        let wi = inv(&w);
                        Ok(match f {
                            Func::Sinh => div(&sub(&w, &wi), &F::int(2)),
                            Func::Cosh => div(&add(&w, &wi), &F::int(2)),
                            _ => {
                                let w2 = mul(&w, &w);
                                div(&sub(&w2, &F::one()), &add(&w2, &F::one()))
                            }
                        })
                    }
                    Func::Atan => {
                        // (i/2) (log(1 - i v) - log(1 + i v))
                        let iv = mul(&i, &v);
                        let l1 = self.log_of(&sub(&F::one(), &iv), None)?;
                        let l2 = self.log_of(&add(&F::one(), &iv), None)?;
                        Ok(mul(&div(&i, &F::int(2)), &sub(&l1, &l2)))
                    }
                    Func::Atanh => {
                        let l1 = self.log_of(&add(&F::one(), &v), None)?;
                        let l2 = self.log_of(&sub(&F::one(), &v), None)?;
                        Ok(div(&sub(&l1, &l2), &F::int(2)))
                    }
                    _ => Err(Stop::Unk),
                }
            }
            Expr::Func(..) | Expr::Apply(..) if !e.contains_sym(self.x) => self.param(e),
            _ => Err(Stop::Unk),
        }
    }

    fn constant(&mut self, e: Expr) -> Result<F, Stop> {
        let e = crate::calc::simplify(&e);
        if let Some(n) = e.num().filter(|n| n.is_exact()) {
            return Ok(F::C(G::rat(n)));
        }
        self.param(&e)
    }

    pub fn exp_of(&mut self, u: &F) -> Result<F, Stop> {
        self.exp_named(u, None)
    }

    /// exp(u); a new level shows as `orig` (x^k rather than exp(k log(x)))
    fn exp_named(&mut self, u: &F, orig: Option<&Expr>) -> Result<F, Stop> {
        if u.is_zero() {
            return Ok(F::one());
        }
        if self.tw.is_const(u) {
            let e = eb::exp(self.to_expr(u));
            return self.constant(e);
        }
        let (lmons, emons) = self.tw.monomials(self.tw.lv.len() - 1);
        let mut cols = vec![];
        for &e in &emons {
            cols.push(self.tw.d(self.tw.exp_arg(e).unwrap()));
        }
        for &m in &lmons {
            cols.push(self.tw.d(&F::var(m)));
        }
        let du = self.tw.d(u);
        if let Some(k) = self.tw.relation(&du, &cols)? {
            let mut val = F::one();
            let mut c0 = u.clone();
            for (j, &e) in emons.iter().enumerate() {
                if k[j].is_zero() {
                    continue;
                }
                if !k[j].is_integer() {
                    let q = k[j].denom().ok_or(Stop::Unk)?;
                    let ue = self.to_expr(self.tw.exp_arg(e).unwrap());
                    return Err(Stop::Base(crate::calc::simplify(&eb::div(
                        ue,
                        Expr::Num(Number::int(q)),
                    ))));
                }
                let n = k[j].as_int().ok_or(Stop::Unk)? as i64;
                val = mul(&val, &powi(&F::var(e), n));
                c0 = sub(
                    &c0,
                    &mul(&F::C(G::rat(k[j].clone())), self.tw.exp_arg(e).unwrap()),
                );
            }
            for (j, &m) in lmons.iter().enumerate() {
                let kk = &k[emons.len() + j];
                if kk.is_zero() {
                    continue;
                }
                if !kk.is_integer() {
                    return Err(Stop::Unk); // a root: algebraic
                }
                let Kind::Log(v) = &self.tw.lv[m].kind else {
                    unreachable!()
                };
                val = mul(
                    &val,
                    &powi(&v.clone(), kk.as_int().ok_or(Stop::Unk)? as i64),
                );
                c0 = sub(&c0, &mul(&F::C(G::rat(kk.clone())), &F::var(m)));
            }
            if !self.tw.is_const(&c0) {
                return Err(Stop::Unk);
            }
            if !c0.is_zero() {
                let e = eb::exp(self.to_expr(&c0));
                val = mul(&val, &self.constant(e)?);
            }
            return Ok(val);
        }
        let expr = match orig {
            Some(e) => e.clone(),
            None => eb::exp(self.to_expr(u)),
        };
        let l = self
            .tw
            .push(Kind::Exp(u.clone()), vec![F::zero(), du], expr);
        Ok(F::var(l))
    }

    pub fn log_of(&mut self, v: &F, orig: Option<&Expr>) -> Result<F, Stop> {
        if v.is_zero() {
            return Err(Stop::Unk);
        }
        if self.tw.is_const(v) {
            if v.is_one() {
                return Ok(F::zero());
            }
            let e = eb::func(Func::Log, self.to_expr(v));
            return self.param(&crate::calc::simplify(&e));
        }
        let top = self.tw.lv.len() - 1;
        if let Some((elem, _, ks)) = self.tw.logs_coeffs(&[(F::one(), v.clone())], top, None)? {
            // log v = elem + constant: the constant from the contents
            let (lmons, _) = self.tw.monomials(top);
            let mut ws = vec![v.clone()];
            for &m in &lmons {
                if let Kind::Log(a) = &self.tw.lv[m].kind {
                    ws.push(a.clone());
                }
            }
            // coefficients of the log monomials in elem
            let mut c0 = F::zero();
            let cv = self.tw.content(v);
            if !cv.is_one() {
                let e = eb::func(Func::Log, self.to_expr(&cv));
                c0 = add(&c0, &self.constant(e)?);
            }
            for (j, (_, km)) in ks.iter().enumerate() {
                if km.is_zero() {
                    continue;
                }
                let cm = self.tw.content(&ws[j + 1]);
                if !cm.is_one() {
                    let e = eb::func(Func::Log, self.to_expr(&cm));
                    let lc = self.constant(e)?;
                    c0 = sub(&c0, &mul(km, &lc));
                }
            }
            return Ok(add(&elem, &c0));
        }
        let dv = div(&self.tw.d(v), v);
        let arg = match orig {
            Some(e) => e.clone(),
            None => self.to_expr(v),
        };
        let l = self
            .tw
            .push(Kind::Log(v.clone()), vec![dv], eb::func(Func::Log, arg));
        Ok(F::var(l))
    }

    pub fn to_expr(&self, a: &F) -> Expr {
        to_expr(&self.tw, a)
    }
}

/// constants that are safely transcendental and independent of each other
fn safe_constant(e: &Expr) -> bool {
    match e {
        Expr::Sym(_) => true,
        Expr::Const(_) => true,
        Expr::Func(Func::Log, a) => a.num().is_some_and(|n| n.is_exact() && !n.is_negative()),
        Expr::Pow(b, p) => **b == Expr::Const(Const::E) && p.num().is_some_and(|n| n.is_exact()),
        _ => false,
    }
}

pub fn to_expr(tw: &Tower, a: &F) -> Expr {
    match a {
        F::C(g) => eb::from_gauss(g.re.clone(), g.im.clone()),
        F::R(r) => {
            let v = &tw.lv[r.lv];
            let var = match v.kind {
                Kind::X => v.expr.clone(),
                _ => v.expr.clone(),
            };
            let pe = |p: &[F]| {
                eb::add(
                    p.iter()
                        .enumerate()
                        .filter(|(_, c)| !c.is_zero())
                        .map(|(i, c)| {
                            let ce = to_expr(tw, c);
                            match i {
                                0 => ce,
                                1 => eb::mul2(ce, var.clone()),
                                _ => eb::mul2(
                                    ce,
                                    eb::pow(var.clone(), Expr::Num(Number::int(i as i128))),
                                ),
                            }
                        })
                        .collect(),
                )
            };
            let n = pe(&r.n);
            if r.d.len() == 1 {
                n
            } else {
                eb::div(n, pe(&r.d))
            }
        }
    }
}

impl Tower {
    /// the constant content of an element (the product of its leading coefficients)
    pub fn content(&self, w: &F) -> F {
        match w.level() {
            Some(l) if l >= self.x => {
                let (n, _) = w.frac(l);
                self.content(&lc(&n))
            }
            _ => w.clone(),
        }
    }
}
