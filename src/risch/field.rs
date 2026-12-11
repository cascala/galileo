//! Exact arithmetic in a differential field tower Q(i)(c1..ck)(x)(t1)...(tn).
//!
//! An element is either a Gaussian rational or a fraction n/d of polynomials in
//! the variable of one level, with coefficients from the levels below. The
//! fraction is kept canonical: d monic, gcd(n, d) = 1, and an element that does
//! not involve its top variable is stored one level down. Two elements are equal
//! exactly when their representations are, so zero tests are structural.

use crate::num::Number;
use std::rc::Rc;

/// a Gaussian rational re + im i
#[derive(Clone, Debug, PartialEq)]
pub struct G {
    pub re: Number,
    pub im: Number,
}

impl G {
    pub fn new(re: Number, im: Number) -> G {
        G { re, im }
    }
    pub fn int(n: i128) -> G {
        G::new(Number::int(n), Number::zero())
    }
    pub fn rat(n: Number) -> G {
        G::new(n, Number::zero())
    }
    pub fn i() -> G {
        G::new(Number::zero(), Number::one())
    }
    pub fn is_zero(&self) -> bool {
        self.re.is_zero() && self.im.is_zero()
    }
    pub fn is_one(&self) -> bool {
        self.re.is_one() && self.im.is_zero()
    }
    pub fn add(&self, o: &G) -> G {
        G::new(self.re.add(&o.re), self.im.add(&o.im))
    }
    pub fn sub(&self, o: &G) -> G {
        G::new(self.re.sub(&o.re), self.im.sub(&o.im))
    }
    pub fn neg(&self) -> G {
        G::new(self.re.neg(), self.im.neg())
    }
    pub fn mul(&self, o: &G) -> G {
        if self.im.is_zero() && o.im.is_zero() {
            return G::rat(self.re.mul(&o.re));
        }
        G::new(
            self.re.mul(&o.re).sub(self.im.mul(&o.im)),
            self.re.mul(&o.im).add(self.im.mul(&o.re)),
        )
    }
    pub fn conj(&self) -> G {
        G::new(self.re.clone(), self.im.neg())
    }
    pub fn inv(&self) -> G {
        if self.im.is_zero() {
            return G::rat(self.re.recip().expect("division by zero"));
        }
        let n = self.re.mul(&self.re).add(self.im.mul(&self.im));
        G::new(
            self.re.div(&n).expect("division by zero"),
            self.im.neg().div(&n).expect("division by zero"),
        )
    }
    /// the value as an integer, when it is one
    pub fn as_int(&self) -> Option<i128> {
        if self.im.is_zero() && self.re.is_integer() {
            self.re.as_int()
        } else {
            None
        }
    }
    pub fn to_c(&self) -> C {
        C::new(self.re.to_f64(), self.im.to_f64())
    }
}

/// a complex float, for numeric probes
#[derive(Clone, Copy, Debug)]
pub struct C {
    pub re: f64,
    pub im: f64,
}

impl C {
    pub fn new(re: f64, im: f64) -> C {
        C { re, im }
    }
    pub fn add(self, o: C) -> C {
        C::new(self.re + o.re, self.im + o.im)
    }
    pub fn sub(self, o: C) -> C {
        C::new(self.re - o.re, self.im - o.im)
    }
    pub fn mul(self, o: C) -> C {
        C::new(
            self.re * o.re - self.im * o.im,
            self.re * o.im + self.im * o.re,
        )
    }
    pub fn div(self, o: C) -> C {
        let n = o.re * o.re + o.im * o.im;
        C::new(
            (self.re * o.re + self.im * o.im) / n,
            (self.im * o.re - self.re * o.im) / n,
        )
    }
    pub fn conj(self) -> C {
        C::new(self.re, -self.im)
    }
    pub fn abs(self) -> f64 {
        self.re.hypot(self.im)
    }
    pub fn finite(self) -> bool {
        self.re.is_finite() && self.im.is_finite()
    }
}

/// an element of the tower
#[derive(Clone, Debug, PartialEq)]
pub enum F {
    C(G),
    R(Rc<Rat>),
}

/// n/d in the variable of level `lv`; coefficients come from lower levels
#[derive(Debug, PartialEq)]
pub struct Rat {
    pub lv: usize,
    pub n: P,
    pub d: P,
}

/// a polynomial, coefficients from low to high degree; zero is the empty vector
pub type P = Vec<F>;

impl F {
    pub fn zero() -> F {
        F::C(G::int(0))
    }
    pub fn one() -> F {
        F::C(G::int(1))
    }
    pub fn int(n: i128) -> F {
        F::C(G::int(n))
    }
    pub fn g(g: G) -> F {
        F::C(g)
    }
    /// the variable of a level
    pub fn var(lv: usize) -> F {
        F::R(Rc::new(Rat {
            lv,
            n: vec![F::zero(), F::one()],
            d: vec![F::one()],
        }))
    }
    pub fn is_zero(&self) -> bool {
        matches!(self, F::C(g) if g.is_zero())
    }
    pub fn is_one(&self) -> bool {
        matches!(self, F::C(g) if g.is_one())
    }
    /// the top level the element involves; None for a Gaussian rational
    pub fn level(&self) -> Option<usize> {
        match self {
            F::C(_) => None,
            F::R(r) => Some(r.lv),
        }
    }
    pub fn as_g(&self) -> Option<&G> {
        match self {
            F::C(g) => Some(g),
            _ => None,
        }
    }
    /// numerator and denominator as polynomials in the variable of level lv
    pub fn frac(&self, lv: usize) -> (P, P) {
        match self {
            F::R(r) if r.lv == lv => (r.n.clone(), r.d.clone()),
            F::R(r) if r.lv > lv => panic!("risch: element above level"),
            _ if self.is_zero() => (vec![], vec![F::one()]),
            _ => (vec![self.clone()], vec![F::one()]),
        }
    }
    /// the element as a polynomial in level lv, when its denominator is 1
    pub fn poly(&self, lv: usize) -> Option<P> {
        let (n, d) = self.frac(lv);
        if d.len() == 1 { Some(n) } else { None }
    }
    pub fn from_poly(p: &[F], lv: usize) -> F {
        frac(p.to_vec(), vec![F::one()], lv)
    }
}

pub fn add(a: &F, b: &F) -> F {
    if a.is_zero() {
        return b.clone();
    }
    if b.is_zero() {
        return a.clone();
    }
    if let (F::C(x), F::C(y)) = (a, b) {
        return F::C(x.add(y));
    }
    let lv = a.level().max(b.level()).unwrap();
    let (an, ad) = a.frac(lv);
    let (bn, bd) = b.frac(lv);
    if ad == bd {
        return frac(padd(&an, &bn), ad, lv);
    }
    if ad.len() == 1 && bd.len() == 1 {
        return frac(padd(&an, &bn), vec![F::one()], lv);
    }
    let g = pgcd(&ad, &bd);
    let (ad_g, bd_g) = (pquo(&ad, &g), pquo(&bd, &g));
    let n = padd(&pmul(&an, &bd_g), &pmul(&bn, &ad_g));
    frac(n, pmul(&ad, &bd_g), lv)
}

pub fn neg(a: &F) -> F {
    match a {
        F::C(g) => F::C(g.neg()),
        F::R(r) => F::R(Rc::new(Rat {
            lv: r.lv,
            n: r.n.iter().map(neg).collect(),
            d: r.d.clone(),
        })),
    }
}

pub fn sub(a: &F, b: &F) -> F {
    add(a, &neg(b))
}

pub fn mul(a: &F, b: &F) -> F {
    if a.is_zero() || b.is_zero() {
        return F::zero();
    }
    if a.is_one() {
        return b.clone();
    }
    if b.is_one() {
        return a.clone();
    }
    match (a, b) {
        (F::C(x), F::C(y)) => return F::C(x.mul(y)),
        (F::C(_), F::R(r)) | (F::R(r), F::C(_)) => {
            let k = if let F::C(_) = a { a } else { b };
            return F::R(Rc::new(Rat {
                lv: r.lv,
                n: r.n.iter().map(|c| mul(c, k)).collect(),
                d: r.d.clone(),
            }));
        }
        _ => {}
    }
    let lv = a.level().max(b.level()).unwrap();
    let (an, ad) = a.frac(lv);
    let (bn, bd) = b.frac(lv);
    if ad.len() == 1 && bd.len() == 1 {
        // a polynomial times a polynomial: nothing to cancel
        return mk(pmul(&an, &bn), vec![F::one()], lv);
    }
    let g1 = pgcd(&an, &bd);
    let g2 = pgcd(&bn, &ad);
    let n = pmul(&pquo(&an, &g1), &pquo(&bn, &g2));
    let d = pmul(&pquo(&ad, &g2), &pquo(&bd, &g1));
    let l = d.last().unwrap().clone();
    if l.is_one() {
        mk(n, d, lv)
    } else {
        let li = inv(&l);
        mk(pscale(&n, &li), pscale(&d, &li), lv)
    }
}

pub fn inv(a: &F) -> F {
    match a {
        F::C(g) => F::C(g.inv()),
        F::R(r) => {
            let l = inv(r.n.last().unwrap());
            mk(pscale(&r.d, &l), pscale(&r.n, &l), r.lv)
        }
    }
}

pub fn div(a: &F, b: &F) -> F {
    mul(a, &inv(b))
}

pub fn powi(a: &F, n: i64) -> F {
    if n < 0 {
        return inv(&powi(a, -n));
    }
    let mut r = F::one();
    let mut b = a.clone();
    let mut k = n;
    while k > 0 {
        if k & 1 == 1 {
            r = mul(&r, &b);
        }
        k >>= 1;
        if k > 0 {
            b = mul(&b, &b);
        }
    }
    r
}

/// the canonical element n/d (in level lv)
pub fn frac(n: P, d: P, lv: usize) -> F {
    let (n, d) = (trim(n), trim(d));
    if n.is_empty() {
        return F::zero();
    }
    assert!(!d.is_empty(), "risch: zero denominator");
    let g = pgcd(&n, &d);
    let (n, d) = if g.len() > 1 {
        (pquo(&n, &g), pquo(&d, &g))
    } else {
        (n, d)
    };
    let l = d.last().unwrap().clone();
    if l.is_one() {
        mk(n, d, lv)
    } else {
        let li = inv(&l);
        mk(pscale(&n, &li), pscale(&d, &li), lv)
    }
}

/// n/d already coprime with d monic
fn mk(n: P, d: P, lv: usize) -> F {
    let n = trim(n);
    if n.is_empty() {
        return F::zero();
    }
    if d.len() == 1 && n.len() == 1 {
        return n[0].clone();
    }
    F::R(Rc::new(Rat { lv, n, d }))
}

// ---------------------------------------------------------------- polynomials

pub fn trim(mut p: P) -> P {
    while p.last().is_some_and(|c| c.is_zero()) {
        p.pop();
    }
    p
}

/// degree, -1 for the zero polynomial
pub fn deg(p: &[F]) -> i64 {
    p.len() as i64 - 1
}

pub fn lc(p: &[F]) -> F {
    p.last().cloned().unwrap_or_else(F::zero)
}

pub fn padd(a: &[F], b: &[F]) -> P {
    let n = a.len().max(b.len());
    let z = F::zero();
    trim(
        (0..n)
            .map(|i| add(a.get(i).unwrap_or(&z), b.get(i).unwrap_or(&z)))
            .collect(),
    )
}

pub fn psub(a: &[F], b: &[F]) -> P {
    let n = a.len().max(b.len());
    let z = F::zero();
    trim(
        (0..n)
            .map(|i| sub(a.get(i).unwrap_or(&z), b.get(i).unwrap_or(&z)))
            .collect(),
    )
}

pub fn pscale(a: &[F], k: &F) -> P {
    if k.is_zero() {
        return vec![];
    }
    trim(a.iter().map(|c| mul(c, k)).collect())
}

pub fn pmul(a: &[F], b: &[F]) -> P {
    if a.is_empty() || b.is_empty() {
        return vec![];
    }
    let mut out = vec![F::zero(); a.len() + b.len() - 1];
    for (i, x) in a.iter().enumerate() {
        if x.is_zero() {
            continue;
        }
        for (j, y) in b.iter().enumerate() {
            out[i + j] = add(&out[i + j], &mul(x, y));
        }
    }
    trim(out)
}

/// t^k
pub fn monomial(c: F, k: usize) -> P {
    let mut p = vec![F::zero(); k];
    p.push(c);
    trim(p)
}

pub fn pdivrem(a: &[F], b: &[F]) -> (P, P) {
    assert!(!b.is_empty(), "risch: polynomial division by zero");
    let mut r = trim(a.to_vec());
    if r.len() < b.len() {
        return (vec![], r);
    }
    let li = inv(b.last().unwrap());
    let mut q = vec![F::zero(); r.len() - b.len() + 1];
    while r.len() >= b.len() && !r.is_empty() {
        let k = r.len() - b.len();
        let c = mul(r.last().unwrap(), &li);
        for (j, bj) in b.iter().enumerate() {
            r[k + j] = sub(&r[k + j], &mul(&c, bj));
        }
        q[k] = c;
        r.pop();
        r = trim(r);
    }
    (trim(q), r)
}

pub fn pquo(a: &[F], b: &[F]) -> P {
    pdivrem(a, b).0
}

pub fn prem(a: &[F], b: &[F]) -> P {
    pdivrem(a, b).1
}

pub fn monic(p: &[F]) -> P {
    if p.is_empty() {
        return vec![];
    }
    let l = p.last().unwrap();
    if l.is_one() {
        return p.to_vec();
    }
    pscale(p, &inv(l))
}

/// monic gcd
pub fn pgcd(a: &[F], b: &[F]) -> P {
    let (mut a, mut b) = (trim(a.to_vec()), trim(b.to_vec()));
    if a.is_empty() {
        return monic(&b);
    }
    if b.is_empty() {
        return monic(&a);
    }
    if a.len() == 1 || b.len() == 1 {
        return vec![F::one()];
    }
    while !b.is_empty() {
        let r = prem(&a, &b);
        a = b;
        b = r;
        if b.len() == 1 {
            return vec![F::one()];
        }
    }
    monic(&a)
}

/// (s, t, g) with s a + t b = g = gcd(a, b), g monic
pub fn pextgcd(a: &[F], b: &[F]) -> (P, P, P) {
    let (mut r0, mut r1) = (trim(a.to_vec()), trim(b.to_vec()));
    let (mut s0, mut s1) = (vec![F::one()], vec![]);
    let (mut t0, mut t1) = (vec![], vec![F::one()]);
    while !r1.is_empty() {
        let (q, r) = pdivrem(&r0, &r1);
        r0 = std::mem::replace(&mut r1, r);
        let s = psub(&s0, &pmul(&q, &s1));
        s0 = std::mem::replace(&mut s1, s);
        let t = psub(&t0, &pmul(&q, &t1));
        t0 = std::mem::replace(&mut t1, t);
    }
    if r0.is_empty() {
        return (vec![], vec![], vec![]);
    }
    let li = inv(r0.last().unwrap());
    (pscale(&s0, &li), pscale(&t0, &li), pscale(&r0, &li))
}

/// (s, t) with s a + t b = c and deg s < deg b; None when gcd(a, b) does not divide c
pub fn pdioph(a: &[F], b: &[F], c: &[F]) -> Option<(P, P)> {
    let (s, _, g) = pextgcd(a, b);
    let (q, r) = pdivrem(c, &g);
    if !r.is_empty() {
        return None;
    }
    let s = pmul(&s, &q);
    let s = if deg(b) >= 1 { prem(&s, b) } else { vec![] };
    let t = pquo(&psub(c, &pmul(&s, a)), b);
    Some((s, t))
}

/// formal derivative d/dt
pub fn pdiff(p: &[F]) -> P {
    trim(
        p.iter()
            .enumerate()
            .skip(1)
            .map(|(i, c)| mul(c, &F::int(i as i128)))
            .collect(),
    )
}

pub fn peval(p: &[F], v: &F) -> F {
    let mut r = F::zero();
    for c in p.iter().rev() {
        r = add(&mul(&r, v), c);
    }
    r
}

/// the resultant of two polynomials over a field
pub fn resultant(a: &[F], b: &[F]) -> F {
    let (a, b) = (trim(a.to_vec()), trim(b.to_vec()));
    if a.is_empty() || b.is_empty() {
        return F::zero();
    }
    let (da, db) = (deg(&a), deg(&b));
    if db == 0 {
        return powi(&b[0], da);
    }
    if da == 0 {
        return powi(&a[0], db);
    }
    if da < db {
        let r = resultant(&b, &a);
        return if (da * db) % 2 == 1 { neg(&r) } else { r };
    }
    let r = prem(&a, &b);
    if r.is_empty() {
        return F::zero();
    }
    let dr = deg(&r);
    let k = powi(&lc(&b), da - dr);
    let s = mul(&k, &resultant(&b, &r));
    if (da * db) % 2 == 1 { neg(&s) } else { s }
}

/// square-free factorization (Yun): p = c * f1 f2^2 f3^3 ..., the fi monic
pub fn squarefree(p: &[F]) -> Vec<P> {
    let p = monic(p);
    if deg(&p) <= 0 {
        return vec![];
    }
    let dp = pdiff(&p);
    let a = pgcd(&p, &dp);
    let mut b = pquo(&p, &a);
    let mut c = pquo(&dp, &a);
    let mut out = vec![];
    loop {
        let d = psub(&c, &pdiff(&b));
        if deg(&b) <= 0 {
            break;
        }
        let g = pgcd(&b, &d);
        out.push(g.clone());
        b = pquo(&b, &g);
        c = pquo(&d, &g);
    }
    while out.last().is_some_and(|f| deg(f) == 0) {
        out.pop();
    }
    out
}

/// the conjugate, coefficient by coefficient (i -> -i)
pub fn conj(a: &F) -> F {
    match a {
        F::C(g) => F::C(g.conj()),
        F::R(r) => frac(
            r.n.iter().map(conj).collect(),
            r.d.iter().map(conj).collect(),
            r.lv,
        ),
    }
}

/// the value with level variables replaced by numbers
pub fn ceval(a: &F, vals: &[C]) -> C {
    match a {
        F::C(g) => g.to_c(),
        F::R(r) => {
            let v = vals[r.lv];
            let ev = |p: &[F]| {
                let mut s = C::new(0.0, 0.0);
                for c in p.iter().rev() {
                    s = s.mul(v).add(ceval(c, vals));
                }
                s
            };
            ev(&r.n).div(ev(&r.d))
        }
    }
}

/// does the element involve level lv
pub fn involves(a: &F, lv: usize) -> bool {
    match a {
        F::C(_) => false,
        F::R(r) => r.lv == lv || r.lv > lv && (r.n.iter().chain(&r.d).any(|c| involves(c, lv))),
    }
}
