//! Rational-function normal form, used to tidy results (curvature in particular).
//!
//! An expression is written as `numerator / (f1^k1 * f2^k2 * ...)`, where the
//! numerator and the factors `fi` are expanded polynomials in "kernels": symbols,
//! constants, function applications such as `sin(theta)`, and roots such as
//! `sqrt(r)`. Sums are put over a common denominator, the numerator is divided
//! exactly by the denominator factors wherever possible, and `sin^2 + cos^2 = 1`
//! is applied in one direction. That decides zero (the Ricci tensor of the
//! Schwarzschild metric is zero) and cancels common factors such as `r - r_s`,
//! which the plain `together`/`cancel` in [`crate::calc`] cannot do.

use crate::build::*;
use crate::expr::{Expr, Func};
use crate::num::Number;
use crate::print::show;
use std::collections::BTreeMap;

/// sorted (kernel id, exponent) pairs
type Mono = Vec<(usize, u32)>;
type Poly = BTreeMap<Mono, Number>;

#[derive(Clone, Copy, PartialEq)]
enum Trig {
    None,
    SinToCos,
    CosToSin,
}

#[derive(Clone)]
struct Rat {
    num: Poly,
    den: Vec<(Poly, u32)>,
}

struct Ctx {
    trig: Trig,
    /// per-argument directions that override `trig`, e.g. sin(phi)^2 -> 1 - cos(phi)^2 only
    trig_args: Vec<(Expr, Trig)>,
    kernels: Vec<Expr>,
    /// polynomials seen as sums in the input: candidate factors of denominators
    candidates: Vec<Poly>,
    /// work budget, so pathological inputs give up instead of hanging
    budget: usize,
}

struct GiveUp;
type R<T> = Result<T, GiveUp>;

fn mono_mul(a: &Mono, b: &Mono) -> Mono {
    let mut out = Vec::with_capacity(a.len() + b.len());
    let (mut i, mut j) = (0, 0);
    while i < a.len() || j < b.len() {
        if j >= b.len() || (i < a.len() && a[i].0 < b[j].0) {
            out.push(a[i]);
            i += 1;
        } else if i >= a.len() || b[j].0 < a[i].0 {
            out.push(b[j]);
            j += 1;
        } else {
            out.push((a[i].0, a[i].1 + b[j].1));
            i += 1;
            j += 1;
        }
    }
    out
}

fn mono_div(a: &Mono, b: &Mono) -> Option<Mono> {
    let mut out = a.clone();
    for &(k, e) in b {
        let pos = out.iter().position(|x| x.0 == k)?;
        if out[pos].1 < e {
            return None;
        }
        out[pos].1 -= e;
        if out[pos].1 == 0 {
            out.remove(pos);
        }
    }
    Some(out)
}

/// Monomial order: lexicographic, smaller kernel ids are "bigger"
fn mono_cmp(a: &Mono, b: &Mono) -> std::cmp::Ordering {
    use std::cmp::Ordering::*;
    for i in 0..a.len().max(b.len()) {
        if i >= a.len() {
            return Less;
        }
        if i >= b.len() {
            return Greater;
        }
        let ((ka, ea), (kb, eb)) = (a[i], b[i]);
        if ka != kb {
            return if ka < kb { Greater } else { Less };
        }
        if ea != eb {
            return ea.cmp(&eb);
        }
    }
    Equal
}

fn leading(p: &Poly) -> (&Mono, Number) {
    let (m, c) = p.iter().max_by(|a, b| mono_cmp(a.0, b.0)).unwrap();
    (m, c.clone())
}

fn constant(c: Number) -> Poly {
    let mut p = Poly::new();
    if !c.is_zero() {
        p.insert(vec![], c);
    }
    p
}

fn as_constant(p: &Poly) -> Option<Number> {
    match p.len() {
        0 => Some(Number::zero()),
        1 => p.get(&vec![]).cloned(),
        _ => None,
    }
}

/// A float coefficient keeps its full precision: rounding it (to 12 digits, as
/// once done) changed answers, 26.666666666666668*x at x = 6 gave 160.0000000002.
/// Sums that cancel to rounding noise are zero (cadd).
fn round(c: Number) -> Number {
    c
}

/// a + b, where a float sum that cancels down to rounding noise of its
/// operands (0.1 + 0.2 - 0.3) is zero. Only cancellation counts: a coefficient
/// is never dropped for being small next to the other coefficients.
fn cadd(a: &Number, b: &Number) -> Number {
    let r = a.add(b);
    if let Number::Float(f) = r {
        let s = a.to_f64().abs().max(b.to_f64().abs());
        if f.abs() <= 1e-12 * s {
            return Number::zero();
        }
    }
    r
}

/// drop zero coefficients and round floats
fn clean(p: Poly) -> Poly {
    p.into_iter()
        .filter(|(_, c)| !c.is_zero())
        .map(|(m, c)| (m, round(c)))
        .collect()
}

fn igcd(a: i128, b: i128) -> i128 {
    let (mut a, mut b) = (a.abs(), b.abs());
    while b != 0 {
        let t = a % b;
        a = b;
        b = t;
    }
    a
}

/// p = c * q with q primitive: integer coefficients without common factor and a
/// positive leading coefficient (or a leading coefficient 1 if there are floats)
fn normalize(p: &Poly) -> (Number, Poly) {
    let (_, lc) = leading(p);
    let exact = p.values().all(|c| c.is_exact());
    let c = if exact {
        let mut g = 0i128;
        let mut l = 1i128;
        let mut ok = true;
        for v in p.values() {
            let (Some(n), Some(d)) = (v.numer(), v.denom()) else {
                ok = false;
                break;
            };
            g = igcd(g, n);
            match (l / igcd(l, d)).checked_mul(d) {
                Some(x) => l = x,
                None => ok = false,
            }
        }
        match (ok, Number::rat(g, l)) {
            (true, Some(c)) if !c.is_zero() => {
                if lc.is_negative() {
                    c.neg()
                } else {
                    c
                }
            }
            _ => lc,
        }
    } else {
        lc
    };
    let inv = c.recip().unwrap_or(Number::one());
    (
        c,
        clean(p.iter().map(|(m, v)| (m.clone(), v.mul(&inv))).collect()),
    )
}

impl Ctx {
    fn new(trig: Trig) -> Ctx {
        Ctx {
            trig,
            trig_args: vec![],
            kernels: vec![],
            candidates: vec![],
            budget: 50_000_000,
        }
    }

    fn spend(&mut self, n: usize) -> R<()> {
        if self.budget < n {
            return Err(GiveUp);
        }
        self.budget -= n;
        Ok(())
    }

    fn kernel(&mut self, e: Expr) -> usize {
        if let Some(i) = self.kernels.iter().position(|k| *k == e) {
            return i;
        }
        self.kernels.push(e);
        self.kernels.len() - 1
    }

    fn kpoly(&mut self, e: Expr) -> Poly {
        let k = self.kernel(e);
        let mut p = Poly::new();
        p.insert(vec![(k, 1)], Number::one());
        p
    }

    fn add(&mut self, a: &Poly, b: &Poly, s: Number) -> R<Poly> {
        self.spend(a.len() + b.len())?;
        let mut m = a.clone();
        for (mo, c) in b {
            let e = m.entry(mo.clone()).or_insert(Number::zero());
            *e = cadd(e, &c.mul(&s));
        }
        self.reduce_poly(clean(m))
    }

    fn mul(&mut self, a: &Poly, b: &Poly) -> R<Poly> {
        self.spend(a.len() * b.len() + 1)?;
        let mut m = Poly::new();
        for (ma, ca) in a {
            for (mb, cb) in b {
                let e = m.entry(mono_mul(ma, mb)).or_insert(Number::zero());
                *e = cadd(e, &ca.mul(cb));
            }
        }
        self.reduce_poly(clean(m))
    }

    fn pow(&mut self, a: &Poly, k: u32) -> R<Poly> {
        // square and multiply: (1 - sqrt(3)*i)^2027 takes 20 products, not 2027
        let mut acc = constant(Number::one());
        let mut base = a.clone();
        let mut k = k;
        while k > 0 {
            if k & 1 == 1 {
                acc = self.mul(&acc, &base)?;
            }
            k >>= 1;
            if k > 0 {
                base = self.mul(&base, &base)?;
            }
        }
        Ok(acc)
    }

    /// kernels that are algebraic numbers: i, and roots of rational numbers such as sqrt(3)
    fn algebraic(&self, k: usize) -> bool {
        self.kernels[k] == Expr::Const(crate::expr::Const::I)
            || self
                .root(k)
                .is_some_and(|(b, _)| matches!(b, Expr::Num(n) if n.is_exact()))
    }

    /// i and square roots of rational numbers: the kernels whose sign flip is a conjugation
    fn quadratic(&self, k: usize) -> bool {
        self.kernels[k] == Expr::Const(crate::expr::Const::I)
            || self
                .root(k)
                .is_some_and(|(b, q)| q == 2 && matches!(b, Expr::Num(n) if n.is_exact()))
    }

    fn only_algebraic(&self, p: &Poly) -> bool {
        p.keys().all(|m| m.iter().all(|&(k, _)| self.algebraic(k)))
    }

    /// For p, a sum of exact numbers times i and square roots of rational numbers
    /// such as 1 + sqrt(3)*i: (g, n) with p*g = n, a nonzero rational number. g is
    /// the product of the conjugates of p (flip the sign of i, then of each root).
    /// None when p holds anything else.
    fn conjugate_cofactor(&mut self, p: &Poly) -> R<Option<(Poly, Number)>> {
        if p.len() < 2 || !p.values().all(|c| c.is_exact()) {
            return Ok(None);
        }
        let mut ks: Vec<usize> = p.keys().flat_map(|m| m.iter().map(|x| x.0)).collect();
        ks.sort();
        ks.dedup();
        if ks.is_empty() || !ks.iter().all(|&k| self.quadratic(k)) {
            return Ok(None);
        }
        let mut g = constant(Number::one());
        let mut cur = p.clone();
        for k in ks {
            let flipped: Poly = cur
                .iter()
                .map(|(m, c)| {
                    let odd = m.iter().any(|&(k2, e)| k2 == k && e % 2 == 1);
                    (m.clone(), if odd { c.neg() } else { c.clone() })
                })
                .collect();
            if flipped == cur {
                continue;
            }
            g = self.mul(&g, &flipped)?;
            cur = self.mul(&cur, &flipped)?;
        }
        Ok(match as_constant(&cur) {
            Some(n) if !n.is_zero() && n.is_exact() => Some((g, n)),
            _ => None,
        })
    }

    /// the kernel that sin^2 (or cos^2) is rewritten into
    fn partner(&mut self, k: usize) -> Option<usize> {
        let dir = match &self.kernels[k] {
            Expr::Func(Func::Sin | Func::Cos, a) => self
                .trig_args
                .iter()
                .find(|(x, _)| *x == **a)
                .map_or(self.trig, |(_, t)| *t),
            _ => return None,
        };
        let (from, to) = match dir {
            Trig::None => return None,
            Trig::SinToCos => (Func::Sin, Func::Cos),
            Trig::CosToSin => (Func::Cos, Func::Sin),
        };
        match &self.kernels[k] {
            Expr::Func(f, a) if *f == from => {
                let e = Expr::Func(to, a.clone());
                Some(self.kernel(e))
            }
            _ => None,
        }
    }

    /// root kernels b^(1/q): (b as a polynomial, q)
    fn root(&self, k: usize) -> Option<(Expr, u32)> {
        if let Expr::Pow(b, p) = &self.kernels[k] {
            if let Some(Number::Rat(1, q)) = p.num() {
                if q > 1 && q < 64 {
                    return Some(((**b).clone(), q as u32));
                }
            }
        }
        None
    }

    /// sin(x)^2 -> 1 - cos(x)^2 (or the reverse) and sqrt(b)^2 -> b
    fn reduce_poly(&mut self, p: Poly) -> R<Poly> {
        let mut changed = false;
        let mut out = Poly::new();
        let put = |out: &mut Poly, mo: Mono, c: Number| {
            let e = out.entry(mo).or_insert(Number::zero());
            *e = cadd(e, &c);
        };
        for (mo, c) in p {
            let mut hit = None;
            for &(k, e) in &mo {
                if e >= 2 {
                    if let Some(q) = self.partner(k) {
                        hit = Some((k, e, Ok(q)));
                        break;
                    }
                }
                if e >= 2 && self.kernels[k] == Expr::Const(crate::expr::Const::I) {
                    hit = Some((k, e, Err((Expr::int(-1), 2))));
                    break;
                }
                if let Some((b, q)) = self.root(k) {
                    if e >= q {
                        hit = Some((k, e, Err((b, q))));
                        break;
                    }
                }
            }
            match hit {
                None => put(&mut out, mo, c),
                Some((k, e, Ok(q))) => {
                    changed = true;
                    let mut rest: Mono = mo.iter().filter(|x| x.0 != k).copied().collect();
                    if e > 2 {
                        rest = mono_mul(&rest, &vec![(k, e - 2)]);
                    }
                    put(&mut out, rest.clone(), c.clone());
                    put(&mut out, mono_mul(&rest, &vec![(q, 2)]), c.neg());
                }
                Some((k, e, Err((b, q)))) => {
                    // b must be a polynomial for the rewrite to stay polynomial
                    let r = self.rat_of(&b)?;
                    if !r.den.is_empty() {
                        put(&mut out, mo, c);
                        continue;
                    }
                    changed = true;
                    let mut rest: Mono = mo.iter().filter(|x| x.0 != k).copied().collect();
                    if e % q > 0 {
                        rest = mono_mul(&rest, &vec![(k, e % q)]);
                    }
                    let bp = self.pow(&r.num, e / q)?;
                    let mut term = Poly::new();
                    term.insert(rest, c);
                    let t = self.mul(&term, &bp)?;
                    for (m2, c2) in t {
                        put(&mut out, m2, c2);
                    }
                }
            }
        }
        let out = clean(out);
        if changed {
            self.reduce_poly(out)
        } else {
            Ok(out)
        }
    }

    /// p / d if d divides p exactly
    fn divide(&mut self, p: &Poly, d: &Poly) -> R<Option<Poly>> {
        if d.is_empty() {
            return Ok(None);
        }
        let (ld, cd) = leading(d);
        let (ld, cd) = (ld.clone(), cd);
        let mut rem = p.clone();
        let mut q = Poly::new();
        while !rem.is_empty() {
            self.spend(d.len())?;
            let (lr, cr) = leading(&rem);
            let lr = lr.clone();
            let Some(mo) = mono_div(&lr, &ld) else {
                return Ok(None);
            };
            let Some(c) = cr.div(&cd) else {
                return Ok(None);
            };
            let e = q.entry(mo.clone()).or_insert(Number::zero());
            *e = e.add(&c);
            for (md, cdd) in d {
                let x = mono_mul(&mo, md);
                let e = rem.entry(x).or_insert(Number::zero());
                *e = cadd(e, &c.mul(cdd).neg());
            }
            // the leading term cancels by construction, whatever float rounding says
            rem.remove(&lr);
            rem.retain(|_, v| !v.is_zero());
        }
        Ok(Some(clean(q)))
    }

    /// split off monomial and numeric content: p = c * f1^k1 * ...
    fn factor_den(&mut self, p: &Poly) -> R<(Number, Vec<(Poly, u32)>)> {
        if p.is_empty() {
            return Err(GiveUp); // division by zero
        }
        let mut content: Mono = p.keys().next().unwrap().clone();
        for mo in p.keys() {
            content = content
                .into_iter()
                .filter_map(|(k, e)| mo.iter().find(|x| x.0 == k).map(|x| (k, e.min(x.1))))
                .collect();
        }
        let rest: Poly = p
            .iter()
            .map(|(m, c)| (mono_div(m, &content).unwrap(), c.clone()))
            .collect();
        let (c, rest) = normalize(&rest);
        let mut fs: Vec<(Poly, u32)> = content
            .iter()
            .map(|&(k, e)| {
                let mut kp = Poly::new();
                kp.insert(vec![(k, 1)], Number::one());
                (kp, e)
            })
            .collect();
        if as_constant(&rest).is_none_or(|x| !x.is_one()) {
            fs.push((rest, 1));
        }
        Ok((c, fs))
    }

    fn rat_mul(&mut self, a: &Rat, b: &Rat) -> R<Rat> {
        Ok(Rat {
            num: self.mul(&a.num, &b.num)?,
            den: merge(&a.den, &b.den),
        })
    }

    fn rat_add(&mut self, a: &Rat, b: &Rat) -> R<Rat> {
        let mut common: Vec<(Poly, u32)> = vec![];
        for (p, k) in a.den.iter().chain(&b.den) {
            match common.iter_mut().find(|x| x.0 == *p) {
                Some(x) => x.1 = x.1.max(*k),
                None => common.push((p.clone(), *k)),
            }
        }
        let lift = |r: &Rat, cx: &mut Ctx| -> R<Poly> {
            let mut acc = r.num.clone();
            for (p, k) in &common {
                let have = r.den.iter().find(|x| x.0 == *p).map_or(0, |x| x.1);
                let pk = cx.pow(p, k - have)?;
                acc = cx.mul(&acc, &pk)?;
            }
            Ok(acc)
        };
        let la = lift(a, self)?;
        let lb = lift(b, self)?;
        Ok(Rat {
            num: self.add(&la, &lb, Number::one())?,
            den: common,
        })
    }

    fn rat_inv(&mut self, a: &Rat) -> R<Rat> {
        let (c, fs) = self.factor_den(&a.num)?;
        let mut num = constant(c.recip().ok_or(GiveUp)?);
        for (p, k) in &a.den {
            let pk = self.pow(p, *k)?;
            num = self.mul(&num, &pk)?;
        }
        // a denominator that is a number such as 1 + sqrt(3)*i is cleared with its
        // conjugates: 1/(1 + sqrt(3)*i) = (1 - sqrt(3)*i)/4
        let mut den = vec![];
        for (p, k) in fs {
            match self.conjugate_cofactor(&p)? {
                Some((g, n)) => {
                    let gk = self.pow(&g, k)?;
                    let nk = n
                        .recip()
                        .ok_or(GiveUp)?
                        .pow(Number::int(k as i128))
                        .ok_or(GiveUp)?;
                    num = self.mul(&num, &gk)?;
                    num = self.mul(&num, &constant(nk))?;
                }
                None => den.push((p, k)),
            }
        }
        Ok(Rat { num, den })
    }

    fn rat_pow(&mut self, a: &Rat, k: i128) -> R<Rat> {
        let mut acc = Rat {
            num: constant(Number::one()),
            den: vec![],
        };
        let mut base = a.clone();
        let mut n = k.unsigned_abs();
        while n > 0 {
            if n & 1 == 1 {
                acc = self.rat_mul(&acc, &base)?;
            }
            n >>= 1;
            if n > 0 {
                base = self.rat_mul(&base, &base)?;
            }
        }
        if k < 0 { self.rat_inv(&acc) } else { Ok(acc) }
    }

    fn atom(&mut self, e: Expr) -> Rat {
        Rat {
            num: self.kpoly(e),
            den: vec![],
        }
    }

    fn remember(&mut self, r: Rat) -> R<Rat> {
        if r.den.is_empty() && r.num.len() > 1 {
            let (_, fs) = self.factor_den(&r.num)?;
            for (p, _) in fs {
                if p.len() > 1 && !self.candidates.contains(&p) {
                    self.candidates.push(p);
                }
            }
        }
        Ok(r)
    }

    fn rat_of(&mut self, e: &Expr) -> R<Rat> {
        use Expr::*;
        self.spend(1)?;
        Ok(match e {
            Num(n) => Rat {
                num: constant(n.clone()),
                den: vec![],
            },
            Add(ts) => {
                let mut acc = Rat {
                    num: Poly::new(),
                    den: vec![],
                };
                // While no term has a denominator the sum is collected in place, one
                // map entry per term. Adding term by term through rat_add copies the
                // running sum for every term, which is quadratic: a polynomial of 20,000
                // terms took minutes, and a longer one used up the work budget.
                let mut plain = true;
                for t in ts {
                    let r = self.rat_of(t)?;
                    if plain && r.den.is_empty() {
                        self.spend(r.num.len())?;
                        for (mo, c) in r.num {
                            let e = acc.num.entry(mo).or_insert(Number::zero());
                            *e = cadd(e, &c);
                        }
                        continue;
                    }
                    if plain {
                        plain = false;
                        acc.num = self.reduce_poly(clean(acc.num))?;
                    }
                    acc = self.rat_add(&acc, &r)?;
                }
                if plain {
                    acc.num = self.reduce_poly(clean(acc.num))?;
                }
                self.remember(acc)?
            }
            Mul(fs) => {
                let mut acc = Rat {
                    num: constant(Number::one()),
                    den: vec![],
                };
                for f in fs {
                    let r = self.rat_of(f)?;
                    acc = self.rat_mul(&acc, &r)?;
                }
                acc
            }
            Pow(b, p) if **b == Const(crate::expr::Const::E) && !p.is_number() => {
                // e^(2a - 3b) = (e^a)^2 * (e^b)^-3, so exponentials share kernels
                let terms = match &**p {
                    Add(ts) => ts.clone(),
                    other => vec![other.clone()],
                };
                let mut acc = Rat {
                    num: constant(Number::one()),
                    den: vec![],
                };
                for t in terms {
                    let (c, rest) = t.coeff_and_rest();
                    let r = match c.as_int() {
                        Some(k) if k.abs() <= 64 && !rest.is_number() => {
                            let a = self.atom(pow(Const(crate::expr::Const::E), inner(&rest)));
                            self.rat_pow(&a, k)?
                        }
                        _ => self.atom(pow(Const(crate::expr::Const::E), inner(&t))),
                    };
                    acc = self.rat_mul(&acc, &r)?;
                }
                acc
            }
            // a power of a plain name, x^105: the one monomial that the products below
            // arrive at, written down directly (a polynomial of 100,000 terms asks
            // this once per term)
            Pow(b, p)
                if matches!(**b, Sym(_))
                    && p.num().is_some_and(|n| {
                        n.is_exact()
                            && n.is_integer()
                            && !n.is_negative()
                            && !n.is_zero()
                            && n.to_f64() <= 1_000_000.0
                    }) =>
            {
                let k = self.kernel((**b).clone());
                let n = p.num().and_then(|n| n.as_int()).unwrap_or(1) as u32;
                let mut num = Poly::new();
                num.insert(vec![(k, n)], Number::one());
                Rat { num, den: vec![] }
            }
            Pow(b, p) => match p.num() {
                Some(n) if n.is_integer() && n.to_f64().abs() <= 64.0 && n.is_exact() => {
                    let r = self.rat_of(b)?;
                    self.rat_pow(&r, n.as_int().unwrap())?
                }
                // a large power of an algebraic number, such as ((1 - sqrt(3)*i)/2)^2027:
                // the powers of i and of the roots fold back, so it stays a few terms
                Some(n)
                    if n.is_integer() && n.is_exact() && n.to_f64().abs() <= 100_000.0 && {
                        let mut probe = Ctx::new(Trig::None);
                        probe
                            .rat_of(b)
                            .is_ok_and(|r| r.den.is_empty() && probe.only_algebraic(&r.num))
                    } =>
                {
                    let r = self.rat_of(b)?;
                    self.rat_pow(&r, n.as_int().unwrap())?
                }
                // a large power of a single term, such as x^105: one monomial, cheap
                Some(n)
                    if n.is_integer() && n.is_exact() && n.to_f64().abs() <= 1_000_000.0 && {
                        let mut probe = Ctx::new(Trig::None);
                        probe
                            .rat_of(b)
                            .is_ok_and(|r| r.den.is_empty() && r.num.len() == 1)
                    } =>
                {
                    let r = self.rat_of(b)?;
                    self.rat_pow(&r, n.as_int().unwrap())?
                }
                Some(Number::Rat(n, q)) if q > 1 && n.abs() <= 64 => {
                    // b^(n/q) = (b^(1/q))^n
                    let k = pow(inner(b), Expr::Num(Number::rat(1, q).unwrap()));
                    let r = self.atom(k);
                    self.rat_pow(&r, n)?
                }
                _ => self.atom(pow(inner(b), inner(p))),
            },
            Func(f, a) => self.atom(func(*f, inner(a))),
            other => self.atom(other.clone()),
        })
    }

    /// cancel denominator factors that divide the numerator
    fn reduce(&mut self, r0: Rat) -> R<Rat> {
        let mut num = r0.num.clone();
        // split denominator factors further using candidate factors
        let mut split: Vec<(Poly, u32)> = vec![];
        let candidates = self.candidates.clone();
        for (p, k) in &r0.den {
            let mut rest = p.clone();
            let mut found: Vec<(Poly, u32)> = vec![];
            for c in &candidates {
                if *c == rest || rest.len() <= 1 {
                    continue;
                }
                while let Some(q) = self.divide(&rest, c)? {
                    if q.is_empty() {
                        break;
                    }
                    found.push((c.clone(), *k));
                    rest = q;
                    if as_constant(&rest).is_some() {
                        break;
                    }
                }
            }
            if found.is_empty() {
                split.push((p.clone(), *k));
            } else {
                let (c, fs) = match as_constant(&rest) {
                    Some(c) => (c, vec![]),
                    None => self.factor_den(&rest)?,
                };
                let ck = c
                    .recip()
                    .ok_or(GiveUp)?
                    .pow(Number::int(*k as i128))
                    .ok_or(GiveUp)?;
                num = self.mul(&num, &constant(ck))?;
                split.extend(found);
                split.extend(fs.into_iter().map(|(q, e)| (q, e * k)));
            }
        }
        let den = merge(&split, &[]);
        let mut out = vec![];
        for (p, k) in den {
            let mut left = k;
            while left > 0 {
                match self.divide(&num, &p)? {
                    Some(q) => {
                        num = q;
                        left -= 1;
                    }
                    None => break,
                }
            }
            if left > 0 {
                out.push((p, left));
            }
        }
        // factors no candidate shows, such as x^2 - 1 in (x^3 - 1)/(x^2 - 1): for
        // polynomials in one kernel with exact coefficients, cancel the gcd
        let mut den = vec![];
        for (p, k) in out {
            for _ in 0..k {
                let mut p = p.clone();
                if let Some(g) = self.common(&num, &p)? {
                    if let (Some(n), Some(q)) = (self.divide(&num, &g)?, self.divide(&p, &g)?) {
                        num = n;
                        p = q;
                    }
                }
                if let Some(c) = as_constant(&p) {
                    num = self.mul(&num, &constant(c.recip().ok_or(GiveUp)?))?;
                } else {
                    den = merge(&den, &[(p, 1)]);
                }
            }
        }
        Ok(Rat { num, den })
    }

    /// the gcd of a and b, when both are polynomials of positive degree in the
    /// same single kernel with exact coefficients and the gcd is not a number
    fn common(&mut self, a: &Poly, b: &Poly) -> R<Option<Poly>> {
        fn dense(p: &Poly) -> Option<(usize, Vec<num_bigint::BigInt>)> {
            use num_traits::{One, Zero};
            let mut kernel = None;
            let mut lcm = num_bigint::BigInt::one();
            let mut terms = vec![];
            for (m, c) in p {
                let e = match m.as_slice() {
                    [] => 0,
                    [(k, e)] if kernel.is_none_or(|x| x == *k) => {
                        kernel = Some(*k);
                        *e as usize
                    }
                    _ => return None,
                };
                let r = c.big()?;
                lcm = num_integer::Integer::lcm(&lcm, r.denom());
                terms.push((e, r));
            }
            let top = terms.iter().map(|t| t.0).max()?;
            let mut v = vec![num_bigint::BigInt::zero(); top + 1];
            for (e, r) in terms {
                v[e] = (r * num_rational::BigRational::from_integer(lcm.clone())).to_integer();
            }
            Some((kernel?, v))
        }
        let (Some((ka, va)), Some((kb, vb))) = (dense(a), dense(b)) else {
            return Ok(None);
        };
        if ka != kb {
            return Ok(None);
        }
        self.spend(va.len() * vb.len())?;
        let g = crate::algfactor::pgcd(&va, &vb);
        if g.len() < 2 {
            return Ok(None);
        }
        Ok(Some(clean(
            g.into_iter()
                .enumerate()
                .map(|(e, c)| {
                    let m = if e == 0 { vec![] } else { vec![(ka, e as u32)] };
                    (m, Number::from_bigint(c))
                })
                .collect(),
        )))
    }

    fn mono_expr(&self, mo: &Mono) -> Vec<Expr> {
        mo.iter()
            .map(|&(k, e)| pow(self.kernels[k].clone(), Expr::int(e as i128)))
            .collect()
    }

    fn poly_expr(&self, p: &Poly) -> Expr {
        add(p
            .iter()
            .map(|(mo, c)| {
                let mut f = self.mono_expr(mo);
                f.push(Expr::Num(c.clone()));
                mul(f)
            })
            .collect())
    }

    /// a polynomial as an expression, with the sign chosen so that it reads
    /// naturally (r-r_s rather than r_s-r); returns whether it was negated
    fn signed(&self, p: &Poly) -> (bool, Expr) {
        let e = self.poly_expr(p);
        match &e {
            Expr::Add(v)
                if {
                    let negs = v.iter().filter(|t| t.is_negative_term()).count();
                    2 * negs > v.len() || (2 * negs == v.len() && v[0].is_negative_term())
                } =>
            {
                let q: Poly = p.iter().map(|(m, c)| (m.clone(), c.neg())).collect();
                (true, self.poly_expr(&q))
            }
            _ => (false, e),
        }
    }

    fn expr_of(&mut self, r: &Rat) -> Expr {
        if r.num.is_empty() {
            return Expr::zero();
        }
        // numerator: monomial content times a primitive polynomial
        let mut content: Mono = r.num.keys().next().unwrap().clone();
        for mo in r.num.keys() {
            content = content
                .into_iter()
                .filter_map(|(k, e)| mo.iter().find(|x| x.0 == k).map(|x| (k, e.min(x.1))))
                .collect();
        }
        let rest: Poly = r
            .num
            .iter()
            .map(|(m, c)| (mono_div(m, &content).unwrap(), c.clone()))
            .collect();
        let (mut c, mut prim) = normalize(&rest);
        let mut factors = self.mono_expr(&content);
        // pull out factors seen in the input, such as (R + a*cos(u))^2
        for cand in self.candidates.clone() {
            let mut k = 0;
            while prim.len() > 1 && cand != prim {
                match self.divide(&prim, &cand) {
                    Ok(Some(q)) if !q.is_empty() => {
                        prim = q;
                        k += 1;
                    }
                    _ => break,
                }
            }
            if k > 0 {
                let (flip, e) = self.signed(&cand);
                if flip && k % 2 == 1 {
                    c = c.neg();
                }
                factors.push(pow(e, Expr::int(k)));
            }
        }
        let (flip, e) = self.signed(&prim);
        if flip {
            c = c.neg();
            prim = prim.iter().map(|(m, v)| (m.clone(), v.neg())).collect();
        }
        let mut ties = vec![];
        for (p, k) in &r.den {
            let e = self.poly_expr(p);
            let tie = matches!(&e, Expr::Add(v) if 2 * v.iter().filter(|t| t.is_negative_term()).count() == v.len());
            if tie && k % 2 == 1 {
                // r^2-k or k-r^2 look alike: decide below, to fix the overall sign
                ties.push((p.clone(), e, *k));
                continue;
            }
            let (flip, e) = self.signed(p);
            if flip && k % 2 == 1 {
                c = c.neg();
            }
            factors.push(pow(e, Expr::int(-(*k as i128))));
        }
        for (p, e, k) in ties {
            if c.is_negative() {
                c = c.neg();
                let q: Poly = p.iter().map(|(m, v)| (m.clone(), v.neg())).collect();
                factors.push(pow(self.poly_expr(&q), Expr::int(-(k as i128))));
            } else {
                factors.push(pow(e, Expr::int(-(k as i128))));
            }
        }
        let mut main = factors.clone();
        main.push(Expr::Num(c.clone()));
        main.push(e.clone());
        let main = mul(main);
        // -(r-r_s) reads better as r_s-r
        if c.is_negative() && prim.len() > 1 {
            let q: Poly = prim.iter().map(|(m, v)| (m.clone(), v.neg())).collect();
            factors.push(Expr::Num(c.neg()));
            factors.push(self.poly_expr(&q));
            let alt = mul(factors);
            if size(&alt) < size(&main) {
                return alt;
            }
        }
        main
    }
}

fn merge(a: &[(Poly, u32)], b: &[(Poly, u32)]) -> Vec<(Poly, u32)> {
    let mut m: Vec<(Poly, u32)> = vec![];
    for (p, k) in a.iter().chain(b) {
        match m.iter_mut().find(|x| x.0 == *p) {
            Some(x) => x.1 += k,
            None => m.push((p.clone(), *k)),
        }
    }
    m.retain(|x| x.1 > 0);
    m
}

/// arguments of functions and powers are tidied without trigonometric rewrites
fn inner(e: &Expr) -> Expr {
    match e {
        Expr::Num(_) | Expr::Sym(_) | Expr::Const(_) => e.clone(),
        _ => one(e, Trig::None).unwrap_or_else(|| e.clone()),
    }
}

fn one(e: &Expr, trig: Trig) -> Option<Expr> {
    one_with(e, trig, vec![])
}

fn one_with(e: &Expr, trig: Trig, trig_args: Vec<(Expr, Trig)>) -> Option<Expr> {
    let mut cx = Ctx::new(trig);
    cx.trig_args = trig_args;
    let r = cx.rat_of(e).ok()?;
    let r = cx.reduce(r).ok()?;
    Some(cx.expr_of(&r))
}

/// Printed length, with a penalty for decimals and for each sum,
/// so `-sin(x)^2` wins over `cos(x)^2-1`
pub fn size(e: &Expr) -> usize {
    let s = show(e);
    let b = s.as_bytes();
    let mut signs = 0;
    for i in 1..b.len() {
        if (b[i] == b'+' || b[i] == b'-')
            && !matches!(b[i - 1], b'(' | b'e' | b'E' | b'^' | b'*' | b'/')
        {
            signs += 1;
        }
    }
    let decimals = s.matches('.').count();
    // one fraction bar reads better than nested ones: 5/(20-3*b), not 1/(4-3*b/5)
    let bars = s.matches('/').count().saturating_sub(1);
    s.len() + 4 * signs + 4 * decimals + 4 * bars
}

/// Tidy an expression: rational normal form, trying sin^2 -> cos^2 both ways,
/// keeping the smallest result (and the input if nothing is smaller).
pub fn tidy(e: &Expr) -> Expr {
    match e {
        Expr::Matrix(rows) => {
            return Expr::Matrix(rows.iter().map(|r| r.iter().map(tidy).collect()).collect());
        }
        Expr::Num(_)
        | Expr::Sym(_)
        | Expr::Const(_)
        | Expr::Bool(_)
        | Expr::Str(_)
        | Expr::Obj(_) => return e.clone(),
        _ => {}
    }
    let mut best = e.clone();
    let mut best_size = size(e);
    if std::env::var("GALILEO_CHECK").is_ok() {
        for t in [Trig::None, Trig::CosToSin, Trig::SinToCos] {
            if let Some(c) = one(e, t) {
                check_same(e, &c, t as u8);
            }
        }
    }
    // the directions of sin^2 + cos^2 = 1 to try: per argument when there are
    // few (so a^2*cos(theta)^2 + c^2*sin(theta)^2 can keep both), else uniform
    let mut args: Vec<Expr> = vec![];
    fn trig_args(e: &Expr, out: &mut Vec<Expr>) {
        if let Expr::Func(Func::Sin | Func::Cos, a) = e {
            let a = inner(a);
            if !out.contains(&a) {
                out.push(a);
            }
        }
        match e {
            Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) => {
                v.iter().for_each(|x| trig_args(x, out))
            }
            Expr::Pow(a, b) => {
                trig_args(a, out);
                trig_args(b, out)
            }
            Expr::Func(_, a) => trig_args(a, out),
            _ => {}
        }
    }
    trig_args(e, &mut args);
    const DIRS: [Trig; 3] = [Trig::None, Trig::CosToSin, Trig::SinToCos];
    let mut plans: Vec<(Trig, Vec<(Expr, Trig)>)> = DIRS.iter().map(|t| (*t, vec![])).collect();
    if args.len() == 2 {
        for a in DIRS {
            for b in DIRS {
                if a != b {
                    plans.push((Trig::None, vec![(args[0].clone(), a), (args[1].clone(), b)]));
                }
            }
        }
    }
    for (t, over) in plans {
        if let Some(c) = one_with(e, t, over) {
            let s = size(&c);
            if s < best_size || (c.is_zero() && !best.is_zero()) {
                best = c;
                best_size = s;
            }
        }
    }
    best
}

fn check_same(a: &Expr, b: &Expr, mode: u8) {
    let syms = a.symbols();
    let names: Vec<&str> = syms.iter().map(|s| s.as_str()).collect();
    let ca = crate::numeric::compile(a, &names);
    let cb = crate::numeric::compile(b, &names);
    for k in 0..3 {
        let x: Vec<f64> = (0..names.len())
            .map(|i| 0.3 + 0.17 * ((i * 7 + k * 3) % 11) as f64)
            .collect();
        let (va, vb) = (crate::numeric::run(&ca, &x), crate::numeric::run(&cb, &x));
        if va.is_finite() && (va - vb).abs() > 1e-6 * va.abs().max(1.0) {
            eprintln!(
                "TIDY MISMATCH mode {}: {} => {} ({} vs {})",
                mode,
                show(a),
                show(b),
                va,
                vb
            );
            return;
        }
    }
}

/// The target form of `simplify`: c * N / D with N and D expanded polynomials
/// in kernels, N and D without common factors, D primitive with a positive
/// leading coefficient (D = 1 for a polynomial, whose coefficients are then
/// distributed). With sines and cosines, sin^2 + cos^2 = 1 is used in the one
/// direction that gives the shorter form, so the form does not depend on how
/// the input was written and a second simplify changes nothing. None when the expression is not a rational
/// function of kernels (or too large).
pub fn normal_form(e: &Expr) -> Option<Expr> {
    let plain = normal_form_plain(e);
    // cosh^2 - sinh^2 = 1: also try with every sinh^2 written as cosh^2 - 1, keep the shorter
    if !e.contains_func(Func::Sinh) || !e.contains_func(Func::Cosh) {
        return plain;
    }
    let alt = normal_form_plain(&crate::calc::expand(&crate::calc::sinh_squares_to_cosh(e)));
    match (plain, alt) {
        (Some(a), Some(b)) => Some(if size(&b) < size(&a) { b } else { a }),
        (a, b) => a.or(b),
    }
}

fn normal_form_plain(e: &Expr) -> Option<Expr> {
    fn trig(e: &Expr, sin: &mut Vec<Expr>, cos: &mut Vec<Expr>) {
        match e {
            Expr::Func(Func::Sin, a) => sin.push(inner(a)),
            Expr::Func(Func::Cos, a) => cos.push(inner(a)),
            _ => {}
        }
        match e {
            Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) => {
                v.iter().for_each(|x| trig(x, sin, cos))
            }
            Expr::Pow(a, b) => {
                trig(a, sin, cos);
                trig(b, sin, cos)
            }
            Expr::Func(_, a) => trig(a, sin, cos),
            _ => {}
        }
    }
    let (mut sin, mut cos) = (vec![], vec![]);
    trig(e, &mut sin, &mut cos);
    if sin.is_empty() && cos.is_empty() {
        return normal_form_with(e, Trig::None);
    }
    // with sines or cosines: the normal forms that remove sin^2, and cos^2,
    // are each the same for every way of writing the value; keep the shorter
    let a = normal_form_with(e, Trig::SinToCos);
    let b = normal_form_with(e, Trig::CosToSin);
    match (a, b) {
        (Some(a), Some(b)) => {
            let (sa, sb) = (size(&a), size(&b));
            Some(if sb < sa || (sb == sa && show(&b) < show(&a)) {
                b
            } else {
                a
            })
        }
        (a, b) => a.or(b),
    }
}

fn normal_form_with(e: &Expr, t: Trig) -> Option<Expr> {
    let mut cx = Ctx::new(t);
    let r = cx.rat_of(e).ok()?;
    let r = cx.reduce(r).ok()?;
    if r.num.is_empty() {
        return Some(Expr::zero());
    }
    let mut d = constant(Number::one());
    for (p, k) in &r.den {
        for _ in 0..*k {
            d = cx.mul(&d, p).ok()?;
        }
    }
    let (cd, dprim) = normalize(&d);
    if as_constant(&dprim).is_some() {
        let inv = cd.recip()?;
        let n: Poly = r
            .num
            .iter()
            .map(|(m, c)| (m.clone(), c.mul(&inv)))
            .collect();
        return Some(cx.poly_expr(&clean(n)));
    }
    let (cn, nprim) = normalize(&r.num);
    let c = cn.div(&cd)?;
    Some(mul(vec![
        Expr::Num(c),
        cx.poly_expr(&nprim),
        pow(cx.poly_expr(&dprim), Expr::int(-1)),
    ]))
}

/// True when the expression is identically zero (as far as the normal form can tell)
pub fn is_zero(e: &Expr) -> bool {
    e.is_zero()
        || [Trig::None, Trig::SinToCos]
            .iter()
            .any(|t| one(e, *t).is_some_and(|x| x.is_zero()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::eval::Session;
    use crate::parser::parse;

    fn t(src: &str) -> String {
        let mut s = Session::tidy();
        let v = match s.run(src).pop().unwrap().unwrap() {
            crate::eval::Output::Value(v) => v,
            _ => panic!(),
        };
        let _ = parse;
        show(&tidy(&v))
    }

    #[test]
    fn cancels_polynomial_factors() {
        assert_eq!(t("(r^2-r_s^2)/(r-r_s)"), "r+r_s");
        assert_eq!(t("r/(r-r_s)*(r-r_s)/r^3"), "1/r^2");
        assert_eq!(t("1/(2*r) - 1/(2*(r-r_s))"), "r_s/(2*r*(r_s-r))");
    }

    #[test]
    fn trig() {
        assert_eq!(t("sin(x)^2+cos(x)^2"), "1");
        assert_eq!(t("1-cos(x)^2"), "sin(x)^2");
        assert_eq!(t("sqrt(r)^2/r"), "1");
    }
}
