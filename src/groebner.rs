//! Gröbner bases of polynomial ideals over Q or Z/p (Buchberger's algorithm
//! with the coprime-leading-terms criterion), and normal forms modulo them.

use num_bigint::BigInt;
use num_integer::Integer;
use num_rational::BigRational;
use num_traits::{One, Signed, Zero};
use std::cmp::Ordering;

pub type R<T> = Result<T, String>;
pub type Mono = Vec<u32>;
/// terms sorted by the monomial order, largest first; no zero coefficients
pub type Poly = Vec<(Mono, BigRational)>;

/// stop after this many basis elements
const MAX_BASIS: usize = 400;

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Order {
    Lex,
    Grlex,
    Grevlex,
}

impl Order {
    pub fn parse(s: &str) -> Option<Order> {
        match s {
            "lex" => Some(Order::Lex),
            "grlex" | "deglex" => Some(Order::Grlex),
            "grevlex" | "degrevlex" => Some(Order::Grevlex),
            _ => None,
        }
    }
    pub fn cmp(self, a: &Mono, b: &Mono) -> Ordering {
        let deg = |m: &Mono| m.iter().sum::<u32>();
        match self {
            Order::Lex => a.cmp(b),
            Order::Grlex => deg(a).cmp(&deg(b)).then_with(|| a.cmp(b)),
            Order::Grevlex => deg(a).cmp(&deg(b)).then_with(|| {
                for i in (0..a.len()).rev() {
                    if a[i] != b[i] {
                        return b[i].cmp(&a[i]);
                    }
                }
                Ordering::Equal
            }),
        }
    }
}

/// The coefficient field: Q, or Z/p
#[derive(Clone, Debug)]
pub struct Ring {
    pub p: Option<BigInt>,
    pub order: Order,
}

impl Ring {
    fn norm(&self, c: BigRational) -> BigRational {
        match &self.p {
            None => c,
            Some(p) => {
                let d = crate::numtheory::modinv(&c.denom().mod_floor(p), p).unwrap_or_default();
                BigRational::from_integer((c.numer() * d).mod_floor(p))
            }
        }
    }
    fn inv(&self, c: &BigRational) -> BigRational {
        self.norm(c.recip())
    }
    pub fn poly(&self, mut t: Vec<(Mono, BigRational)>) -> R<Poly> {
        if let Some(p) = &self.p {
            if t.iter().any(|(_, c)| c.denom().gcd(p) != BigInt::one()) {
                return Err(format!(
                    "a coefficient has a denominator divisible by {}",
                    p
                ));
            }
        }
        t.sort_by(|a, b| self.order.cmp(&b.0, &a.0));
        let mut out: Poly = vec![];
        for (m, c) in t {
            match out.last_mut() {
                Some((lm, lc)) if *lm == m => *lc += c,
                _ => out.push((m, c)),
            }
        }
        Ok(out
            .into_iter()
            .map(|(m, c)| (m, self.norm(c)))
            .filter(|(_, c)| !c.is_zero())
            .collect())
    }
    fn monic(&self, f: Poly) -> Poly {
        match f.first() {
            None => f,
            Some((_, c)) => {
                let k = self.inv(c);
                f.into_iter().map(|(m, c)| (m, self.norm(c * &k))).collect()
            }
        }
    }
    /// Remainder of f on division by the list g (every term reduced)
    pub fn reduce(&self, f: &Poly, g: &[Poly]) -> Poly {
        let gs: Vec<&Poly> = g.iter().filter(|h| !h.is_empty()).collect();
        reduce_by(&Exact(self), self.order, f.clone(), &gs, true)
    }

    /// a*b reduced by g
    pub fn mul_rem(&self, a: &Poly, b: &Poly, g: &[Poly]) -> Poly {
        let mut t = vec![];
        for (ma, ca) in a {
            for (mb, cb) in b {
                t.push((mono_mul(ma, mb), ca * cb));
            }
        }
        self.reduce(&self.poly(t).unwrap(), g)
    }

    /// f^k reduced by g, squaring and multiplying, so (1 - x)^2027 never gets expanded
    pub fn pow_rem(&self, f: &Poly, k: u64, g: &[Poly], nvars: usize) -> Poly {
        let mut acc = self.reduce(
            &self
                .poly(vec![(vec![0; nvars], BigRational::one())])
                .unwrap(),
            g,
        );
        let mut base = self.reduce(f, g);
        let mut k = k;
        while k > 0 {
            if k & 1 == 1 {
                acc = self.mul_rem(&acc, &base, g);
            }
            k >>= 1;
            if k > 0 {
                base = self.mul_rem(&base, &base, g);
            }
        }
        acc
    }

    /// The reduced Gröbner basis, sorted by leading term, largest first
    pub fn groebner(&self, fs: Vec<Poly>) -> R<Vec<Poly>> {
        self.groebner_within(fs, None)
    }

    /// The reduced Gröbner basis, or an error once it has taken more than `seconds`
    /// (natively; the browser has no clock and only the size limit applies)
    pub fn groebner_within(&self, fs: Vec<Poly>, seconds: Option<f64>) -> R<Vec<Poly>> {
        let clock = crate::factorlab::Clock::start();
        let over = |n: usize| {
            n >= MAX_BASIS || seconds.is_some_and(|s| clock.seconds().is_some_and(|t| t > s))
        };
        let o = self.order;
        // lex for finitely many solutions over Q: a degree order first, then FGLM
        if o == Order::Lex && self.p.is_none() {
            let grev = Ring {
                p: None,
                order: Order::Grevlex,
            };
            let left = seconds.map(|s| s - clock.seconds().unwrap_or(0.0));
            // the terms must be sorted in the order the basis is computed in
            let resorted: Vec<Poly> = fs.iter().map(|f| grev.poly(f.clone())).collect::<R<_>>()?;
            let g = grev.groebner_within(resorted, left)?;
            let n = g.first().map_or(0, |f| f.first().map_or(0, |t| t.0.len()));
            if g.len() == 1 && g[0].len() == 1 && g[0][0].0.iter().all(|&e| e == 0) {
                return Ok(g);
            }
            if n > 0 && zero_dimensional(&g, n) {
                if let Some(l) = fglm(&grev, &g, n, 2000) {
                    return Ok(l);
                }
            }
        }
        let mut out: Vec<Poly> = match &self.p {
            None => {
                // clear denominators: integer coefficients, fraction-free
                let ints: Vec<Terms<BigInt>> = fs
                    .into_iter()
                    .filter(|f| !f.is_empty())
                    .map(|f| {
                        let l = f.iter().fold(BigInt::one(), |l, (_, c)| l.lcm(c.denom()));
                        f.into_iter()
                            .map(|(m, c)| {
                                (m, (c * BigRational::from_integer(l.clone())).to_integer())
                            })
                            .collect()
                    })
                    .collect();
                buchberger(&QInt, o, ints, &over)?
                    .into_iter()
                    .map(|f| {
                        f.into_iter()
                            .map(|(m, c)| (m, BigRational::from_integer(c)))
                            .collect()
                    })
                    .collect()
            }
            Some(p) if p.bits() < 63 => {
                let q: u64 = p.try_into().unwrap();
                let small: Vec<Terms<u64>> = fs
                    .into_iter()
                    .map(|f| {
                        f.into_iter()
                            .map(|(m, c)| (m, self.norm(c).to_integer().try_into().unwrap()))
                            .filter(|t: &(Mono, u64)| t.1 != 0)
                            .collect()
                    })
                    .collect();
                buchberger(&Fp(q), o, small, &over)?
                    .into_iter()
                    .map(|f| {
                        f.into_iter()
                            .map(|(m, c)| (m, BigRational::from_integer(c.into())))
                            .collect()
                    })
                    .collect()
            }
            Some(_) => buchberger(&Exact(self), o, fs, &over)?,
        };
        out = out.into_iter().map(|f| self.monic(f)).collect();
        out.sort_by(|a, b| self.order.cmp(&b[0].0, &a[0].0));
        Ok(out)
    }
}

// ---------- the engine: Buchberger with the Gebauer-Möller criteria and the sugar strategy ----------
//
// Coefficients live in a domain: integers over Q (fraction-free, every polynomial kept
// primitive, so no fractions are ever reduced on the way), machine words mod a small prime,
// big integers mod a big prime, or exact fractions (for remainders that must come out exact).
// Polynomials are lists of terms, largest first; f - c*t*g is a merge, never a sort.

trait Dom {
    type C: Clone;
    /// whether results are only wanted up to a constant factor, so coefficients may be
    /// divided by their content during a reduction (integers: yes; a field: no, a remainder
    /// must come out exact)
    const UP_TO_SCALE: bool = false;
    fn is_zero(&self, a: &Self::C) -> bool;
    fn is_one(&self, a: &Self::C) -> bool;
    fn one(&self) -> Self::C;
    fn mul(&self, a: &Self::C, b: &Self::C) -> Self::C;
    fn sub(&self, a: &Self::C, b: &Self::C) -> Self::C;
    fn neg(&self, a: &Self::C) -> Self::C;
    /// (a, b) with a*c = b*hc: to cancel a term c by a leading coefficient hc, f becomes a*f - b*t*h
    fn mults(&self, c: &Self::C, hc: &Self::C) -> (Self::C, Self::C);
    /// a canonical multiple: primitive with a positive leading coefficient, or monic
    fn normalize(&self, f: &mut [(Mono, Self::C)]);
}

/// integer coefficients standing for rational multiples
struct QInt;
impl Dom for QInt {
    type C = BigInt;
    const UP_TO_SCALE: bool = true;
    fn is_zero(&self, a: &BigInt) -> bool {
        a.is_zero()
    }
    fn is_one(&self, a: &BigInt) -> bool {
        a.is_one()
    }
    fn one(&self) -> BigInt {
        BigInt::one()
    }
    fn mul(&self, a: &BigInt, b: &BigInt) -> BigInt {
        a * b
    }
    fn sub(&self, a: &BigInt, b: &BigInt) -> BigInt {
        a - b
    }
    fn neg(&self, a: &BigInt) -> BigInt {
        -a
    }
    fn mults(&self, c: &BigInt, hc: &BigInt) -> (BigInt, BigInt) {
        let g = c.gcd(hc);
        let (mut a, mut b) = (hc / &g, c / &g);
        if a.is_negative() {
            a = -a;
            b = -b;
        }
        (a, b)
    }
    fn normalize(&self, f: &mut [(Mono, BigInt)]) {
        let mut g = BigInt::zero();
        for (_, c) in f.iter() {
            g = g.gcd(c);
            if g.is_one() {
                break;
            }
        }
        if g.is_zero() {
            return;
        }
        if f[0].1.is_negative() {
            g = -g;
        }
        if !g.is_one() {
            for t in f.iter_mut() {
                t.1 = &t.1 / &g;
            }
        }
    }
}

/// residues mod a prime below 2^63
struct Fp(u64);
impl Fp {
    fn inv(&self, a: u64) -> u64 {
        // a^(p-2)
        let (mut r, mut b, mut e) = (1u64, a % self.0, self.0 - 2);
        while e > 0 {
            if e & 1 == 1 {
                r = self.mul(&r, &b);
            }
            b = self.mul(&b, &b);
            e >>= 1;
        }
        r
    }
}
impl Dom for Fp {
    type C = u64;
    fn is_zero(&self, a: &u64) -> bool {
        *a == 0
    }
    fn is_one(&self, a: &u64) -> bool {
        *a == 1
    }
    fn one(&self) -> u64 {
        1
    }
    fn mul(&self, a: &u64, b: &u64) -> u64 {
        ((*a as u128 * *b as u128) % self.0 as u128) as u64
    }
    fn sub(&self, a: &u64, b: &u64) -> u64 {
        if a >= b { a - b } else { self.0 - (b - a) }
    }
    fn neg(&self, a: &u64) -> u64 {
        if *a == 0 { 0 } else { self.0 - a }
    }
    fn mults(&self, c: &u64, hc: &u64) -> (u64, u64) {
        (1, self.mul(c, &self.inv(*hc)))
    }
    fn normalize(&self, f: &mut [(Mono, u64)]) {
        if let Some((_, c)) = f.first() {
            let k = self.inv(*c);
            for t in f.iter_mut() {
                t.1 = self.mul(&t.1, &k);
            }
        }
    }
}

/// exact fractions (or residues mod a big prime, kept reduced by the ring)
struct Exact<'a>(&'a Ring);
impl Dom for Exact<'_> {
    type C = BigRational;
    fn is_zero(&self, a: &BigRational) -> bool {
        a.is_zero()
    }
    fn is_one(&self, a: &BigRational) -> bool {
        a.is_one()
    }
    fn one(&self) -> BigRational {
        BigRational::one()
    }
    fn mul(&self, a: &BigRational, b: &BigRational) -> BigRational {
        self.0.norm(a * b)
    }
    fn sub(&self, a: &BigRational, b: &BigRational) -> BigRational {
        self.0.norm(a - b)
    }
    fn neg(&self, a: &BigRational) -> BigRational {
        self.0.norm(-a)
    }
    fn mults(&self, c: &BigRational, hc: &BigRational) -> (BigRational, BigRational) {
        (BigRational::one(), self.0.norm(c * self.0.inv(hc)))
    }
    fn normalize(&self, f: &mut [(Mono, BigRational)]) {
        if let Some((_, c)) = f.first() {
            let k = self.0.inv(c);
            for t in f.iter_mut() {
                t.1 = self.0.norm(&t.1 * &k);
            }
        }
    }
}

type Terms<C> = Vec<(Mono, C)>;

/// a*f - b*t*h, both sorted largest first
fn axpy<D: Dom>(
    d: &D,
    o: Order,
    a: &D::C,
    f: &[(Mono, D::C)],
    b: &D::C,
    t: &Mono,
    h: &[(Mono, D::C)],
) -> Terms<D::C> {
    let one = d.is_one(a);
    let mut out = Vec::with_capacity(f.len() + h.len());
    let (mut i, mut j) = (0, 0);
    let mut hm: Option<Mono> = h.first().map(|x| mono_mul(&x.0, t));
    while i < f.len() || j < h.len() {
        let take = match (&hm, f.get(i)) {
            (Some(m), Some(x)) => o.cmp(&x.0, m),
            (None, _) => Ordering::Greater,
            (Some(_), None) => Ordering::Less,
        };
        match take {
            Ordering::Greater => {
                let c = if one {
                    f[i].1.clone()
                } else {
                    d.mul(a, &f[i].1)
                };
                out.push((f[i].0.clone(), c));
                i += 1;
            }
            Ordering::Less => {
                out.push((hm.take().unwrap(), d.neg(&d.mul(b, &h[j].1))));
                j += 1;
                hm = h.get(j).map(|x| mono_mul(&x.0, t));
            }
            Ordering::Equal => {
                let c = if one {
                    f[i].1.clone()
                } else {
                    d.mul(a, &f[i].1)
                };
                let c = d.sub(&c, &d.mul(b, &h[j].1));
                if !d.is_zero(&c) {
                    out.push((hm.take().unwrap(), c));
                }
                i += 1;
                j += 1;
                hm = h.get(j).map(|x| mono_mul(&x.0, t));
            }
        }
    }
    out
}

/// f reduced by g (every term, or only the leading terms with `full` false); the result
/// is a multiple of the true remainder by a nonzero constant unless the domain is a field
fn reduce_by<D: Dom>(
    d: &D,
    o: Order,
    f: Terms<D::C>,
    g: &[&Terms<D::C>],
    full: bool,
) -> Terms<D::C> {
    let mut f = f;
    let mut start = 0;
    let mut rem: Terms<D::C> = vec![];
    let mut steps = 0usize;
    while start < f.len() {
        let m = &f[start].0;
        let Some(h) = g.iter().find(|h| divides(&h[0].0, m)) else {
            if !full {
                break;
            }
            rem.push(f[start].clone());
            start += 1;
            continue;
        };
        let (a, b) = d.mults(&f[start].1, &h[0].1);
        let t = mono_div(m, &h[0].0);
        f = axpy(d, o, &a, &f[start + 1..], &b, &t, &h[1..]);
        start = 0;
        if !d.is_one(&a) {
            for r in rem.iter_mut() {
                r.1 = d.mul(&a, &r.1);
            }
        }
        steps += 1;
        // keep integer coefficients small
        if D::UP_TO_SCALE && steps % 8 == 0 {
            let mut all: Terms<D::C> = std::mem::take(&mut rem);
            let k = all.len();
            all.extend(f.drain(..));
            d.normalize(&mut all);
            f = all.split_off(k);
            rem = all;
        }
    }
    rem.extend(f.drain(start..));
    rem
}

struct Pair {
    i: usize,
    j: usize,
    lcm: Mono,
    sugar: u32,
}

fn deg(m: &Mono) -> u32 {
    m.iter().sum()
}
fn coprime(a: &Mono, b: &Mono) -> bool {
    a.iter().zip(b).all(|(x, y)| *x == 0 || *y == 0)
}

/// The reduced Gröbner basis in a domain, normalized; None when the budget ran out
fn buchberger<D: Dom>(
    d: &D,
    o: Order,
    fs: Vec<Terms<D::C>>,
    over: &dyn Fn(usize) -> bool,
) -> R<Vec<Terms<D::C>>> {
    let mut g: Vec<Terms<D::C>> = vec![];
    let mut sugar: Vec<u32> = vec![];
    let mut active: Vec<usize> = vec![];
    let mut pairs: Vec<Pair> = vec![];
    // start from the inputs, reduced against each other one at a time
    let mut todo: Vec<Terms<D::C>> = fs.into_iter().filter(|f| !f.is_empty()).collect();
    todo.sort_by(|a, b| o.cmp(&b[0].0, &a[0].0)); // popped smallest first
    let mut queue: Vec<(Terms<D::C>, u32)> = todo
        .into_iter()
        .map(|f| {
            let s = f.iter().map(|t| deg(&t.0)).max().unwrap_or(0);
            (f, s)
        })
        .collect();
    let add = |h: Terms<D::C>,
               s: u32,
               g: &mut Vec<Terms<D::C>>,
               sugar: &mut Vec<u32>,
               active: &mut Vec<usize>,
               pairs: &mut Vec<Pair>| {
        let k = g.len();
        let lh = h[0].0.clone();
        g.push(h);
        sugar.push(s);
        // Gebauer-Möller: new pairs (i, k)
        let mut c: Vec<Pair> = active
            .iter()
            .map(|&i| {
                let l = mono_lcm(&g[i][0].0, &lh);
                let s = (sugar[i] + deg(&l) - deg(&g[i][0].0)).max(s + deg(&l) - deg(&lh));
                Pair {
                    i,
                    j: k,
                    lcm: l,
                    sugar: s,
                }
            })
            .collect();
        // drop a pair whose lcm is a proper multiple of another new pair's lcm (keep
        // one of equal lcms, preferring a coprime one)
        let mut keep: Vec<Pair> = vec![];
        c.sort_by(|a, b| deg(&a.lcm).cmp(&deg(&b.lcm)));
        for p in c.drain(..) {
            let cp = coprime(&g[p.i][0].0, &lh);
            if let Some(q) = keep.iter_mut().find(|q| divides(&q.lcm, &p.lcm)) {
                if q.lcm == p.lcm && cp {
                    *q = p; // a coprime pair marks the lcm as harmless
                }
                continue;
            }
            keep.push(p);
        }
        keep.retain(|p| !coprime(&g[p.i][0].0, &lh));
        // old pairs made redundant by h
        pairs.retain(|p| {
            !(divides(&lh, &p.lcm)
                && mono_lcm(&g[p.i][0].0, &lh) != p.lcm
                && mono_lcm(&g[p.j][0].0, &lh) != p.lcm)
        });
        pairs.extend(keep);
        active.retain(|&i| !divides(&lh, &g[i][0].0));
        active.push(k);
    };
    loop {
        let (h, s) = if let Some(x) = queue.pop() {
            x
        } else {
            // the pair with the least sugar, then the smallest lcm
            let Some(best) = (0..pairs.len()).min_by(|&a, &b| {
                pairs[a]
                    .sugar
                    .cmp(&pairs[b].sugar)
                    .then_with(|| o.cmp(&pairs[a].lcm, &pairs[b].lcm))
            }) else {
                break;
            };
            let p = pairs.swap_remove(best);
            let (fi, fj) = (&g[p.i], &g[p.j]);
            let (a, b) = d.mults(&fi[0].1, &fj[0].1);
            // S = a*(l/lt_i)*f_i - b*(l/lt_j)*f_j, written as a merge with the leading terms gone
            let ti = mono_div(&p.lcm, &fi[0].0);
            let tj = mono_div(&p.lcm, &fj[0].0);
            let left: Terms<D::C> = fi[1..]
                .iter()
                .map(|(m, c)| (mono_mul(m, &ti), d.mul(&a, c)))
                .collect();
            let sp = axpy(d, o, &d.one(), &left, &b, &tj, &fj[1..]);
            (sp, p.sugar)
        };
        if over(g.len()) {
            return Err(format!(
                "groebner: stopped at {} basis elements (too large to finish)",
                g.len()
            ));
        }
        let basis: Vec<&Terms<D::C>> = active.iter().map(|&i| &g[i]).collect();
        let mut h = reduce_by(d, o, h, &basis, false);
        if h.is_empty() {
            continue;
        }
        d.normalize(&mut h);
        if h[0].0.iter().all(|&e| e == 0) {
            return Ok(vec![h]); // the ideal is everything
        }
        add(h, s, &mut g, &mut sugar, &mut active, &mut pairs);
    }
    // the active elements form a minimal basis; reduce the tails
    let mut out: Vec<Terms<D::C>> = vec![];
    for (n, &i) in active.iter().enumerate() {
        let others: Vec<&Terms<D::C>> = active
            .iter()
            .enumerate()
            .filter(|(m, _)| *m != n)
            .map(|(_, &k)| &g[k])
            .collect();
        // the leading term stays (the basis is minimal) and is scaled with the rest
        let mut f = reduce_by(d, o, g[i].clone(), &others, true);
        d.normalize(&mut f);
        out.push(f);
    }
    Ok(out)
}

fn mono_mul(a: &Mono, b: &Mono) -> Mono {
    a.iter().zip(b).map(|(x, y)| x + y).collect()
}
fn mono_div(a: &Mono, b: &Mono) -> Mono {
    a.iter().zip(b).map(|(x, y)| x - y).collect()
}
fn mono_lcm(a: &Mono, b: &Mono) -> Mono {
    a.iter().zip(b).map(|(x, y)| *x.max(y)).collect()
}
fn divides(a: &Mono, b: &Mono) -> bool {
    a.iter().zip(b).all(|(x, y)| x <= y)
}

/// Whether the ideal has finitely many common zeros (over the algebraic
/// closure): every variable has a pure power among the leading terms
pub fn zero_dimensional(g: &[Poly], nv: usize) -> bool {
    (0..nv).all(|v| {
        g.iter().any(|f| {
            let m = &f[0].0;
            m[v] > 0 && m.iter().enumerate().all(|(i, &e)| i == v || e == 0)
        })
    })
}

/// The monomials that no leading term of g divides, sorted (1 first): a basis of the
/// quotient ring when g is a zero-dimensional Gröbner basis; None past `cap` of them
pub fn standard_monomials(g: &[Poly], n: usize, cap: usize) -> Option<Vec<Mono>> {
    let lead: Vec<&Mono> = g
        .iter()
        .filter(|f| !f.is_empty())
        .map(|f| &f[0].0)
        .collect();
    let mut seen = std::collections::HashSet::new();
    let mut out = vec![];
    let mut stack = vec![vec![0u32; n]];
    while let Some(m) = stack.pop() {
        if seen.contains(&m) || lead.iter().any(|l| divides(l, &m)) {
            continue;
        }
        if out.len() >= cap {
            return None;
        }
        for i in 0..n {
            let mut up = m.clone();
            up[i] += 1;
            stack.push(up);
        }
        seen.insert(m.clone());
        out.push(m);
    }
    out.sort();
    Some(out)
}

/// Vectors added one by one, kept in reduced form, so a new vector can be written in terms
/// of the earlier ones (or found independent)
pub(crate) struct Echelon {
    /// reduced rows with their pivot and their expression in the original vectors
    rows: Vec<(usize, Vec<BigRational>, Vec<BigRational>)>,
    count: usize,
    dim: usize,
}

impl Echelon {
    pub(crate) fn new(dim: usize) -> Echelon {
        Echelon {
            rows: vec![],
            count: 0,
            dim,
        }
    }
    /// v reduced by the rows, with the combination of original vectors subtracted
    fn reduce(&self, v: &[BigRational]) -> (Vec<BigRational>, Vec<BigRational>) {
        let mut v = v.to_vec();
        let mut comb = vec![BigRational::zero(); self.dim + 1];
        for (p, r, rc) in &self.rows {
            if v[*p].is_zero() {
                continue;
            }
            let f = v[*p].clone() / &r[*p];
            for (x, y) in v.iter_mut().zip(r) {
                if !y.is_zero() {
                    *x -= &f * y;
                }
            }
            for (x, y) in comb.iter_mut().zip(rc) {
                if !y.is_zero() {
                    *x += &f * y;
                }
            }
        }
        (v, comb)
    }
    /// v as a combination of the vectors pushed so far, if it is one
    pub(crate) fn express(&self, v: &[BigRational]) -> Option<Vec<BigRational>> {
        let (r, comb) = self.reduce(v);
        if r.iter().all(|x| x.is_zero()) {
            Some(comb[..self.count].to_vec())
        } else {
            None
        }
    }
    pub(crate) fn push(&mut self, v: Vec<BigRational>) {
        let (r, comb) = self.reduce(&v);
        let Some(p) = r.iter().position(|x| !x.is_zero()) else {
            return;
        };
        // r = v - comb.(earlier vectors)
        let mut rc: Vec<BigRational> = comb.into_iter().map(|x| -x).collect();
        rc[self.count] = BigRational::one();
        self.rows.push((p, r, rc));
        self.count += 1;
    }
}

/// FGLM: the reduced lex basis of a zero-dimensional ideal over Q from its reduced basis
/// in another order, by linear algebra in the quotient ring: monomials are visited in
/// increasing lex order, and each one either is a new standard monomial or depends on the
/// standard ones found so far, which gives a basis element. None past `cap` solutions.
fn fglm(ring: &Ring, g: &[Poly], n: usize, cap: usize) -> Option<Vec<Poly>> {
    let basis = standard_monomials(g, n, cap)?;
    let index: std::collections::HashMap<Mono, usize> = basis
        .iter()
        .cloned()
        .enumerate()
        .map(|(i, m)| (m, i))
        .collect();
    let d = basis.len();
    // the normal form of x_i times a vector, from the normal forms of x_i times the basis
    let mut column: std::collections::HashMap<(usize, usize), Vec<BigRational>> =
        Default::default();
    let mut times = |i: usize, v: &[BigRational]| -> Vec<BigRational> {
        let mut out = vec![BigRational::zero(); d];
        for (j, c) in v.iter().enumerate() {
            if c.is_zero() {
                continue;
            }
            let col = column.entry((i, j)).or_insert_with(|| {
                let mut up = basis[j].clone();
                up[i] += 1;
                let mut w = vec![BigRational::zero(); d];
                if let Some(&k) = index.get(&up) {
                    w[k] = BigRational::one();
                } else {
                    for (m, c) in ring.reduce(&vec![(up, BigRational::one())], g) {
                        w[index[&m]] = c;
                    }
                }
                w
            });
            for (o, x) in out.iter_mut().zip(col.iter()) {
                if !x.is_zero() {
                    *o += c * x;
                }
            }
        }
        out
    };
    let lex = Ring {
        p: None,
        order: Order::Lex,
    };
    let mut ech = Echelon::new(d);
    let mut staircase: Vec<(Mono, Vec<BigRational>)> = vec![];
    let mut out: Vec<Poly> = vec![];
    let mut todo: std::collections::BTreeMap<Mono, Option<(usize, usize)>> = Default::default();
    todo.insert(vec![0; n], None);
    while let Some((t, from)) = todo.pop_first() {
        if out.iter().any(|f| divides(&f[0].0, &t)) {
            continue;
        }
        let v = match from {
            None => {
                let mut e = vec![BigRational::zero(); d];
                e[0] = BigRational::one();
                e
            }
            Some((s, i)) => times(i, &staircase[s].1),
        };
        match ech.express(&v) {
            Some(c) => {
                let mut f = vec![(t, BigRational::one())];
                for (k, ck) in c.iter().enumerate() {
                    if !ck.is_zero() {
                        f.push((staircase[k].0.clone(), -ck.clone()));
                    }
                }
                out.push(lex.poly(f).ok()?);
            }
            None => {
                ech.push(v.clone());
                let s = staircase.len();
                staircase.push((t.clone(), v));
                if staircase.len() > d {
                    return None;
                }
                for i in 0..n {
                    let mut up = t.clone();
                    up[i] += 1;
                    todo.entry(up).or_insert(Some((s, i)));
                }
            }
        }
    }
    out.sort_by(|a, b| b[0].0.cmp(&a[0].0));
    Some(out)
}
