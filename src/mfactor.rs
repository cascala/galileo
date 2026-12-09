//! Factoring polynomials in several variables over the integers.
//!
//! 1. Integer content and powers of single variables come out first.
//! 2. For each variable v, the factors free of v (the content with respect to
//!    v) divide every coefficient of f in v; the coefficient with the fewest
//!    terms is factored recursively (it has fewer variables) and its
//!    irreducible factors are divided out of f while they divide exactly.
//! 3. What is left involves every variable in each factor. Pick a main
//!    variable x, make f monic in x, set the other variables to a point a
//!    and factor the univariate image. Lift that factorization to the
//!    variables with Hensel's lemma (power series in y - a up to the total
//!    degree of f), then multiply subsets of the lifted factors and keep the
//!    products that divide f exactly, smallest subsets first, so each kept
//!    factor is irreducible.
//!
//! Repeated factors show up as powers in the image; their lifted blocks give
//! g^e, whose e-th root is taken by Newton's method on the series.
//! Every result is checked: the product of the factors must give f back.

use crate::algfactor::{factor_zpoly, MTerm};
use num_bigint::BigInt;
use num_integer::Integer;
use num_rational::BigRational;
use num_traits::{One, Signed, Zero};
use std::collections::BTreeMap;

type Q = BigRational;
/// integer polynomial: exponent vector (all variables) -> coefficient
pub type MP = BTreeMap<Vec<u32>, BigInt>;
/// rational polynomial, same layout
type QP = BTreeMap<Vec<u32>, Q>;
/// univariate over Q, from x^0 up, no trailing zeros
type UP = Vec<Q>;
/// polynomial in x with y-monomial keys: y exponents (len k) -> coefficient in Q[x]
type SP = BTreeMap<Vec<u32>, UP>;

/// work limits: beyond these the caller falls back to other methods
const MAX_TERMS: usize = 40_000;
const MAX_SUBSETS: usize = 200_000;

// ---------- univariate over Q ----------

fn ut(mut p: UP) -> UP {
    while p.last().is_some_and(|c| c.is_zero()) {
        p.pop();
    }
    p
}

fn umul(a: &[Q], b: &[Q]) -> UP {
    if a.is_empty() || b.is_empty() {
        return vec![];
    }
    let mut r = vec![Q::zero(); a.len() + b.len() - 1];
    for (i, x) in a.iter().enumerate() {
        if x.is_zero() {
            continue;
        }
        for (j, y) in b.iter().enumerate() {
            r[i + j] += x * y;
        }
    }
    ut(r)
}

fn uadd(a: &[Q], b: &[Q]) -> UP {
    let n = a.len().max(b.len());
    let mut r = vec![Q::zero(); n];
    for (i, x) in a.iter().enumerate() {
        r[i] += x;
    }
    for (i, x) in b.iter().enumerate() {
        r[i] += x;
    }
    ut(r)
}

fn usub(a: &[Q], b: &[Q]) -> UP {
    let nb: UP = b.iter().map(|x| -x).collect();
    uadd(a, &nb)
}

fn udivrem(a: &[Q], b: &[Q]) -> (UP, UP) {
    let mut r = ut(a.to_vec());
    let db = b.len() - 1;
    if r.len() < b.len() {
        return (vec![], r);
    }
    let mut q = vec![Q::zero(); r.len() - db];
    let lb = b[db].clone();
    while r.len() >= b.len() {
        let k = r.len() - b.len();
        let c = r.last().unwrap() / &lb;
        for (i, y) in b.iter().enumerate() {
            r[k + i] -= &c * y;
        }
        q[k] = c;
        r.pop();
        r = ut(r);
    }
    (ut(q), r)
}

/// inverse of a modulo m (coprime), degree below deg m
fn uinv(a: &[Q], m: &[Q]) -> Option<UP> {
    // extended Euclid on (m, a mod m), tracking the coefficient of a
    let (mut r0, mut r1) = (m.to_vec(), udivrem(a, m).1);
    let (mut t0, mut t1): (UP, UP) = (vec![], vec![Q::one()]);
    while !r1.is_empty() {
        let (q, r) = udivrem(&r0, &r1);
        let t = usub(&t0, &umul(&q, &t1));
        r0 = r1;
        r1 = r;
        t0 = t1;
        t1 = t;
    }
    if r0.len() != 1 {
        return None;
    }
    let c = r0[0].clone();
    let inv: UP = t0.iter().map(|x| x / &c).collect();
    Some(udivrem(&inv, m).1)
}

fn upow(a: &[Q], e: u32) -> UP {
    let mut r = vec![Q::one()];
    for _ in 0..e {
        r = umul(&r, a);
    }
    r
}

// ---------- series in y with coefficients in Q[x] ----------

fn ydeg(m: &[u32]) -> u32 {
    m.iter().sum()
}

fn spmul(a: &SP, b: &SP, dmax: u32) -> SP {
    let mut r = SP::new();
    for (ma, pa) in a {
        let da = ydeg(ma);
        for (mb, pb) in b {
            if da + ydeg(mb) > dmax {
                continue;
            }
            let m: Vec<u32> = ma.iter().zip(mb).map(|(x, y)| x + y).collect();
            let p = umul(pa, pb);
            let e = r.entry(m).or_default();
            *e = uadd(e, &p);
        }
    }
    r.retain(|_, p| !p.is_empty());
    r
}

fn spprod(fs: &[&SP], dmax: u32, k: usize) -> SP {
    let mut r = SP::new();
    r.insert(vec![0; k], vec![Q::one()]);
    for f in fs {
        r = spmul(&r, f, dmax);
    }
    r
}

// ---------- rational polynomials in all variables ----------

fn qp_from(f: &MP) -> QP {
    f.iter()
        .map(|(e, c)| (e.clone(), Q::from_integer(c.clone())))
        .collect()
}

fn qp_mul(a: &QP, b: &QP) -> QP {
    let mut r = QP::new();
    for (ea, ca) in a {
        for (eb, cb) in b {
            let e: Vec<u32> = ea.iter().zip(eb).map(|(x, y)| x + y).collect();
            *r.entry(e).or_insert_with(Q::zero) += ca * cb;
        }
    }
    r.retain(|_, c| !c.is_zero());
    r
}

/// exact quotient a / b (lex order), None when b does not divide a
fn qp_div(a: &QP, b: &QP) -> Option<QP> {
    let (lb, cb) = b.iter().next_back()?;
    let mut r = a.clone();
    let mut q = QP::new();
    let mut steps = 0usize;
    while let Some((lr, cr)) = r.iter().next_back() {
        steps += 1;
        if steps > 200_000 {
            return None;
        }
        if lr.iter().zip(lb).any(|(x, y)| x < y) {
            return None;
        }
        let m: Vec<u32> = lr.iter().zip(lb).map(|(x, y)| x - y).collect();
        let c = cr / cb;
        for (e, cc) in b {
            let k: Vec<u32> = e.iter().zip(&m).map(|(x, y)| x + y).collect();
            let v = r.entry(k.clone()).or_insert_with(Q::zero);
            *v -= &c * cc;
            if v.is_zero() {
                r.remove(&k);
            }
        }
        *q.entry(m).or_insert_with(Q::zero) += c;
    }
    Some(q)
}

fn mp_div(a: &MP, b: &MP) -> Option<MP> {
    let q = qp_div(&qp_from(a), &qp_from(b))?;
    q.into_iter()
        .map(|(e, c)| c.is_integer().then(|| (e, c.to_integer())))
        .collect()
}

fn mp_mul(a: &MP, b: &MP) -> MP {
    let mut r = MP::new();
    for (ea, ca) in a {
        for (eb, cb) in b {
            let e: Vec<u32> = ea.iter().zip(eb).map(|(x, y)| x + y).collect();
            *r.entry(e).or_insert_with(BigInt::zero) += ca * cb;
        }
    }
    r.retain(|_, c| !c.is_zero());
    r
}

/// integer primitive part with a positive leading (lex largest) coefficient
fn qp_to_prim(f: &QP) -> MP {
    let den = f.values().fold(BigInt::one(), |a, c| a.lcm(c.denom()));
    let mut g = BigInt::zero();
    let z: Vec<(Vec<u32>, BigInt)> = f
        .iter()
        .map(|(e, c)| {
            let v = (c * Q::from_integer(den.clone())).to_integer();
            g = g.gcd(&v);
            (e.clone(), v)
        })
        .collect();
    if f.iter().next_back().is_some_and(|(_, c)| c.is_negative()) {
        g = -g;
    }
    z.into_iter().map(|(e, c)| (e, c / &g)).collect()
}

/// substitute y_v -> y_v + a_v for every variable v with a_v != 0
fn qp_shift(f: &QP, a: &[i64]) -> QP {
    let mut cur = f.clone();
    for (v, &av) in a.iter().enumerate() {
        if av == 0 {
            continue;
        }
        let a = Q::from_integer(BigInt::from(av));
        let mut r = QP::new();
        for (e, c) in &cur {
            let p = e[v];
            // (y + a)^p = sum binom(p, j) y^j a^(p-j)
            let mut binom = BigInt::one();
            for j in 0..=p {
                let mut k = e.clone();
                k[v] = j;
                let t = c * Q::from_integer(binom.clone()) * pow_q(&a, p - j);
                *r.entry(k).or_insert_with(Q::zero) += t;
                binom = binom * BigInt::from(p - j) / BigInt::from(j + 1);
            }
        }
        r.retain(|_, c| !c.is_zero());
        cur = r;
        if cur.len() > MAX_TERMS {
            return cur;
        }
    }
    cur
}

fn pow_q(a: &Q, k: u32) -> Q {
    let mut r = Q::one();
    for _ in 0..k {
        r *= a;
    }
    r
}

fn used(f: &MP, nv: usize) -> Vec<usize> {
    (0..nv).filter(|&i| f.keys().any(|e| e[i] > 0)).collect()
}

fn degree_in(f: &MP, v: usize) -> u32 {
    f.keys().map(|e| e[v]).max().unwrap_or(0)
}

/// coefficients of f in variable v (v's exponent set to 0)
fn coeffs_in(f: &MP, v: usize) -> BTreeMap<u32, MP> {
    let mut out: BTreeMap<u32, MP> = BTreeMap::new();
    for (e, c) in f {
        let mut k = e.clone();
        k[v] = 0;
        out.entry(e[v]).or_default().insert(k, c.clone());
    }
    out
}

fn is_const(f: &MP) -> bool {
    f.keys().all(|e| e.iter().all(|&x| x == 0))
}

// ---------- the driver ----------

struct Out {
    unit: BigInt,
    fs: Vec<(MP, u32)>,
}

impl Out {
    fn push(&mut self, f: MP, m: u32) {
        match self.fs.iter_mut().find(|(g, _)| *g == f) {
            Some((_, k)) => *k += m,
            None => self.fs.push((f, m)),
        }
    }
}

/// Factor f (integer coefficients, nv variables) into irreducibles over Q:
/// (constant, [(primitive factor, multiplicity)]). None when it is too large
/// for this method.
pub fn factor(terms: &[MTerm], nv: usize) -> Option<(BigInt, Vec<(Vec<MTerm>, u32)>)> {
    let mut f = MP::new();
    for (e, c) in terms {
        *f.entry(e.clone()).or_insert_with(BigInt::zero) += c;
    }
    f.retain(|_, c| !c.is_zero());
    if f.is_empty() {
        return None;
    }
    let mut out = Out {
        unit: BigInt::one(),
        fs: vec![],
    };
    full(&f, nv, &mut out, 0)?;
    // check: unit * product == f
    let mut p: MP = MP::new();
    p.insert(vec![0; nv], out.unit.clone());
    for (g, m) in &out.fs {
        for _ in 0..*m {
            p = mp_mul(&p, g);
        }
    }
    if p != f {
        return None;
    }
    let mut fs = out.fs;
    fs.sort_by(|a, b| a.0.len().cmp(&b.0.len()).then_with(|| a.0.cmp(&b.0)));
    Some((
        out.unit,
        fs.into_iter()
            .map(|(g, m)| (g.into_iter().collect(), m))
            .collect(),
    ))
}

/// factor f into `out` (unit multiplied in, factors pushed)
fn full(f: &MP, nv: usize, out: &mut Out, depth: usize) -> Option<()> {
    if depth > 40 || f.len() > MAX_TERMS {
        return None;
    }
    // integer content, sign of the leading term
    let mut g = BigInt::zero();
    for c in f.values() {
        g = g.gcd(c);
    }
    if f.iter().next_back().is_some_and(|(_, c)| c.is_negative()) {
        g = -g;
    }
    out.unit *= &g;
    let mut f: MP = f.iter().map(|(e, c)| (e.clone(), c / &g)).collect();
    // powers of single variables
    for v in 0..nv {
        let k = f.keys().map(|e| e[v]).min().unwrap_or(0);
        if k > 0 {
            let mut x = vec![0; nv];
            x[v] = 1;
            out.push(MP::from([(x, BigInt::one())]), k);
            f = f
                .into_iter()
                .map(|(mut e, c)| {
                    e[v] -= k;
                    (e, c)
                })
                .collect();
        }
    }
    let vs = used(&f, nv);
    if vs.is_empty() {
        out.unit *= f.values().next().cloned().unwrap_or_else(BigInt::one);
        return Some(());
    }
    if vs.len() == 1 {
        return univariate(&f, nv, vs[0], out);
    }
    // content with respect to each variable
    for &v in &vs {
        let cs = coeffs_in(&f, v);
        if cs.len() < 2 {
            continue;
        }
        let c = cs.values().min_by_key(|c| c.len()).unwrap();
        if c.len() < 2 {
            continue;
        }
        let mut sub = Out {
            unit: BigInt::one(),
            fs: vec![],
        };
        full(c, nv, &mut sub, depth + 1)?;
        for (q, m) in sub.fs {
            for _ in 0..m {
                match mp_div(&f, &q) {
                    Some(r) => {
                        f = r;
                        out.push(q.clone(), 1);
                    }
                    None => break,
                }
            }
        }
    }
    let vs = used(&f, nv);
    if vs.is_empty() {
        out.unit *= f.values().next().cloned().unwrap_or_else(BigInt::one);
        return Some(());
    }
    if vs.len() == 1 {
        return univariate(&f, nv, vs[0], out);
    }
    core(&f, nv, &vs, out, depth)
}

fn univariate(f: &MP, nv: usize, v: usize, out: &mut Out) -> Option<()> {
    let d = degree_in(f, v) as usize;
    let mut p = vec![BigInt::zero(); d + 1];
    for (e, c) in f {
        p[e[v] as usize] += c;
    }
    let (c, fs) = factor_zpoly(&p)?;
    out.unit *= c;
    for (q, m) in fs {
        let mut g = MP::new();
        for (k, c) in q.iter().enumerate() {
            if !c.is_zero() {
                let mut e = vec![0; nv];
                e[v] = k as u32;
                g.insert(e, c.clone());
            }
        }
        // positive leading coefficient
        if g.iter().next_back().is_some_and(|(_, c)| c.is_negative()) {
            g = g.into_iter().map(|(e, c)| (e, -c)).collect();
            if m % 2 == 1 {
                out.unit = -out.unit.clone();
            }
        }
        out.push(g, m);
    }
    Some(())
}

/// a small deterministic generator for evaluation points
struct Lcg(u64);
impl Lcg {
    fn next(&mut self, lo: i64, hi: i64) -> i64 {
        self.0 = self
            .0
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        lo + ((self.0 >> 33) % ((hi - lo + 1) as u64)) as i64
    }
}

/// f primitive with respect to each variable, at least two variables used
fn core(f: &MP, nv: usize, vs: &[usize], out: &mut Out, depth: usize) -> Option<()> {
    // main variable: a constant leading coefficient if possible, low degree
    let x = *vs.iter().min_by_key(|&&v| {
        let cs = coeffs_in(f, v);
        let lc = cs.values().next_back().unwrap();
        (!is_const(lc), degree_in(f, v), lc.len())
    })?;
    let n = degree_in(f, x);
    let cs = coeffs_in(f, x);
    let lc = cs[&n].clone();
    let ys: Vec<usize> = vs.iter().copied().filter(|&v| v != x).collect();
    // monic version fm of f in x
    let fq = qp_from(f);
    let fm: QP = if is_const(&lc) {
        let c = Q::from_integer(lc.values().next().unwrap().clone());
        fq.iter().map(|(e, v)| (e.clone(), v / &c)).collect()
    } else {
        // x^n + sum f_k lc^(n-1-k) x^k
        let mut r = QP::new();
        let mut xn = vec![0; nv];
        xn[x] = n;
        r.insert(xn, Q::one());
        let lcq = qp_from(&lc);
        let mut lcpow = QP::from([(vec![0; nv], Q::one())]);
        for k in (0..n).rev() {
            if let Some(ck) = cs.get(&k) {
                for (e, c) in qp_mul(&qp_from(ck), &lcpow) {
                    let mut e = e;
                    e[x] = k;
                    *r.entry(e).or_insert_with(Q::zero) += c;
                }
            }
            lcpow = qp_mul(&lcpow, &lcq);
            if lcpow.len() > MAX_TERMS {
                return None;
            }
        }
        r.retain(|_, c| !c.is_zero());
        r
    };
    if fm.len() > MAX_TERMS {
        return None;
    }
    // evaluation point: the image with the least repetition, then the fewest factors
    let mut rng = Lcg(0x9e37_79b9 ^ (f.len() as u64) ^ ((n as u64) << 20));
    let mut best: Option<(u32, usize, Vec<i64>, Vec<(UP, u32)>)> = None;
    for trial in 0..4 {
        let a: Vec<i64> = (0..nv)
            .map(|v| {
                if trial == 0 || !ys.contains(&v) {
                    0
                } else {
                    let mut t = 0;
                    while t == 0 {
                        t = rng.next(-12, 12);
                    }
                    t
                }
            })
            .collect();
        let img = image(&fm, x, &a, n)?;
        let score: u32 = img.iter().map(|(u, e)| (e - 1) * (u.len() as u32 - 1)).sum();
        let better = match &best {
            None => true,
            Some((s, k, _, _)) => (score, img.len()) < (*s, *k),
        };
        if better {
            best = Some((score, img.len(), a, img));
        }
    }
    let (_, _, a, img) = best?;
    if img.len() == 1 && img[0].1 == 1 {
        // irreducible image: f is irreducible
        out.push(f.clone(), 1);
        return Some(());
    }
    let neg: Vec<i64> = a.iter().map(|t| -t).collect();
    let fs = qp_shift(&fm, &a);
    if fs.len() > MAX_TERMS {
        return None;
    }
    let k = ys.len();
    let to_sp = |p: &QP| -> SP {
        let mut s = SP::new();
        for (e, c) in p {
            let m: Vec<u32> = ys.iter().map(|&v| e[v]).collect();
            let u = s.entry(m).or_default();
            let i = e[x] as usize;
            if u.len() <= i {
                u.resize(i + 1, Q::zero());
            }
            u[i] += c;
        }
        s.retain(|_, u| {
            *u = ut(std::mem::take(u));
            !u.is_empty()
        });
        s
    };
    let from_sp = |s: &SP| -> QP {
        let mut p = QP::new();
        for (m, u) in s {
            for (i, c) in u.iter().enumerate() {
                if c.is_zero() {
                    continue;
                }
                let mut e = vec![0; nv];
                e[x] = i as u32;
                for (j, &v) in ys.iter().enumerate() {
                    e[v] = m[j];
                }
                p.insert(e, c.clone());
            }
        }
        p
    };
    let fsp = to_sp(&fs);
    let dmax = fsp.keys().map(|m| ydeg(m)).max().unwrap_or(0);
    // blocks u_i^e_i, monic
    let blocks: Vec<UP> = img.iter().map(|(u, e)| upow(u, *e)).collect();
    let lifted = hensel(&fsp, &blocks, dmax, k)?;
    // recombination, smallest subsets first
    let r = lifted.len();
    let mut alive: Vec<usize> = (0..r).collect();
    let mut rem = fm.clone();
    let mut found: Vec<(QP, u32)> = vec![];
    let mut s = 1;
    let mut tries = 0usize;
    'outer: while 2 * s <= alive.len() {
        let na = alive.len();
        let mut comb: Vec<usize> = (0..s).collect();
        loop {
            tries += 1;
            if tries > MAX_SUBSETS {
                return None;
            }
            let pick: Vec<usize> = comb.iter().map(|&j| alive[j]).collect();
            let refs: Vec<&SP> = pick.iter().map(|&i| &lifted[i]).collect();
            let g = spprod(&refs, dmax, k);
            let gq = qp_shift(&from_sp(&g), &neg);
            if let Some(q) = qp_div(&rem, &gq) {
                let e = pick.iter().fold(0, |acc, &i| gcd32(acc, img[i].1));
                let root = root_of(&g, &pick, &img, e, dmax, k)
                    .map(|h| qp_shift(&from_sp(&h), &neg))
                    .filter(|h| qp_pow(h, e) == gq);
                match root {
                    Some(h) => found.push((h, e)),
                    None => found.push((gq, 1)),
                }
                rem = q;
                alive.retain(|i| !pick.contains(i));
                continue 'outer;
            }
            // next combination
            let mut i = s;
            loop {
                if i == 0 {
                    s += 1;
                    continue 'outer;
                }
                i -= 1;
                if comb[i] < na - s + i {
                    comb[i] += 1;
                    for j in i + 1..s {
                        comb[j] = comb[j - 1] + 1;
                    }
                    break;
                }
            }
        }
    }
    if !alive.is_empty() {
        let e = alive.iter().fold(0, |acc, &i| gcd32(acc, img[i].1));
        let refs: Vec<&SP> = alive.iter().map(|&i| &lifted[i]).collect();
        let g = spprod(&refs, dmax, k);
        let root = (e > 1)
            .then(|| root_of(&g, &alive, &img, e, dmax, k))
            .flatten()
            .map(|h| qp_shift(&from_sp(&h), &neg))
            .filter(|h| qp_pow(h, e) == rem);
        match root {
            Some(h) => found.push((h, e)),
            None => found.push((rem.clone(), 1)),
        }
    }
    // back from the monic version: g(lc * x), then drop the content in the other variables
    let lc_parts: Vec<MP> = if is_const(&lc) {
        vec![]
    } else {
        let mut sub = Out {
            unit: BigInt::one(),
            fs: vec![],
        };
        full(&lc, nv, &mut sub, depth + 1)?;
        sub.fs.into_iter().map(|(q, _)| q).collect()
    };
    let lcq = qp_from(&lc);
    let mut rest = f.clone();
    for (g, m) in found {
        let g = if is_const(&lc) {
            g
        } else {
            let mut r = QP::new();
            let gc = coeffs_q(&g, x);
            let mut lcpow = QP::from([(vec![0; nv], Q::one())]);
            let top = gc.keys().next_back().copied().unwrap_or(0);
            for kx in 0..=top {
                if let Some(c) = gc.get(&kx) {
                    for (e, v) in qp_mul(c, &lcpow) {
                        let mut e = e;
                        e[x] = kx;
                        *r.entry(e).or_insert_with(Q::zero) += v;
                    }
                }
                lcpow = qp_mul(&lcpow, &lcq);
            }
            r.retain(|_, c| !c.is_zero());
            r
        };
        let mut g = qp_to_prim(&g);
        for q in &lc_parts {
            while let Some(r) = mp_div(&g, q) {
                g = r;
            }
        }
        let g = qp_to_prim(&qp_from(&g));
        // each found piece must divide what is left, m times
        for _ in 0..m {
            rest = mp_div(&rest, &g)?;
        }
        if is_const(&g) {
            continue;
        }
        out.push(g, m);
    }
    if !is_const(&rest) {
        return None;
    }
    out.unit *= rest.values().next().cloned().unwrap_or_else(BigInt::one);
    Some(())
}

fn coeffs_q(f: &QP, v: usize) -> BTreeMap<u32, QP> {
    let mut out: BTreeMap<u32, QP> = BTreeMap::new();
    for (e, c) in f {
        let mut k = e.clone();
        k[v] = 0;
        out.entry(e[v]).or_default().insert(k, c.clone());
    }
    out
}

fn qp_pow(h: &QP, e: u32) -> QP {
    let mut r = QP::from([(vec![0; h.keys().next().map_or(0, |k| k.len())], Q::one())]);
    for _ in 0..e {
        r = qp_mul(&r, h);
    }
    r
}

fn gcd32(a: u32, b: u32) -> u32 {
    if b == 0 {
        a
    } else {
        gcd32(b, a % b)
    }
}

/// the univariate image f(x, a): monic irreducible factors over Q with multiplicities
fn image(fm: &QP, x: usize, a: &[i64], n: u32) -> Option<Vec<(UP, u32)>> {
    let mut u = vec![Q::zero(); n as usize + 1];
    for (e, c) in fm {
        let mut t = c.clone();
        for (v, &k) in e.iter().enumerate() {
            if v != x && k > 0 {
                t *= pow_q(&Q::from_integer(BigInt::from(a[v])), k);
            }
        }
        u[e[x] as usize] += t;
    }
    let u = ut(u);
    if u.len() != n as usize + 1 {
        return None;
    }
    let den = u.iter().fold(BigInt::one(), |acc, c| acc.lcm(c.denom()));
    let z: Vec<BigInt> = u
        .iter()
        .map(|c| (c * Q::from_integer(den.clone())).to_integer())
        .collect();
    let (_, fs) = factor_zpoly(&z)?;
    Some(
        fs.into_iter()
            .map(|(p, m)| {
                let l = Q::from_integer(p.last().unwrap().clone());
                (
                    p.iter().map(|c| Q::from_integer(c.clone()) / &l).collect(),
                    m,
                )
            })
            .collect(),
    )
}

/// lift f = prod blocks (mod y) to f = prod lifted (mod y^(dmax+1))
fn hensel(f: &SP, blocks: &[UP], dmax: u32, k: usize) -> Option<Vec<SP>> {
    let r = blocks.len();
    let whole = blocks.iter().fold(vec![Q::one()], |acc, b| umul(&acc, b));
    // sigma_i: sum sigma_i * whole / b_i = 1
    let mut cof: Vec<UP> = vec![];
    let mut sig: Vec<UP> = vec![];
    for b in blocks {
        let (c, rem) = udivrem(&whole, b);
        if !rem.is_empty() {
            return None;
        }
        sig.push(uinv(&c, b)?);
        cof.push(c);
    }
    let mut lifted: Vec<SP> = blocks
        .iter()
        .map(|b| SP::from([(vec![0; k], b.clone())]))
        .collect();
    if r == 1 {
        return Some(vec![f.clone()]);
    }
    for d in 1..=dmax {
        let refs: Vec<&SP> = lifted.iter().collect();
        let p = spprod(&refs, d, k);
        // degree-d part of f - p
        let mut err: BTreeMap<Vec<u32>, UP> = BTreeMap::new();
        for (m, u) in f {
            if ydeg(m) == d {
                err.insert(m.clone(), u.clone());
            }
        }
        for (m, u) in &p {
            if ydeg(m) == d {
                let e = err.entry(m.clone()).or_default();
                *e = usub(e, u);
            }
        }
        for (m, c) in err {
            if c.is_empty() {
                continue;
            }
            for i in 0..r {
                let delta = udivrem(&umul(&sig[i], &c), &blocks[i]).1;
                if !delta.is_empty() {
                    let e = lifted[i].entry(m.clone()).or_default();
                    *e = uadd(e, &delta);
                }
            }
        }
        if lifted.iter().map(|l| l.len()).sum::<usize>() > MAX_TERMS {
            return None;
        }
    }
    Some(lifted)
}

/// e-th root of the series g = prod of the picked blocks, by Newton's method
fn root_of(
    g: &SP,
    pick: &[usize],
    img: &[(UP, u32)],
    e: u32,
    dmax: u32,
    k: usize,
) -> Option<SP> {
    if e <= 1 {
        return None;
    }
    let h0 = pick
        .iter()
        .fold(vec![Q::one()], |acc, &i| umul(&acc, &upow(&img[i].0, img[i].1 / e)));
    let dh = upow(&h0, e - 1)
        .into_iter()
        .map(|c| c * Q::from_integer(BigInt::from(e)))
        .collect::<UP>();
    let mut h = SP::from([(vec![0; k], h0)]);
    for d in 1..=dmax / e {
        let mut p = SP::from([(vec![0; k], vec![Q::one()])]);
        for _ in 0..e {
            p = spmul(&p, &h, d);
        }
        let mut err: BTreeMap<Vec<u32>, UP> = BTreeMap::new();
        for (m, u) in g {
            if ydeg(m) == d {
                err.insert(m.clone(), u.clone());
            }
        }
        for (m, u) in &p {
            if ydeg(m) == d {
                let x = err.entry(m.clone()).or_default();
                *x = usub(x, u);
            }
        }
        for (m, c) in err {
            if c.is_empty() {
                continue;
            }
            let (q, r) = udivrem(&c, &dh);
            if !r.is_empty() {
                return None;
            }
            h.insert(m, q);
        }
    }
    Some(h)
}
