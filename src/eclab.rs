//! The ECC lab: elliptic curves y^2 = x^3 + a x + b over the integers mod a
//! prime p < 2^62, a seeded generator of discrete-logarithm challenges, the
//! textbook ways to solve them (stepping, baby-step giant-step, Pollard rho,
//! Pohlig-Hellman), and the scoreboard that runs a method on curves of growing
//! size and fits how its cost scales.
//!
//! Cost is counted in point additions, so results are the same on every
//! machine and in the browser. This file uses only the standard library.

use std::cell::Cell;
use std::collections::HashMap;

// ---------- work ----------

thread_local! {
    static ADDS: Cell<u64> = const { Cell::new(0) };
}

/// Point additions done on this thread since the last `reset_work`.
pub fn work() -> u64 {
    ADDS.with(|c| c.get())
}

pub fn reset_work() {
    ADDS.with(|c| c.set(0));
}

// ---------- arithmetic mod p ----------

#[inline]
fn mulmod(a: u64, b: u64, p: u64) -> u64 {
    ((a as u128 * b as u128) % p as u128) as u64
}

#[inline]
fn addmod(a: u64, b: u64, p: u64) -> u64 {
    // a, b < p < 2^62, so the sum fits
    let s = a + b;
    if s >= p { s - p } else { s }
}

#[inline]
fn submod(a: u64, b: u64, p: u64) -> u64 {
    if a >= b { a - b } else { a + p - b }
}

pub fn powmod(mut a: u64, mut e: u64, p: u64) -> u64 {
    let mut r = 1 % p;
    a %= p;
    while e > 0 {
        if e & 1 == 1 {
            r = mulmod(r, a, p);
        }
        a = mulmod(a, a, p);
        e >>= 1;
    }
    r
}

/// the inverse of a mod n (extended Euclid), when gcd(a, n) = 1
pub fn invmod(a: u64, n: u64) -> Option<u64> {
    let (mut r0, mut r1) = (n as i128, (a % n) as i128);
    let (mut t0, mut t1) = (0i128, 1i128);
    while r1 != 0 {
        let q = r0 / r1;
        (r0, r1) = (r1, r0 - q * r1);
        (t0, t1) = (t1, t0 - q * t1);
    }
    (r0 == 1).then(|| t0.rem_euclid(n as i128) as u64)
}

fn isqrt(n: u64) -> u64 {
    let mut r = (n as f64).sqrt() as u64;
    while (r as u128) * (r as u128) > n as u128 {
        r -= 1;
    }
    while ((r + 1) as u128) * ((r + 1) as u128) <= n as u128 {
        r += 1;
    }
    r
}

/// Miller-Rabin with bases that decide every n < 2^64
pub fn is_prime(n: u64) -> bool {
    const SMALL: [u64; 12] = [2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37];
    if n < 2 {
        return false;
    }
    for q in SMALL {
        if n.is_multiple_of(q) {
            return n == q;
        }
    }
    let (mut d, mut s) = (n - 1, 0);
    while d % 2 == 0 {
        d /= 2;
        s += 1;
    }
    'base: for a in SMALL {
        let mut x = powmod(a, d, n);
        if x == 1 || x == n - 1 {
            continue;
        }
        for _ in 1..s {
            x = ((x as u128 * x as u128) % n as u128) as u64;
            if x == n - 1 {
                continue 'base;
            }
        }
        return false;
    }
    true
}

fn next_prime(mut n: u64) -> u64 {
    loop {
        n += 1;
        if is_prime(n) {
            return n;
        }
    }
}

fn gcd(mut a: u64, mut b: u64) -> u64 {
    while b != 0 {
        (a, b) = (b, a % b);
    }
    a
}

/// the prime factorization of n as (prime, exponent), smallest prime first
pub fn factor(mut n: u64) -> Vec<(u64, u32)> {
    fn rho(n: u64) -> u64 {
        // n is odd, composite and has no factor below 1000
        let mut c = 1;
        loop {
            let f = |x: u64| addmod(mulmod(x, x, n), c, n);
            let (mut x, mut y, mut d) = (2, 2, 1);
            while d == 1 {
                x = f(x);
                y = f(f(y));
                d = gcd(x.abs_diff(y), n);
            }
            if d != n {
                return d;
            }
            c += 1;
        }
    }
    fn split(n: u64, out: &mut Vec<u64>) {
        if n == 1 {
            return;
        }
        if is_prime(n) {
            out.push(n);
            return;
        }
        let d = rho(n);
        split(d, out);
        split(n / d, out);
    }
    let mut primes = vec![];
    let mut q = 2;
    while q < 1000 && q * q <= n {
        while n.is_multiple_of(q) {
            primes.push(q);
            n /= q;
        }
        q += 1;
    }
    split(n, &mut primes);
    primes.sort_unstable();
    let mut out: Vec<(u64, u32)> = vec![];
    for q in primes {
        match out.last_mut() {
            Some(l) if l.0 == q => l.1 += 1,
            _ => out.push((q, 1)),
        }
    }
    out
}

/// A small seeded generator (splitmix64): the same seed gives the same numbers.
pub struct Rng(u64);

impl Rng {
    pub fn new(seed: u64) -> Rng {
        Rng(seed)
    }
    pub fn next_u64(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        z ^ (z >> 31)
    }
    /// a number below n
    pub fn below(&mut self, n: u64) -> u64 {
        self.next_u64() % n
    }
}

// ---------- curves and points ----------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Curve {
    pub a: u64,
    pub b: u64,
    pub p: u64,
}

/// A point (x, y), or None for the point at infinity, the zero of the group.
pub type Point = Option<(u64, u64)>;

impl Curve {
    pub fn new(a: i128, b: i128, p: u64) -> Result<Curve, String> {
        if !(5..1 << 62).contains(&p) || !is_prime(p) {
            return Err("ec: p must be a prime above 3 and below 2^62".into());
        }
        let c = Curve {
            a: a.rem_euclid(p as i128) as u64,
            b: b.rem_euclid(p as i128) as u64,
            p,
        };
        if c.singular() {
            return Err(
                "ec: this curve is singular (4a^3 + 27b^2 = 0 mod p), choose other a, b".into(),
            );
        }
        Ok(c)
    }

    fn singular(&self) -> bool {
        let p = self.p;
        let a3 = mulmod(mulmod(self.a, self.a, p), self.a, p);
        let b2 = mulmod(self.b, self.b, p);
        addmod(mulmod(4, a3, p), mulmod(27 % p, b2, p), p) == 0
    }

    /// x^3 + a x + b
    fn rhs(&self, x: u64) -> u64 {
        let p = self.p;
        let x = x % p;
        addmod(mulmod(addmod(mulmod(x, x, p), self.a, p), x, p), self.b, p)
    }

    pub fn on(&self, pt: Point) -> bool {
        match pt {
            None => true,
            Some((x, y)) => x < self.p && y < self.p && mulmod(y, y, self.p) == self.rhs(x),
        }
    }

    pub fn neg(&self, pt: Point) -> Point {
        pt.map(|(x, y)| (x, if y == 0 { 0 } else { self.p - y }))
    }

    /// P + Q; counts one unit of work
    pub fn add(&self, pt: Point, qt: Point) -> Point {
        ADDS.with(|c| c.set(c.get() + 1));
        let (Some((x1, y1)), Some((x2, y2))) = (pt, qt) else {
            return pt.or(qt);
        };
        let p = self.p;
        let s = if x1 == x2 {
            if addmod(y1, y2, p) == 0 {
                return None;
            }
            let num = addmod(mulmod(3, mulmod(x1, x1, p), p), self.a, p);
            mulmod(num, invmod(addmod(y1, y1, p), p)?, p)
        } else {
            mulmod(submod(y2, y1, p), invmod(submod(x2, x1, p), p)?, p)
        };
        let x3 = submod(submod(mulmod(s, s, p), x1, p), x2, p);
        Some((x3, submod(mulmod(s, submod(x1, x3, p), p), y1, p)))
    }

    /// k P by doubling and adding
    pub fn mul(&self, mut k: u64, mut pt: Point) -> Point {
        let mut r = None;
        while k > 0 {
            if k & 1 == 1 {
                r = self.add(r, pt);
            }
            k >>= 1;
            if k > 0 {
                pt = self.add(pt, pt);
            }
        }
        r
    }

    /// the point with this x, or with the next x that has one
    pub fn point_at(&self, x: u64) -> (u64, u64) {
        let mut x = x % self.p;
        loop {
            if let Some(y) = sqrt_mod(self.rhs(x), self.p) {
                return (x, y);
            }
            x = (x + 1) % self.p;
        }
    }

    /// every point except infinity (for small p)
    pub fn points(&self) -> Vec<(u64, u64)> {
        let mut out = vec![];
        for x in 0..self.p {
            match sqrt_mod(self.rhs(x), self.p) {
                Some(0) => out.push((x, 0)),
                Some(y) => {
                    out.push((x, y));
                    out.push((x, self.p - y));
                }
                None => {}
            }
        }
        out
    }

    /// the curve with p + 1 + t points when this one has p + 1 - t
    fn twist(&self) -> Curve {
        let p = self.p;
        let mut d = 2;
        while powmod(d, (p - 1) / 2, p) == 1 {
            d += 1;
        }
        let d2 = mulmod(d, d, p);
        Curve {
            a: mulmod(self.a, d2, p),
            b: mulmod(self.b, mulmod(d2, d, p), p),
            p,
        }
    }

    /// The multiples N of the order of P with |N - (p + 1)| <= 2 sqrt(p),
    /// by baby steps and giant steps.
    fn hasse_multiples(&self, pt: Point) -> Vec<u64> {
        let p = self.p;
        let w = isqrt(4 * p) + 1;
        let (lo, hi) = (p + 1 - w, p + 1 + w);
        let m = isqrt(2 * w) + 1;
        let mut baby: HashMap<Point, u64> = HashMap::new();
        let mut b = None;
        for j in 0..m {
            if j > 0 && b.is_none() {
                // the order of P is j: every multiple of j in the interval
                let first = lo.div_ceil(j) * j;
                return (first..=hi).step_by(j as usize).collect();
            }
            baby.insert(b, j);
            b = self.add(b, pt);
        }
        // b = m P; (lo + i m) P = -(j P) means N = lo + i m + j
        let mut g = self.mul(lo, pt);
        let mut out = vec![];
        for i in 0..=m {
            if let Some(j) = baby.get(&self.neg(g)) {
                let n = lo + i * m + j;
                if n <= hi {
                    out.push(n);
                }
            }
            g = self.add(g, b);
        }
        out
    }

    /// The number of points, infinity included.
    pub fn count(&self) -> u64 {
        let p = self.p;
        if p < 500 {
            let mut n = p + 1;
            for x in 0..p {
                let v = self.rhs(x);
                if v != 0 {
                    if powmod(v, (p - 1) / 2, p) == 1 {
                        n += 1;
                    } else {
                        n -= 1;
                    }
                }
            }
            return n;
        }
        // Shanks and Mestre: the orders of a few points, on the curve and on
        // its twist, leave one group order in the Hasse interval
        let tw = self.twist();
        let mut cand: Option<Vec<u64>> = None;
        for t in 0u64.. {
            let x = 7919 * (t / 2 + 1) + 1;
            let c: Vec<u64> = if t % 2 == 0 {
                self.hasse_multiples(Some(self.point_at(x)))
            } else {
                tw.hasse_multiples(Some(tw.point_at(x)))
                    .into_iter()
                    .map(|n| 2 * p + 2 - n)
                    .collect()
            };
            let now = match cand {
                None => c,
                Some(old) => old.into_iter().filter(|n| c.contains(n)).collect(),
            };
            if now.len() == 1 {
                return now[0];
            }
            cand = Some(now);
        }
        unreachable!()
    }

    /// The order of P, given the group order (or any multiple of the order of P).
    pub fn order(&self, pt: Point, group: u64) -> u64 {
        let mut n = group;
        for (q, _) in factor(group) {
            while n.is_multiple_of(q) && self.mul(n / q, pt).is_none() {
                n /= q;
            }
        }
        n
    }
}

/// A square root of v mod p (Tonelli-Shanks), or None when v is not a square.
pub fn sqrt_mod(v: u64, p: u64) -> Option<u64> {
    let v = v % p;
    if v == 0 {
        return Some(0);
    }
    if powmod(v, (p - 1) / 2, p) != 1 {
        return None;
    }
    if p % 4 == 3 {
        return Some(powmod(v, (p + 1) / 4, p));
    }
    let (mut q, mut s) = (p - 1, 0u32);
    while q % 2 == 0 {
        q /= 2;
        s += 1;
    }
    let mut z = 2;
    while powmod(z, (p - 1) / 2, p) != p - 1 {
        z += 1;
    }
    let mut c = powmod(z, q, p);
    let mut r = powmod(v, q.div_ceil(2), p);
    let mut t = powmod(v, q, p);
    while t != 1 {
        let (mut i, mut u) = (0u32, t);
        while u != 1 {
            u = mulmod(u, u, p);
            i += 1;
        }
        let w = powmod(c, 1 << (s - i - 1), p);
        r = mulmod(r, w, p);
        c = mulmod(w, w, p);
        t = mulmod(t, c, p);
        s = i;
    }
    Some(r)
}

// ---------- challenges ----------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    /// the group order is prime, as on real curves
    Prime,
    /// every prime factor of the group order is below sqrt(p): what Pohlig-Hellman uses
    Smooth,
}

/// A discrete logarithm challenge: find k with Q = k G, where G has order n.
#[derive(Clone, Debug)]
pub struct Problem {
    pub curve: Curve,
    pub g: (u64, u64),
    /// the order of g
    pub n: u64,
    /// the number of points of the curve
    pub group: u64,
    pub bits: u32,
    /// the secret, kept so that an answer can be checked
    pub k: u64,
    pub q: Point,
}

pub const MIN_BITS: u32 = 6;
pub const MAX_BITS: u32 = 60;

/// A curve over a prime of that many bits with a base point and a secret,
/// drawn from the seed; the same seed always gives the same challenge.
pub fn problem(bits: u32, seed: u64, kind: Kind) -> Result<Problem, String> {
    if !(MIN_BITS..=MAX_BITS).contains(&bits) {
        return Err(format!("ecproblem: bits from {} to {}", MIN_BITS, MAX_BITS));
    }
    let mut rng = Rng::new(seed ^ ((bits as u64) << 48) ^ ((kind == Kind::Smooth) as u64) << 56);
    let half = 1u64 << (bits - 1);
    let p = loop {
        let p = next_prime(half + rng.below(half - 2 * bits as u64));
        if p < 2 * half {
            break p;
        }
    };
    let (curve, group) = loop {
        let c = Curve {
            a: rng.below(p),
            b: rng.below(p),
            p,
        };
        if c.singular() {
            continue;
        }
        let n = c.count();
        let ok = match kind {
            Kind::Prime => is_prime(n) && n != p,
            Kind::Smooth => {
                let big = factor(n).last().map_or(1, |f| f.0);
                (big as u128) * (big as u128) < p as u128
            }
        };
        if ok {
            break (c, n);
        }
    };
    let mut g = curve.point_at(rng.below(p));
    let mut n = curve.order(Some(g), group);
    if kind == Kind::Smooth {
        // the point of largest order among a few
        for _ in 0..5 {
            let h = curve.point_at(rng.below(p));
            let o = curve.order(Some(h), group);
            if o > n {
                (g, n) = (h, o);
            }
        }
    }
    let k = if n > 2 { 1 + rng.below(n - 1) } else { 1 };
    let q = curve.mul(k, Some(g));
    Ok(Problem {
        curve,
        g,
        n,
        group,
        bits,
        k,
        q,
    })
}

// ---------- discrete logarithms ----------
// Each finds k with q = k g, where g has order n, or gives None when it would
// need more than `limit` point additions.

pub const METHODS: [&str; 4] = ["naive", "bsgs", "rho", "ph"];

pub fn dlog_naive(c: &Curve, g: Point, q: Point, n: u64, limit: u64) -> Option<u64> {
    if n / 2 > limit {
        return None;
    }
    let mut r = None;
    for k in 0..n.min(limit) {
        if r == q {
            return Some(k);
        }
        r = c.add(r, g);
    }
    None
}

pub fn dlog_bsgs(c: &Curve, g: Point, q: Point, n: u64, limit: u64) -> Option<u64> {
    let m = isqrt(n) + 1;
    if 2 * m > limit {
        return None;
    }
    let mut baby: HashMap<Point, u64> = HashMap::with_capacity(m as usize);
    let mut b = None;
    for j in 0..m {
        baby.entry(b).or_insert(j);
        b = c.add(b, g);
    }
    // q - i (m g) = j g gives k = i m + j
    let step = c.neg(b);
    let mut r = q;
    for i in 0..=m {
        if let Some(j) = baby.get(&r) {
            return Some((i * m + j) % n);
        }
        r = c.add(r, step);
    }
    None
}

pub fn dlog_rho(c: &Curve, g: Point, q: Point, n: u64, limit: u64) -> Option<u64> {
    if 4 * isqrt(n) > limit {
        return None;
    }
    // the walk keeps a point r = a g + b q and its a, b
    let step = |(r, a, b): (Point, u64, u64)| -> (Point, u64, u64) {
        match r.map_or(0, |(x, _)| x % 3) {
            0 => (c.add(r, g), addmod(a, 1 % n, n), b),
            1 => (c.add(r, r), addmod(a, a, n), addmod(b, b, n)),
            _ => (c.add(r, q), a, addmod(b, 1 % n, n)),
        }
    };
    let start_work = work();
    for start in 1..=20u64 {
        let mut t = (c.mul(start, g), start % n, 0);
        let mut h = t;
        loop {
            t = step(t);
            h = step(step(h));
            if t.0 == h.0 {
                break;
            }
            if work() - start_work > limit {
                return None;
            }
        }
        // t.a g + t.b q = h.a g + h.b q
        let d = submod(h.2, t.2, n);
        let a = submod(t.1, h.1, n);
        let f = gcd(d, n);
        if f == 1 {
            return Some(mulmod(a, invmod(d, n)?, n));
        }
        // d k = a mod n fixes k mod n/f when n is not prime: try the f candidates
        if f <= 4096 && a.is_multiple_of(f) {
            let m = n / f;
            if let Some(inv) = invmod(d / f % m, m) {
                let k0 = mulmod(a / f % m, inv, m);
                let (base, stride) = (c.mul(k0, g), c.mul(m, g));
                let mut r = base;
                for i in 0..f {
                    if r == q {
                        return Some(k0 + i * m);
                    }
                    r = c.add(r, stride);
                }
            }
        }
    }
    None
}

/// Pohlig-Hellman: solve in each prime-power part of n, then combine.
/// Fast exactly when n has only small prime factors.
pub fn dlog_ph(c: &Curve, g: Point, q: Point, n: u64, limit: u64) -> Option<u64> {
    let (mut k, mut modulus) = (0u64, 1u64);
    for (f, e) in factor(n) {
        let g0 = c.mul(n / f, g);
        let (mut x, mut fi) = (0u64, 1u64);
        for _ in 0..e {
            // the next base-f digit of k mod f^e
            let rest = c.add(q, c.neg(c.mul(x, g)));
            let r = c.mul(n / (fi * f), rest);
            let d = dlog_bsgs(c, g0, r, f, limit)?;
            x += d * fi;
            fi *= f;
        }
        // combine k mod modulus with x mod fi
        let inv = invmod(modulus % fi, fi)?;
        let t = mulmod(submod(x, k % fi, fi), inv, fi);
        k += modulus * t;
        modulus *= fi;
    }
    Some(k % n)
}

/// What one run of a method gave.
#[derive(Clone, Debug)]
pub struct Run {
    pub k: Option<u64>,
    /// point additions spent
    pub work: u64,
    /// whether k G = Q
    pub solved: bool,
}

/// Runs a method on a challenge with at most `limit` point additions.
pub fn run(method: &str, pr: &Problem, limit: u64) -> Result<Run, String> {
    let (c, g) = (&pr.curve, Some(pr.g));
    reset_work();
    let k = match method {
        "naive" => dlog_naive(c, g, pr.q, pr.n, limit),
        "bsgs" => dlog_bsgs(c, g, pr.q, pr.n, limit),
        "rho" => dlog_rho(c, g, pr.q, pr.n, limit),
        "ph" => dlog_ph(c, g, pr.q, pr.n, limit),
        _ => {
            return Err(format!(
                "eclabrun: unknown method {}: use one of {}",
                method,
                METHODS.join(", ")
            ));
        }
    };
    let spent = work();
    let solved = k.is_some_and(|k| c.mul(k, g) == pr.q);
    Ok(Run {
        k,
        work: spent,
        solved,
    })
}

/// One size of the scoreboard: the median work of each method, None once a
/// method has solved nothing.
pub struct Row {
    pub bits: u32,
    pub work: Vec<Option<f64>>,
}

pub struct Scores {
    pub methods: Vec<String>,
    pub rows: Vec<Row>,
    /// e in work ~ n^e for each method (1 for naive, 1/2 for bsgs and rho)
    pub exponent: Vec<Option<f64>>,
}

/// Runs the methods on `trials` prime-order challenges of each size. A method
/// stops at the first size where it solves nothing within the limit.
pub fn scoreboard(
    methods: &[&str],
    sizes: &[u32],
    trials: u64,
    limit: u64,
) -> Result<Scores, String> {
    let mut alive = vec![true; methods.len()];
    let mut rows = vec![];
    for &bits in sizes {
        let probs: Vec<Problem> = (1..=trials)
            .map(|t| problem(bits, t, Kind::Prime))
            .collect::<Result<_, _>>()?;
        let mut row = vec![];
        for (j, m) in methods.iter().enumerate() {
            let mut w: Vec<f64> = vec![];
            if alive[j] {
                for pr in &probs {
                    let r = run(m, pr, limit)?;
                    if r.solved {
                        w.push(r.work as f64);
                    }
                }
            }
            if w.is_empty() {
                alive[j] = false;
                row.push(None);
            } else {
                w.sort_by(|a, b| a.partial_cmp(b).unwrap());
                let k = w.len();
                row.push(Some(if k % 2 == 1 {
                    w[k / 2]
                } else {
                    (w[k / 2 - 1] + w[k / 2]) / 2.0
                }));
            }
        }
        rows.push(Row { bits, work: row });
    }
    // least-squares slope of log2(work) against bits
    let exponent = (0..methods.len())
        .map(|j| {
            let pts: Vec<(f64, f64)> = rows
                .iter()
                .filter_map(|r| r.work[j].map(|w| (r.bits as f64, w.max(1.0).log2())))
                .collect();
            if pts.len() < 2 {
                return None;
            }
            let k = pts.len() as f64;
            let mx = pts.iter().map(|p| p.0).sum::<f64>() / k;
            let my = pts.iter().map(|p| p.1).sum::<f64>() / k;
            let sxy: f64 = pts.iter().map(|p| (p.0 - mx) * (p.1 - my)).sum();
            let sxx: f64 = pts.iter().map(|p| (p.0 - mx) * (p.0 - mx)).sum();
            Some(sxy / sxx)
        })
        .collect();
    Ok(Scores {
        methods: methods.iter().map(|m| m.to_string()).collect(),
        rows,
        exponent,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn group_law_on_small_curves() {
        let e = Curve::new(-1, 0, 5).unwrap();
        assert_eq!(e.points().len() + 1, 8);
        assert_eq!(e.add(Some((2, 1)), Some((2, 1))), Some((0, 0)));
        assert_eq!(e.mul(8, Some((2, 1))), None);
        let e = Curve::new(2, 3, 97).unwrap();
        let p = Some((3, 91));
        assert!(e.on(p));
        assert_eq!(e.mul(2, p), Some((80, 87)));
        assert_eq!(e.mul(4, p), Some((3, 6)));
        assert_eq!(e.mul(5, p), None);
        assert_eq!(e.add(e.mul(2, p), e.mul(3, p)), None);
        assert_eq!(e.order(p, 100), 5);
        assert_eq!(e.points().len(), 99);
        assert!(Curve::new(0, 0, 7).is_err());
        assert!(Curve::new(1, 1, 15).is_err());
    }

    #[test]
    fn counts_match_known_orders() {
        assert_eq!(Curve::new(2, 3, 97).unwrap().count(), 100);
        assert_eq!(Curve::new(5, 7, 1009).unwrap().count(), 966);
        assert_eq!(Curve::new(123, 456, 10007).unwrap().count(), 10152);
        assert_eq!(Curve::new(1, 1, 65537).unwrap().count(), 65582);
        // the fast count agrees with counting one x at a time
        let mut rng = Rng::new(5);
        for p in [503u64, 541, 1009, 4093, 20011] {
            for _ in 0..20 {
                let c = Curve {
                    a: rng.below(p),
                    b: rng.below(p),
                    p,
                };
                if c.singular() {
                    continue;
                }
                let mut n = p + 1;
                for x in 0..p {
                    let v = c.rhs(x);
                    if v != 0 {
                        if powmod(v, (p - 1) / 2, p) == 1 {
                            n += 1
                        } else {
                            n -= 1
                        }
                    }
                }
                assert_eq!(c.count(), n, "{:?}", c);
            }
        }
    }

    #[test]
    fn square_roots_and_factors() {
        for p in [13u64, 17, 97, 65537, 1_000_000_007] {
            for v in 1..50u64 {
                if let Some(r) = sqrt_mod(v, p) {
                    assert_eq!(mulmod(r, r, p), v % p);
                }
            }
        }
        assert_eq!(sqrt_mod(10, 13).map(|r| r.min(13 - r)), Some(6));
        assert_eq!(factor(13584552), vec![(2, 3), (3, 1), (566023, 1)]);
        assert_eq!(factor(1), vec![]);
        assert_eq!(
            factor(1_000_000_007 * 998_244_353),
            vec![(998_244_353, 1), (1_000_000_007, 1)]
        );
    }

    #[test]
    fn every_method_finds_the_secret() {
        for bits in [8, 12, 16, 20, 28] {
            for seed in 1..=3 {
                let pr = problem(bits, seed, Kind::Prime).unwrap();
                assert!(is_prime(pr.n) && pr.n == pr.group);
                assert!(pr.curve.on(Some(pr.g)) && pr.curve.on(pr.q));
                assert_eq!(pr.curve.mul(pr.n, Some(pr.g)), None);
                for m in ["bsgs", "rho", "ph"] {
                    let r = run(m, &pr, 1_000_000).unwrap();
                    assert!(r.solved, "{} on {} bits", m, bits);
                    assert_eq!(r.k, Some(pr.k));
                }
                if bits <= 16 {
                    assert_eq!(run("naive", &pr, 1_000_000).unwrap().k, Some(pr.k));
                }
            }
        }
        assert!(run("foo", &problem(8, 1, Kind::Prime).unwrap(), 10).is_err());
        assert!(problem(5, 1, Kind::Prime).is_err());
    }

    #[test]
    fn a_smooth_order_falls_to_pohlig_hellman() {
        for seed in 1..=3 {
            let pr = problem(32, seed, Kind::Smooth).unwrap();
            let big = factor(pr.group).last().unwrap().0;
            assert!(big * big < pr.curve.p);
            // rho also copes with an order that is not prime
            assert_eq!(run("rho", &pr, 1_000_000).unwrap().k, Some(pr.k));
            let ph = run("ph", &pr, 1_000_000).unwrap();
            let bs = run("bsgs", &pr, 1_000_000).unwrap();
            assert!(ph.solved && bs.solved);
            assert_eq!(ph.k, Some(pr.k));
            assert!(ph.work * 4 < bs.work, "ph {} bsgs {}", ph.work, bs.work);
        }
    }

    #[test]
    fn work_grows_as_theory_says() {
        // stepping costs k itself, which is anywhere below n: many trials steady the median
        let s = scoreboard(&["naive"], &[8, 10, 12, 14, 16], 25, 200_000).unwrap();
        let e = s.exponent[0].unwrap();
        assert!((e - 1.0).abs() < 0.15, "naive {}", e);
        let s = scoreboard(&["naive", "bsgs", "rho"], &[12, 16, 20, 24, 28], 7, 200_000).unwrap();
        let (b, r) = (s.exponent[1].unwrap(), s.exponent[2].unwrap());
        assert!((b - 0.5).abs() < 0.05, "bsgs {}", b);
        assert!((r - 0.5).abs() < 0.1, "rho {}", r);
        // naive gives up once n/2 passes the limit
        assert!(s.rows.last().unwrap().work[0].is_none());
    }

    #[test]
    fn large_primes_stay_exact() {
        let pr = problem(44, 1, Kind::Prime).unwrap();
        assert!(pr.curve.p > 1 << 43);
        assert_eq!(pr.curve.mul(pr.n, Some(pr.g)), None);
        assert!(run("bsgs", &pr, 1000).unwrap().k.is_none());
        // near the 2^62 limit the group law still holds: (j + k) P = j P + k P
        let p = next_prime((1 << 62) - 1000);
        assert!(p < 1 << 62);
        let c = Curve::new(-3, 7, p).unwrap();
        let pt = Some(c.point_at(12345));
        let (j, k) = (0x1234_5678_9abc_def1u64 % p, 0x0fed_cba9_8765_4321u64 % p);
        let sum = c.add(c.mul(j, pt), c.mul(k, pt));
        assert!(c.on(sum));
        assert_eq!(sum, c.mul(j + k, pt));
        assert_eq!(c.add(sum, c.neg(sum)), None);
    }
}
