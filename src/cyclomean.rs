//! The mean of the k-th coefficient over all cyclotomic polynomials, and of its powers.
//!
//! Write a_m(k) for the coefficient of x^k in Phi_m(x). Its mean over all
//! m >= 1 is e_k / zeta(2), with e_k = b(k) / D_k rational, D_k = k * prod
//! (p + 1) over the primes p <= k, and b(k) the integers of OEIS A086811
//! (Gallot, Moree and Hommersom). b(k) is a divisor sum
//!
//!   2 b(k) = sum over t | k of L sum over R(t) <= S <= P of
//!            (prod of the primes of P not in S) [x^L] (F_S + 1/F_S),
//!
//! with L = k/t, P the primes up to k, R(t) the primes of t, and
//! F_S = prod over subsets U of S of (1 - x^(d_U))^((-1)^|U|), d_U the
//! product of U. Adjoining a prime p to S turns F_S(x) into F_S(x)/F_S(x^p).
//!
//! The sum runs over 2^pi(k) sets; these facts make it small:
//! * primes above L only scale the sum, since F_S(x^p) = 1 mod x^(L+1);
//! * for odd S, F_{S+2}(x) = 1/F_S(-x), so the prime 2 is a factor
//!   2 + (-1)^L (or (-1)^L when 2 | t);
//! * write log F_T as a sum over m <= L; a term meets the primes of T that
//!   divide m. Take theta, the least odd prime with theta (theta' + theta'') > L
//!   for the next two primes. Primes from theta on meet at most in pairs
//!   (p q <= L) and never two pairs at once, so the mean over them is
//!     prod_p (w_out + w_in F_S(x^p)^-s)
//!       * (1 + sum over pairs of rho_p(x^p) rho_q(x^q) (F_S(x^(p q))^s - 1)),
//!   s = +-1 the orientation, w the weights of p in or out of T, rho_p the
//!   included share of the factor of p, all from F_S truncated to degree L/p.
//!
//! What is left is a walk over the subsets S of the odd primes below theta
//! (2^10 sets at k = 3076). A prime that pairs with no other is multiplied in
//! as soon as every prime up to L/p is decided, so it is shared by many sets.
//! The walk runs in floating point (fast, about 13 digits) or modulo word-size
//! primes that are glued by the Chinese remainder theorem into the exact b(k).
//!
//! The j-th moment, the mean of a_m(k)^j (cyclomoment), is the same divisor sum with
//! ([x^L] F_S^sigma)^j in place of [x^L] F_S^sigma; see MWalk for how the walk carries it.

use num_bigint::BigInt;
use num_traits::{One, ToPrimitive, Zero};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

/// largest k accepted (the exact value of b(k) has about 1.44 k bits)
pub const MAX_K: u64 = 20_000;

/// largest power accepted by the moments
pub const MAX_J: usize = 8;

/// largest k for the j-th moment (j >= 2). The walk costs about L^(j+1) per walked set and
/// holds tensors of (L + 1)^j entries: k = 800 takes about 40 s for j = 2 in floating point.
pub fn max_k_moment(j: usize) -> u64 {
    match j {
        2 => 800,
        3 => 150,
        _ => (1..)
            .take_while(|&k: &u64| ((k + 1) as f64).powi(j as i32) <= 6e6)
            .last()
            .unwrap_or(1),
    }
}

/// arithmetic the walk runs in
trait Ring: Sync {
    type E: Copy + Send + Sync + PartialEq;
    fn zero(&self) -> Self::E;
    fn one(&self) -> Self::E;
    fn add(&self, a: Self::E, b: Self::E) -> Self::E;
    fn mul(&self, a: Self::E, b: Self::E) -> Self::E;
    fn sub(&self, a: Self::E, b: Self::E) -> Self::E;
    fn inv(&self, a: Self::E) -> Self::E;
    fn int(&self, x: i64) -> Self::E;
    /// weights of (p in S, p not in S)
    fn weights(&self, p: u64) -> (Self::E, Self::E);
    /// a *= (1 - x^d)^s, s = +1 or -1, truncated to the length of a
    fn one_minus(&self, a: &mut [Self::E], d: usize, s: i32);
    /// a *= c(x^p), truncated to the length of a
    fn sparse_mul(&self, a: &mut [Self::E], p: usize, c: &[Self::E]);
    /// the same two steps on a block of rows of length st, the series running down the rows
    fn one_minus_rows(&self, a: &mut [Self::E], st: usize, d: usize, s: i32);
    fn sparse_mul_rows(&self, a: &mut [Self::E], st: usize, p: usize, c: &[Self::E]);
}

/// row i of a block of rows of length st, together with an earlier row src < i
fn rows<E>(a: &mut [E], st: usize, i: usize, src: usize) -> (&mut [E], &[E]) {
    let (lo, hi) = a.split_at_mut(i * st);
    (&mut hi[..st], &lo[src * st..(src + 1) * st])
}

struct Float;

impl Ring for Float {
    type E = f64;
    fn zero(&self) -> f64 {
        0.0
    }
    fn one(&self) -> f64 {
        1.0
    }
    fn add(&self, a: f64, b: f64) -> f64 {
        a + b
    }
    fn mul(&self, a: f64, b: f64) -> f64 {
        a * b
    }
    fn sub(&self, a: f64, b: f64) -> f64 {
        a - b
    }
    fn inv(&self, a: f64) -> f64 {
        1.0 / a
    }
    fn int(&self, x: i64) -> f64 {
        x as f64
    }
    fn weights(&self, p: u64) -> (f64, f64) {
        let q = p as f64 + 1.0;
        (1.0 / q, p as f64 / q)
    }
    fn one_minus(&self, a: &mut [f64], d: usize, s: i32) {
        let n = a.len();
        if d >= n {
            return;
        }
        if s == 1 {
            for j in (d..n).rev() {
                a[j] -= a[j - d];
            }
        } else {
            for j in d..n {
                a[j] += a[j - d];
            }
        }
    }
    fn sparse_mul(&self, a: &mut [f64], p: usize, c: &[f64]) {
        for j in (0..a.len()).rev() {
            let top = (j / p).min(c.len() - 1);
            let mut acc = c[0] * a[j];
            for i in 1..=top {
                // SAFETY: i <= top < c.len() and i p <= j < a.len()
                unsafe {
                    acc += c.get_unchecked(i) * a.get_unchecked(j - i * p);
                }
            }
            a[j] = acc;
        }
    }
    fn one_minus_rows(&self, a: &mut [f64], st: usize, d: usize, s: i32) {
        if st == 1 {
            return self.one_minus(a, d, s);
        }
        let n = a.len() / st;
        if d >= n {
            return;
        }
        if s == 1 {
            for i in (d..n).rev() {
                let (row, src) = rows(a, st, i, i - d);
                row.iter_mut().zip(src).for_each(|(x, y)| *x -= y);
            }
        } else {
            for i in d..n {
                let (row, src) = rows(a, st, i, i - d);
                row.iter_mut().zip(src).for_each(|(x, y)| *x += y);
            }
        }
    }
    fn sparse_mul_rows(&self, a: &mut [f64], st: usize, p: usize, c: &[f64]) {
        if st == 1 {
            return self.sparse_mul(a, p, c);
        }
        let n = a.len() / st;
        for i in (0..n).rev() {
            let top = (i / p).min(c.len() - 1);
            a[i * st..(i + 1) * st].iter_mut().for_each(|x| *x *= c[0]);
            for t in 1..=top {
                let (row, src) = rows(a, st, i, i - t * p);
                row.iter_mut().zip(src).for_each(|(x, y)| *x += c[t] * y);
            }
        }
    }
}

/// integers modulo a prime m below 2^28: 256 products of residues fit in a u64
struct Modp {
    m: u64,
    /// floor((2^64 - 1) / m), for Barrett reduction
    bar: u64,
}

impl Modp {
    fn new(m: u64) -> Modp {
        Modp {
            m,
            bar: u64::MAX / m,
        }
    }
    /// x mod m for any u64 x
    #[inline(always)]
    fn reduce(&self, x: u64) -> u64 {
        let q = ((x as u128 * self.bar as u128) >> 64) as u64;
        let mut r = x - q * self.m;
        while r >= self.m {
            r -= self.m;
        }
        r
    }
}

impl Ring for Modp {
    type E = u64;
    fn zero(&self) -> u64 {
        0
    }
    fn one(&self) -> u64 {
        1
    }
    #[inline(always)]
    fn add(&self, a: u64, b: u64) -> u64 {
        let s = a + b;
        if s >= self.m { s - self.m } else { s }
    }
    #[inline(always)]
    fn sub(&self, a: u64, b: u64) -> u64 {
        if a >= b { a - b } else { a + self.m - b }
    }
    #[inline(always)]
    fn mul(&self, a: u64, b: u64) -> u64 {
        self.reduce(a * b)
    }
    fn inv(&self, a: u64) -> u64 {
        let (mut r, mut b, mut e) = (1, a, self.m - 2);
        while e > 0 {
            if e & 1 == 1 {
                r = self.mul(r, b);
            }
            b = self.mul(b, b);
            e >>= 1;
        }
        r
    }
    fn int(&self, x: i64) -> u64 {
        x.rem_euclid(self.m as i64) as u64
    }
    fn weights(&self, p: u64) -> (u64, u64) {
        (1, p % self.m)
    }
    fn one_minus(&self, a: &mut [u64], d: usize, s: i32) {
        let n = a.len();
        if d >= n {
            return;
        }
        if s == 1 {
            for j in (d..n).rev() {
                a[j] = self.sub(a[j], a[j - d]);
            }
        } else {
            for j in d..n {
                a[j] = self.add(a[j], a[j - d]);
            }
        }
    }
    fn sparse_mul(&self, a: &mut [u64], p: usize, c: &[u64]) {
        assert!(c.len() <= 255);
        for j in (0..a.len()).rev() {
            let top = (j / p).min(c.len() - 1);
            let mut acc = c[0] * a[j];
            for i in 1..=top {
                // SAFETY: i <= top < c.len() and i p <= j < a.len()
                unsafe {
                    acc += c.get_unchecked(i) * a.get_unchecked(j - i * p);
                }
            }
            a[j] = self.reduce(acc);
        }
    }
    fn one_minus_rows(&self, a: &mut [u64], st: usize, d: usize, s: i32) {
        if st == 1 {
            return self.one_minus(a, d, s);
        }
        let n = a.len() / st;
        if d >= n {
            return;
        }
        if s == 1 {
            for i in (d..n).rev() {
                let (row, src) = rows(a, st, i, i - d);
                row.iter_mut()
                    .zip(src)
                    .for_each(|(x, &y)| *x = self.sub(*x, y));
            }
        } else {
            for i in d..n {
                let (row, src) = rows(a, st, i, i - d);
                row.iter_mut()
                    .zip(src)
                    .for_each(|(x, &y)| *x = self.add(*x, y));
            }
        }
    }
    fn sparse_mul_rows(&self, a: &mut [u64], st: usize, p: usize, c: &[u64]) {
        if st == 1 {
            return self.sparse_mul(a, p, c);
        }
        assert!(c.len() <= 255);
        let n = a.len() / st;
        let mut acc = vec![0u64; st];
        for i in (0..n).rev() {
            let top = (i / p).min(c.len() - 1);
            acc.iter_mut()
                .zip(&a[i * st..(i + 1) * st])
                .for_each(|(s, &x)| *s = c[0] * x);
            for t in 1..=top {
                let src = &a[(i - t * p) * st..(i - t * p + 1) * st];
                acc.iter_mut().zip(src).for_each(|(s, &x)| *s += c[t] * x);
            }
            a[i * st..(i + 1) * st]
                .iter_mut()
                .zip(&acc)
                .for_each(|(x, &s)| *x = self.reduce(s));
        }
    }
}

fn primes_upto(n: usize) -> Vec<u64> {
    let mut sieve = vec![true; n + 1];
    let mut out = vec![];
    for i in 2..=n {
        if sieve[i] {
            out.push(i as u64);
            let mut j = i * i;
            while j <= n {
                sieve[j] = false;
                j += i;
            }
        }
    }
    out
}

/// one degree L = k/t of the divisor sum, one orientation sigma
struct Walk<'a, R: Ring> {
    r: &'a R,
    l: usize,
    t: u64,
    sigma: i32,
    /// odd primes below theta, decided one by one
    small: Vec<u64>,
    /// primes from theta on that pair with no other: largest first, averaged in the walk
    single: Vec<u64>,
    /// primes from theta on with p q <= L for some other such q: averaged at the leaves
    paired: Vec<u64>,
}

impl<'a, R: Ring> Walk<'a, R> {
    fn forced(&self, p: u64) -> bool {
        self.t % p == 0
    }

    fn weights(&self, p: u64) -> (R::E, R::E) {
        if self.forced(p) {
            (self.r.one(), self.r.zero())
        } else {
            self.r.weights(p)
        }
    }

    /// F_S(y)^e to degree j, from the terms of S (integers)
    fn f_power(terms: &[(usize, i32)], e: i32, j: usize) -> Vec<i64> {
        let mut h = vec![0i64; j + 1];
        h[0] = 1;
        for &(d, s) in terms {
            if d > j {
                continue;
            }
            if e * s == 1 {
                for i in (d..=j).rev() {
                    h[i] -= h[i - d];
                }
            } else {
                for i in d..=j {
                    h[i] += h[i - d];
                }
            }
        }
        h
    }

    /// the averaged factor of a large prime p: w_out + w_in F_S(y)^(-sigma), y = x^p
    fn factor(&self, p: u64, terms: &[(usize, i32)]) -> Vec<R::E> {
        let h = Self::f_power(terms, -self.sigma, self.l / p as usize);
        let (w_in, w_out) = self.weights(p);
        let mut c: Vec<R::E> = h.iter().map(|&x| self.r.mul(w_in, self.r.int(x))).collect();
        c[0] = self.r.add(c[0], w_out);
        c
    }

    /// multiply in every single large prime that no undecided small prime can meet
    fn take_large(
        &self,
        a: &mut [R::E],
        top: &mut usize,
        next: Option<u64>,
        terms: &[(usize, i32)],
    ) {
        while *top < self.single.len() {
            let p = self.single[*top];
            if matches!(next, Some(q) if p * q <= self.l as u64) {
                break;
            }
            self.r.sparse_mul(a, p as usize, &self.factor(p, terms));
            *top += 1;
        }
    }

    /// adjoin small prime q: every term d gives a term q d of opposite sign
    fn include(&self, a: &mut [R::E], terms: &mut Vec<(usize, i32)>, q: u64) {
        let n = terms.len();
        for i in 0..n {
            let (d, e) = terms[i];
            let qd = d * q as usize;
            if qd > self.l {
                continue;
            }
            terms.push((qd, -e));
            self.r.one_minus(a, qd, -self.sigma * e);
        }
    }

    /// all small primes decided: average the paired primes. With f_r the factor of r
    /// and rho_r = w_in F_S(y)^(-sigma) / f_r, the mean over them is
    ///   prod f_r * (1 + sum over pairs p q of rho_p(x^p) rho_q(x^q) (F_S(x^(p q))^sigma - 1)),
    /// since two pairs together have degree above L.
    fn leaf(&self, mut a: Vec<R::E>, terms: &[(usize, i32)]) -> R::E {
        let r = self.r;
        let l = self.l;
        let mut rho: Vec<Vec<R::E>> = vec![];
        for &p in &self.paired {
            let f = self.factor(p, terms);
            r.sparse_mul(&mut a, p as usize, &f);
            // rho = (f - w_out) / f, a series in y = x^p
            let (_, w_out) = self.weights(p);
            let inv0 = r.inv(f[0]);
            let mut q = vec![r.zero(); f.len()];
            for n in 0..f.len() {
                let mut v = if n == 0 { r.sub(f[0], w_out) } else { f[n] };
                for i in 1..=n {
                    v = r.sub(v, r.mul(f[i], q[n - i]));
                }
                q[n] = r.mul(v, inv0);
            }
            rho.push(q);
        }
        let mut sum = a[l];
        for (i, &p) in self.paired.iter().enumerate() {
            let partners: Vec<(usize, u64)> = self
                .paired
                .iter()
                .enumerate()
                .skip(i + 1)
                .filter(|&(_, &q)| p * q <= l as u64)
                .map(|(j, &q)| (j, q))
                .collect();
            let Some(&(_, qmin)) = partners.first() else {
                continue;
            };
            let mut z = a[..=l - (p * qmin) as usize].to_vec();
            r.sparse_mul(&mut z, p as usize, &rho[i]);
            for (j, q) in partners {
                let (p, q) = (p as usize, q as usize);
                let g = Self::f_power(terms, self.sigma, l / (p * q));
                // R(y) = rho_q(y) (G(y^p) - 1), y = x^q; only degrees from p on are nonzero
                let top = l / q;
                for jj in p..=top {
                    let mut c = r.zero();
                    let mut m = 1;
                    while m * p <= jj {
                        if g[m] != 0 {
                            c = r.add(c, r.mul(r.int(g[m]), rho[j][jj - m * p]));
                        }
                        m += 1;
                    }
                    sum = r.add(sum, r.mul(c, z[l - jj * q]));
                }
            }
        }
        sum
    }

    fn dfs(
        &self,
        mut a: Vec<R::E>,
        k: usize,
        mut top: usize,
        mut terms: Vec<(usize, i32)>,
        weight: R::E,
    ) -> R::E {
        let next = self.small.get(k).copied();
        self.take_large(&mut a, &mut top, next, &terms);
        let q = match next {
            None => return self.r.mul(weight, self.leaf(a, &terms)),
            Some(q) => q,
        };
        let (w_in, w_out) = self.weights(q);
        let mut sum = self.r.zero();
        if !self.forced(q) {
            sum = self.dfs(
                a.clone(),
                k + 1,
                top,
                terms.clone(),
                self.r.mul(weight, w_out),
            );
        }
        self.include(&mut a, &mut terms, q);
        self.r.add(
            sum,
            self.dfs(a, k + 1, top, terms, self.r.mul(weight, w_in)),
        )
    }

    /// follow the first bits of `path` (bit i: small prime i is in S), then walk the rest
    fn run(&self, depth: usize, path: usize) -> R::E {
        let mut a = vec![self.r.zero(); self.l + 1];
        a[0] = self.r.one();
        self.r.one_minus(&mut a, 1, self.sigma);
        let mut terms = vec![(1usize, 1i32)];
        let mut top = 0;
        let mut weight = self.r.one();
        for k in 0..depth {
            let q = self.small[k];
            self.take_large(&mut a, &mut top, Some(q), &terms);
            let (w_in, w_out) = self.weights(q);
            if path >> k & 1 == 1 {
                self.include(&mut a, &mut terms, q);
                weight = self.r.mul(weight, w_in);
            } else {
                if self.forced(q) {
                    return self.r.zero();
                }
                weight = self.r.mul(weight, w_out);
            }
        }
        self.dfs(a, depth, top, terms, weight)
    }
}

/// run f(0..n) on all cores and collect the results in order
fn par_map<T: Send, F: Fn(usize) -> T + Sync>(n: usize, f: F) -> Vec<T> {
    #[cfg(target_arch = "wasm32")]
    {
        (0..n).map(f).collect()
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let threads = std::thread::available_parallelism()
            .map(|x| x.get())
            .unwrap_or(1)
            .min(n.max(1));
        if threads <= 1 {
            return (0..n).map(f).collect();
        }
        let next = AtomicUsize::new(0);
        let out: Mutex<Vec<Option<T>>> = Mutex::new((0..n).map(|_| None).collect());
        std::thread::scope(|s| {
            for _ in 0..threads {
                s.spawn(|| {
                    loop {
                        let i = next.fetch_add(1, Ordering::Relaxed);
                        if i >= n {
                            break;
                        }
                        let v = f(i);
                        out.lock().unwrap()[i] = Some(v);
                    }
                });
            }
        });
        out.into_inner()
            .unwrap()
            .into_iter()
            .map(|x| x.unwrap())
            .collect()
    }
}

/// the j-th moment: the same walk with a tensor of order j (one series per copy of c)
/// in place of the series. Adjoining a small prime multiplies every axis by the same
/// (1 - x^d)^s; a single large prime p, in T with weight w_in, averages to
///   P -> w_out P + w_in g(x_1^p) ... g(x_j^p) P,   g = F_S^(-sigma) to degree L/p,
/// which is not a product over the axes, so it costs a copy. The paired primes are walked
/// at the leaf (2^#paired sets, sharing the singles); there each copy of c meets at most
/// one pair p q of the set, and the pair terms (F_S(x^(p q))^sigma - 1) of all copies are
/// read off together: the result is the tensor contracted with one vector l in every axis,
/// l[a] = [x^(L - a)] (1 + sum over pairs in the set of (F_S(x^(p q))^sigma - 1)).
/// A pair in one copy and another (or the same) pair in a second copy is the cross term
/// that a closed form over pairs alone would miss.
struct MWalk<'a, R: Ring> {
    w: Walk<'a, R>,
    j: usize,
    n: usize,
}

impl<'a, R: Ring> MWalk<'a, R> {
    /// f(block, st) on every block of rows of the given axis
    fn on_axes(&self, a: &mut [R::E], mut f: impl FnMut(&mut [R::E], usize)) {
        for axis in 0..self.j {
            let st = self.n.pow((self.j - 1 - axis) as u32);
            for block in a.chunks_mut(st * self.n) {
                f(block, st);
            }
        }
    }

    fn include(&self, a: &mut [R::E], terms: &mut Vec<(usize, i32)>, q: u64) {
        let n = terms.len();
        for i in 0..n {
            let (d, e) = terms[i];
            let qd = d * q as usize;
            if qd > self.w.l {
                continue;
            }
            terms.push((qd, -e));
            let s = -self.w.sigma * e;
            self.on_axes(a, |b, st| self.w.r.one_minus_rows(b, st, qd, s));
        }
    }

    /// a * g(x_1^p) ... g(x_j^p), g = F_S^(-sigma) to degree L/p
    fn times_g(&self, a: &mut [R::E], p: u64, terms: &[(usize, i32)]) {
        let r = self.w.r;
        let g: Vec<R::E> = Walk::<R>::f_power(terms, -self.w.sigma, self.w.l / p as usize)
            .into_iter()
            .map(|x| r.int(x))
            .collect();
        self.on_axes(a, |b, st| r.sparse_mul_rows(b, st, p as usize, &g));
    }

    fn take_large(
        &self,
        a: &mut [R::E],
        top: &mut usize,
        next: Option<u64>,
        terms: &[(usize, i32)],
    ) {
        let r = self.w.r;
        while *top < self.w.single.len() {
            let p = self.w.single[*top];
            if matches!(next, Some(q) if p * q <= self.w.l as u64) {
                break;
            }
            let (w_in, w_out) = self.w.weights(p);
            let mut b = a.to_vec();
            self.times_g(&mut b, p, terms);
            for (x, y) in a.iter_mut().zip(b) {
                *x = r.add(r.mul(w_out, *x), r.mul(w_in, y));
            }
            *top += 1;
        }
    }

    /// sum of a[i_1, ..., i_j] l[i_1] ... l[i_j] over the nonzero entries of l
    fn contract(&self, a: &[R::E], l: &[(usize, R::E)]) -> R::E {
        let r = self.w.r;
        let mut idx = vec![0usize; self.j];
        let mut sum = r.zero();
        loop {
            let mut flat = 0;
            let mut c = r.one();
            for &i in &idx {
                flat = flat * self.n + l[i].0;
                c = r.mul(c, l[i].1);
            }
            sum = r.add(sum, r.mul(c, a[flat]));
            let mut ax = self.j;
            loop {
                if ax == 0 {
                    return sum;
                }
                ax -= 1;
                idx[ax] += 1;
                if idx[ax] < l.len() {
                    break;
                }
                idx[ax] = 0;
            }
        }
    }

    /// walk the paired primes from i on; `set` holds those already in T
    fn leaf(
        &self,
        a: Vec<R::E>,
        i: usize,
        set: &mut Vec<u64>,
        terms: &[(usize, i32)],
        weight: R::E,
    ) -> R::E {
        let r = self.w.r;
        let l = self.w.l;
        let Some(&p) = self.w.paired.get(i) else {
            let mut ell = vec![r.zero(); l + 1];
            ell[l] = r.one();
            for (u, &p) in set.iter().enumerate() {
                for &q in &set[u + 1..] {
                    let d = (p * q) as usize;
                    if d > l {
                        continue;
                    }
                    let h = Walk::<R>::f_power(terms, self.w.sigma, l / d);
                    for m in 1..h.len() {
                        ell[l - m * d] = r.add(ell[l - m * d], r.int(h[m]));
                    }
                }
            }
            let nz: Vec<(usize, R::E)> = ell
                .into_iter()
                .enumerate()
                .filter(|(_, x)| *x != r.zero())
                .collect();
            return r.mul(weight, self.contract(&a, &nz));
        };
        let (w_in, w_out) = self.w.weights(p);
        let mut b = a.clone();
        self.times_g(&mut b, p, terms);
        set.push(p);
        let mut sum = self.leaf(b, i + 1, set, terms, r.mul(weight, w_in));
        set.pop();
        if !self.w.forced(p) {
            sum = r.add(sum, self.leaf(a, i + 1, set, terms, r.mul(weight, w_out)));
        }
        sum
    }

    fn dfs(
        &self,
        mut a: Vec<R::E>,
        k: usize,
        mut top: usize,
        mut terms: Vec<(usize, i32)>,
        weight: R::E,
    ) -> R::E {
        let r = self.w.r;
        let next = self.w.small.get(k).copied();
        self.take_large(&mut a, &mut top, next, &terms);
        let Some(q) = next else {
            return self.leaf(a, 0, &mut vec![], &terms, weight);
        };
        let (w_in, w_out) = self.w.weights(q);
        let mut sum = r.zero();
        if !self.w.forced(q) {
            sum = self.dfs(a.clone(), k + 1, top, terms.clone(), r.mul(weight, w_out));
        }
        self.include(&mut a, &mut terms, q);
        r.add(sum, self.dfs(a, k + 1, top, terms, r.mul(weight, w_in)))
    }

    fn run(&self, depth: usize, path: usize) -> R::E {
        let r = self.w.r;
        let mut a = vec![r.zero(); self.n.pow(self.j as u32)];
        a[0] = r.one();
        let sigma = self.w.sigma;
        self.on_axes(&mut a, |b, st| r.one_minus_rows(b, st, 1, sigma));
        let mut terms = vec![(1usize, 1i32)];
        let mut top = 0;
        let mut weight = r.one();
        for k in 0..depth {
            let q = self.w.small[k];
            self.take_large(&mut a, &mut top, Some(q), &terms);
            let (w_in, w_out) = self.w.weights(q);
            if path >> k & 1 == 1 {
                self.include(&mut a, &mut terms, q);
                weight = r.mul(weight, w_in);
            } else {
                if self.w.forced(q) {
                    return r.zero();
                }
                weight = r.mul(weight, w_out);
            }
        }
        self.dfs(a, depth, top, terms, weight)
    }
}

/// the pieces of the divisor sum: (t, L) for t | k
fn degrees(k: u64) -> Vec<(u64, usize)> {
    (1..=k)
        .filter(|t| k % t == 0)
        .map(|t| (t, (k / t) as usize))
        .collect()
}

fn walk<R: Ring>(r: &R, t: u64, l: usize, sigma: i32) -> Walk<'_, R> {
    let odd: Vec<u64> = primes_upto(l).into_iter().filter(|&p| p > 2).collect();
    let lu = l as u64;
    // theta: the first odd prime p with p (p' + p'') > L for the next two primes p', p''
    let th = (0..odd.len())
        .find(|&i| match (odd.get(i + 1), odd.get(i + 2)) {
            (Some(&a), Some(&b)) => odd[i] * (a + b) > lu,
            _ => true,
        })
        .unwrap_or(odd.len());
    let small = odd[..th].to_vec();
    let big = &odd[th..];
    // p pairs with some q when p times the least other such prime is at most L
    let least_other = |i: usize| if i == 0 { big.get(1) } else { big.first() };
    let paired: Vec<u64> = (0..big.len())
        .filter(|&i| least_other(i).is_some_and(|&q| big[i] * q <= lu))
        .map(|i| big[i])
        .collect();
    let single = big
        .iter()
        .copied()
        .filter(|p| !paired.contains(p))
        .rev()
        .collect();
    Walk {
        r,
        l,
        t,
        sigma,
        small,
        single,
        paired,
    }
}

/// the factor of the prime 2 for the j-th moment: 2 + (-1)^(L j), or (-1)^(L j) when 2 | t
fn two_factor<R: Ring>(r: &R, t: u64, l: usize, j: usize) -> R::E {
    let sign = r.int(if l * j % 2 == 0 { 1 } else { -1 });
    let (w_in, w_out) = r.weights(2);
    if t % 2 == 0 {
        sign
    } else {
        r.add(w_out, r.mul(w_in, sign))
    }
}

/// sum over S and both orientations of weight * ([x^L] F_S^sigma)^j, for one t
fn degree_sum<R: Ring>(r: &R, t: u64, l: usize, j: usize, depth_for_split: Option<usize>) -> R::E {
    let mut tot = r.zero();
    for sigma in [1, -1] {
        let w = walk(r, t, l, sigma);
        let d = depth_for_split.unwrap_or(0).min(w.small.len());
        let parts = if j == 1 {
            par_map(1 << d, |path| w.run(d, path))
        } else {
            let m = MWalk { w, j, n: l + 1 };
            par_map(1 << d, |path| m.run(d, path))
        };
        tot = parts.into_iter().fold(tot, |a, b| r.add(a, b));
    }
    if l < 2 {
        // the prime 2 is above L and has no effect
        return tot;
    }
    r.mul(two_factor(r, t, l, j), tot)
}

/// zeta(2) times the mean of the j-th power of the k-th cyclotomic coefficient, in floating point
pub fn moment_float(k: u64, j: usize) -> f64 {
    let mut e = 0.0;
    for (t, l) in degrees(k) {
        let v = degree_sum(&Float, t, l, j, Some(8));
        let mut scale = t as f64;
        for p in primes_upto(t as usize) {
            if t % p == 0 {
                scale *= p as f64 + 1.0;
            }
        }
        e += 0.5 * v / scale;
    }
    e
}

/// e_k = zeta(2) * (mean of the k-th cyclotomic coefficient), in floating point
pub fn mean_float(k: u64) -> f64 {
    moment_float(k, 1)
}

/// 2 D_k times the j-th moment, modulo m
fn twice_b_mod(k: u64, j: usize, m: u64) -> u64 {
    let r = Modp::new(m);
    let ps = primes_upto(k as usize);
    let mut tot = r.zero();
    for (t, l) in degrees(k) {
        let mut v = degree_sum(&r, t, l, j, None);
        v = r.mul(v, r.int(l as i64));
        for &p in &ps {
            if p as usize > l && t % p != 0 {
                v = r.mul(v, r.int(p as i64 + 1));
            }
        }
        tot = r.add(tot, v);
    }
    tot
}

/// the integer D_k times zeta(2) times the mean of a_m(k)^j; j = 1 gives b(k) of A086811
pub fn moment_exact(k: u64, j: usize) -> BigInt {
    // |c| <= p(L) < exp(pi sqrt(2L/3)) for c = [x^L] F_S^sigma, so
    // |2 D_k mu_j| <= tau(k) * 2k * p(k)^j * prod (p + 1)
    let ps = primes_upto(k as usize);
    let tau = (1..=k).filter(|t| k % t == 0).count() as f64;
    let bits = (tau * 2.0 * k as f64).log2()
        + j as f64 * std::f64::consts::PI * (2.0 * k as f64 / 3.0).sqrt() / std::f64::consts::LN_2
        + ps.iter().map(|&p| (p as f64 + 1.0).log2()).sum::<f64>()
        + 8.0;
    let mut mods = vec![];
    let mut have = 0.0;
    let mut c = (1u64 << 28) - 1;
    while have < bits {
        if is_prime_u64(c) {
            mods.push(c);
            have += (c as f64).log2();
        }
        c -= 2;
    }
    let res = par_map(mods.len(), |i| twice_b_mod(k, j, mods[i]));
    // Chinese remainder theorem, then the symmetric representative
    let mut x = BigInt::zero();
    let mut big_m = BigInt::one();
    for (&m, &r) in mods.iter().zip(&res) {
        let bm = BigInt::from(m);
        let xm = (&x % &bm).to_u64().unwrap();
        let mm = (&big_m % &bm).to_u64().unwrap();
        let diff = (r + m - xm) % m;
        let inv = BigInt::from(mm)
            .modpow(&BigInt::from(m - 2), &bm)
            .to_u64()
            .unwrap();
        let step = diff * inv % m;
        x += &big_m * step;
        big_m *= m;
    }
    if &x * 2 > big_m {
        x -= &big_m;
    }
    x / 2
}

/// the exact integer b(k) of A086811 (b(1) = 0)
pub fn b_exact(k: u64) -> BigInt {
    moment_exact(k, 1)
}

/// D_k = k * prod (p + 1) over the primes p <= k
pub fn d_of(k: u64) -> BigInt {
    let mut d = BigInt::from(k);
    for p in primes_upto(k as usize) {
        d *= p + 1;
    }
    d
}

/// Miller-Rabin with the first twelve primes as bases, exact below 3.3 * 10^24
fn is_prime_u64(n: u64) -> bool {
    let mulm = |a: u64, b: u64| (a as u128 * b as u128 % n as u128) as u64;
    let powm = |mut b: u64, mut e: u64| {
        let mut r = 1u64;
        while e > 0 {
            if e & 1 == 1 {
                r = mulm(r, b);
            }
            b = mulm(b, b);
            e >>= 1;
        }
        r
    };
    const BASES: [u64; 12] = [2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37];
    if n < 2 {
        return false;
    }
    for p in BASES {
        if n % p == 0 {
            return n == p;
        }
    }
    let (mut d, mut s) = (n - 1, 0);
    while d % 2 == 0 {
        d /= 2;
        s += 1;
    }
    'bases: for a in BASES {
        let mut x = powm(a, d);
        if x == 1 || x == n - 1 {
            continue;
        }
        for _ in 1..s {
            x = mulm(x, x);
            if x == n - 1 {
                continue 'bases;
            }
        }
        return false;
    }
    true
}
