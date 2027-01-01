//! Coefficients of cyclotomic polynomials as plain integer series, without building
//! Phi_n as an expression: one coefficient, the first one outside {-1, 0, 1}, the height,
//! the value counts, the inverse cyclotomic polynomial, and the height of Phi_{Mt} for
//! every large prime t in one residue class mod M.
//!
//! Phi_n(x) = Phi_m(x^e) with m the product of the primes of n and e = n/m, and for a
//! squarefree m > 1, Phi_m(x) = prod over d | m of (1 - x^d)^mu(m/d). A truncated series
//! of length L costs about L times the number of divisors of m.

use crate::numtheory as nt;

/// The longest integer series these commands build (entries of 8 bytes)
pub const MAX_LEN: u64 = 50_000_000;

/// Most multiply-adds cycloclass may spend
pub const MAX_CLASS_WORK: u128 = 150_000_000_000;

/// n split as Phi_n(x) = Phi_m(x^e)
#[derive(Clone, Debug)]
pub struct Cyc {
    pub n: u64,
    /// product of the primes of n
    pub m: u64,
    /// n / m
    pub e: u64,
    /// phi(m), the degree of Phi_m
    pub phi_m: u64,
    /// the divisors d of m with mu(m/d), largest first
    divs: Vec<(u64, i32)>,
}

impl Cyc {
    pub fn new(n: u64) -> Cyc {
        assert!(n >= 1);
        let f: Vec<u64> = nt::small::factorize(n as u128)
            .unwrap_or_default()
            .into_iter()
            .map(|(p, _)| p as u64)
            .collect();
        let m: u64 = f.iter().product();
        let phi_m: u64 = f.iter().map(|p| p - 1).product();
        let mut divs = vec![(1u64, if f.len() % 2 == 0 { 1 } else { -1 })];
        for &p in &f {
            let k = divs.len();
            for i in 0..k {
                let (d, mu) = divs[i];
                divs.push((d * p, -mu));
            }
        }
        divs.sort_by(|a, b| b.0.cmp(&a.0));
        Cyc {
            n,
            m,
            e: n / m,
            phi_m,
            divs,
        }
    }

    /// phi(n), the degree of Phi_n
    pub fn degree(&self) -> u128 {
        self.phi_m as u128 * self.e as u128
    }

    /// The first `len` coefficients of Phi_m (not Phi_n), lowest power first;
    /// None if a value leaves 64 bits
    pub fn series(&self, len: usize) -> Option<Vec<i64>> {
        if self.m == 1 {
            // Phi_1 = x - 1
            let mut a = vec![0i64; len];
            if len > 0 {
                a[0] = -1;
            }
            if len > 1 {
                a[1] = 1;
            }
            return Some(a);
        }
        product_series(&self.divs, len, false)
    }

    /// The inverse cyclotomic polynomial psi_m = (x^m - 1)/Phi_m, all m - phi(m) + 1
    /// coefficients, lowest power first
    pub fn inverse(&self) -> Option<Vec<i64>> {
        if self.m == 1 {
            return Some(vec![1]);
        }
        let len = (self.m - self.phi_m + 1) as usize;
        let divs: Vec<(u64, i32)> = self
            .divs
            .iter()
            .filter(|(d, _)| *d < self.m)
            .copied()
            .collect();
        // psi_m = -prod_{d < m} (1 - x^d)^(-mu(m/d))
        let mut a = product_series(&divs, len, true)?;
        for v in a.iter_mut() {
            *v = -*v;
        }
        Some(a)
    }

    /// The coefficient of x^k in Phi_n
    pub fn coeff(&self, k: u128) -> Result<i64, String> {
        let deg = self.degree();
        if k > deg {
            return Ok(0);
        }
        if k % self.e as u128 != 0 {
            return Ok(0);
        }
        let j = (k / self.e as u128) as u64;
        let j = self.mirror(j);
        if j >= MAX_LEN {
            return Err(format!(
                "the position is {} from the nearer end of Phi_m (m = {}), and the limit is {}",
                j, self.m, MAX_LEN
            ));
        }
        let a = self.series(j as usize + 1).ok_or_else(overflow)?;
        Ok(a[j as usize])
    }

    /// The position nearer the low end with the same coefficient in Phi_m (Phi_m is
    /// palindromic for m > 1)
    fn mirror(&self, j: u64) -> u64 {
        if self.m == 1 {
            j
        } else {
            j.min(self.phi_m - j)
        }
    }

    /// The low half of Phi_m (positions 0 ..= phi(m)/2), which fixes all of it
    pub fn half(&self) -> Result<Vec<i64>, String> {
        let len = if self.m == 1 { 2 } else { self.phi_m / 2 + 1 };
        if len > MAX_LEN {
            return Err(format!(
                "Phi_{} has degree {}, and these commands go up to degree {}",
                self.m,
                self.phi_m,
                2 * MAX_LEN
            ));
        }
        self.series(len as usize).ok_or_else(overflow)
    }

    /// The first coefficient of Phi_n outside {-1, 0, 1} as (position, value), None if
    /// Phi_n is flat. Builds longer and longer prefixes, so a coefficient near the start
    /// is found at once.
    pub fn witness(&self) -> Result<Option<(u128, i64)>, String> {
        if self.m == 1 {
            return Ok(None);
        }
        let half = self.phi_m / 2 + 1;
        if half > MAX_LEN {
            return Err(format!(
                "Phi_{} has degree {}, and cyclowitness goes up to degree {}",
                self.m,
                self.phi_m,
                2 * MAX_LEN
            ));
        }
        let mut len = 4096.min(half);
        let mut from = 0usize;
        loop {
            let a = self.series(len as usize).ok_or_else(overflow)?;
            if let Some(j) = (from..a.len()).find(|&j| a[j].abs() >= 2) {
                return Ok(Some((j as u128 * self.e as u128, a[j])));
            }
            if len == half {
                return Ok(None);
            }
            from = len as usize;
            len = (len * 8).min(half);
        }
    }

    /// The largest |coefficient| of Phi_n
    pub fn height(&self) -> Result<i64, String> {
        Ok(self.half()?.iter().map(|v| v.abs()).max().unwrap_or(0))
    }

    /// How often each value occurs among the phi(n) + 1 coefficients of Phi_n, by value
    pub fn values(&self) -> Result<Vec<(i64, u128)>, String> {
        let h = self.half()?;
        let mut counts: std::collections::BTreeMap<i64, u128> = Default::default();
        if self.m == 1 {
            // Phi_1 = x - 1
            counts.insert(-1, 1);
            counts.insert(1, 1);
        } else {
            let mid = self.phi_m / 2;
            for (j, &v) in h.iter().enumerate() {
                // positions j and phi(m) - j, once when they meet
                let c = if j as u64 == mid && self.phi_m % 2 == 0 {
                    1
                } else {
                    2
                };
                *counts.entry(v).or_insert(0) += c;
            }
        }
        // Phi_n(x) = Phi_m(x^e) puts e - 1 zeros between the coefficients of Phi_m
        let zeros = self.degree() - self.phi_m as u128;
        if zeros > 0 {
            *counts.entry(0).or_insert(0) += zeros;
        }
        Ok(counts.into_iter().collect())
    }
}

fn overflow() -> String {
    "a coefficient does not fit in 64 bits".into()
}

/// prod over (d, mu) of (1 - x^d)^mu (or ^(-mu) when `invert`), as a series of length
/// len. The arithmetic wraps modulo 2^64, which is exact for the result whenever no
/// step overflowed; when one did (partial products can be far larger than the result),
/// the series is computed again modulo the prime 2^61 - 1 and every entry must agree,
/// so a wrong entry would have to differ from the true value by a multiple of
/// 2^64 (2^61 - 1), more than 2^124.
fn product_series(divs: &[(u64, i32)], len: usize, invert: bool) -> Option<Vec<i64>> {
    let mut a = vec![0i64; len];
    if len == 0 {
        return Some(a);
    }
    a[0] = 1;
    let sign = |mu: i32| if invert { -mu } else { mu };
    let ups: Vec<usize> = divs
        .iter()
        .filter(|(d, mu)| sign(*mu) == 1 && (*d as usize) < len)
        .map(|(d, _)| *d as usize)
        .collect();
    let downs: Vec<usize> = divs
        .iter()
        .filter(|(d, mu)| sign(*mu) == -1 && (*d as usize) < len)
        .map(|(d, _)| *d as usize)
        .collect();
    let mut bad = false;
    let mut top = 0usize; // highest nonzero position while a is a polynomial
    for &d in &ups {
        // multiply by 1 - x^d
        let hi = (top + d).min(len - 1);
        for i in (d..=hi).rev() {
            let (v, o) = a[i].overflowing_sub(a[i - d]);
            a[i] = v;
            bad |= o;
        }
        top = hi;
    }
    for &d in &downs {
        // divide by 1 - x^d
        for i in d..len {
            let (v, o) = a[i].overflowing_add(a[i - d]);
            a[i] = v;
            bad |= o;
        }
    }
    if !bad {
        return Some(a);
    }
    // the same modulo P = 2^61 - 1
    const P: u64 = (1 << 61) - 1;
    let mut b = vec![0u64; len];
    b[0] = 1;
    let mut top = 0usize;
    for &d in &ups {
        let hi = (top + d).min(len - 1);
        for i in (d..=hi).rev() {
            let (x, y) = (b[i], b[i - d]);
            b[i] = if x >= y { x - y } else { x + P - y };
        }
        top = hi;
    }
    for &d in &downs {
        for i in d..len {
            let v = b[i] + b[i - d];
            b[i] = if v >= P { v - P } else { v };
        }
    }
    let ok = a
        .iter()
        .zip(&b)
        .all(|(&x, &y)| (x as i128).rem_euclid(P as i128) as u64 == y);
    if ok { Some(a) } else { None }
}

/// The height of Phi_{Mt} for every prime t > M with t = u mod M (gcd(u, M) = 1), from
/// the class formula a_{Mt}(t k + c) = sum_{j <= k} a_M(k - j) psi~((u j + c) mod M),
/// psi~ = (1 - x^M)/Phi_M. It is the largest entry of the running sums T_k(w) = sum_{j <= k} a_M(j) psi~((w - u j) mod M), whose values for k < phi(M)
/// and all w are the coefficients of Phi_{Mt}.
pub fn class_height(m: u64, u: u64) -> Result<i64, String> {
    let (a, p) = class_parts(m)?;
    Ok(class_scan(&a, &p, m, u % m))
}

/// a_M and psi~_M as full arrays (psi~ has period M after padding)
pub fn class_parts(m: u64) -> Result<(Vec<i64>, Vec<i64>), String> {
    let c = Cyc::new(m);
    let deg = c.degree();
    if deg + 1 > 2 * MAX_LEN as u128 || m > 2 * MAX_LEN {
        return Err(format!(
            "M = {} is too large (phi(M) and M go up to {})",
            m,
            2 * MAX_LEN
        ));
    }
    let base = c.series(c.phi_m as usize + 1).ok_or_else(overflow)?;
    let mut a = vec![0i64; deg as usize + 1];
    for (j, v) in base.iter().enumerate() {
        a[j * c.e as usize] = *v;
    }
    // psi~_M(x) = -psi_M(x) = -psi_m(x^e), degree M - phi(M) < M
    let inv = c.inverse().ok_or_else(overflow)?;
    let mut p = vec![0i64; m as usize];
    for (j, v) in inv.iter().enumerate() {
        p[j * c.e as usize] = -*v;
    }
    Ok((a, p))
}

/// max over k < phi(M) and w of |T_k(w)|; by the symmetry of Phi_{Mt} half of the k
/// are enough
pub fn class_scan(a: &[i64], p: &[i64], m: u64, u: u64) -> i64 {
    let m = m as usize;
    let phi = a.len() - 1;
    let kmax = phi / 2 + 1;
    let mut t = vec![0i64; m];
    let mut best = 0i64;
    let u = u as usize;
    for k in 0..kmax.min(phi.max(1)) {
        let c = a[k];
        if c != 0 {
            // T(w) += c * p((w - u k) mod M)
            let s = (u as u128 * k as u128 % m as u128) as usize;
            // w - s for w = s .. m - 1, then w = 0 .. s - 1
            let (lo, hi) = t.split_at_mut(s);
            for (x, y) in hi.iter_mut().zip(p.iter()) {
                *x += c * y;
                best = best.max(x.abs());
            }
            for (x, y) in lo.iter_mut().zip(p[m - s..].iter()) {
                *x += c * y;
                best = best.max(x.abs());
            }
        }
    }
    best
}

/// The units u mod M (1 <= u < M, gcd(u, M) = 1)
pub fn units(m: u64) -> Vec<u64> {
    (1..m.max(2)).filter(|&u| gcd(u, m) == 1).collect()
}

fn gcd(mut a: u64, mut b: u64) -> u64 {
    while b != 0 {
        (a, b) = (b, a % b);
    }
    a
}

/// class_height for every unit u, in parallel where there are threads
pub fn all_classes(m: u64) -> Result<Vec<(u64, i64)>, String> {
    let (a, p) = class_parts(m)?;
    let us = units(m);
    #[cfg(target_arch = "wasm32")]
    {
        return Ok(us.iter().map(|&u| (u, class_scan(&a, &p, m, u))).collect());
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let threads = std::thread::available_parallelism()
            .map(|n| n.get())
            .unwrap_or(1)
            .min(us.len().max(1));
        let next = std::sync::atomic::AtomicUsize::new(0);
        let mut out = vec![0i64; us.len()];
        let slots: Vec<std::sync::Mutex<Option<i64>>> =
            us.iter().map(|_| std::sync::Mutex::new(None)).collect();
        std::thread::scope(|s| {
            for _ in 0..threads {
                s.spawn(|| {
                    loop {
                        let i = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                        if i >= us.len() {
                            break;
                        }
                        let h = class_scan(&a, &p, m, us[i]);
                        *slots[i].lock().unwrap() = Some(h);
                    }
                });
            }
        });
        for (i, s) in slots.into_iter().enumerate() {
            out[i] = s.into_inner().unwrap().unwrap_or(0);
        }
        Ok(us.into_iter().zip(out).collect())
    }
}

/// Multiply-adds a scan of one class costs: M for every nonzero coefficient in the low
/// half of Phi_M
pub fn class_work(m: u64) -> Result<u128, String> {
    let c = Cyc::new(m);
    let nonzero = c.half()?.iter().filter(|v| **v != 0).count() as u128;
    Ok(nonzero.max(1) * m as u128)
}
