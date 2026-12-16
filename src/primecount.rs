//! Counting primes without listing them, and the n-th prime.
//!
//! `pi(x)` counts the primes up to x with the floor-value sieve (Legendre's
//! idea of removing the multiples of each prime, run on the numbers x/k only):
//! S(v) starts as the count of 2..v and, for each prime p up to sqrt(x),
//! loses the numbers whose least prime factor is p,
//!   S(v) -= S(v/p) - S(p-1)   for every tracked v >= p^2.
//! Only the about 2 sqrt(x) values floor(x/k) are tracked, so the work grows
//! like x^(3/4) and the memory like sqrt(x): pi(10^12) takes about a second.
//!
//! `nth(n)` starts from the inverse of the logarithmic integral, counts the
//! primes up to that point exactly with `pi`, and then sieves the short gap to
//! the n-th prime.

/// largest x that pi accepts (a few seconds of work)
pub const PI_MAX: u64 = 10_000_000_000_000;

/// largest n that nth accepts (its prime is just below PI_MAX)
pub const NTH_MAX: u64 = 300_000_000_000;

fn isqrt(x: u64) -> u64 {
    let mut r = (x as f64).sqrt() as u64;
    while r * r > x {
        r -= 1;
    }
    while (r + 1) * (r + 1) <= x {
        r += 1;
    }
    r
}

/// the number of primes up to x (x at most PI_MAX)
pub fn pi(x: u64) -> u64 {
    assert!(x <= PI_MAX);
    if x < 2 {
        return 0;
    }
    let r = isqrt(x) as usize;
    // small[v] = S(v) for v <= r, large[i] = S(x/i) for i <= r
    let mut small: Vec<u32> = (0..=r as u32).map(|v| v.saturating_sub(1)).collect();
    let mut large: Vec<u64> = (0..=r)
        .map(|i| if i == 0 { 0 } else { x / i as u64 - 1 })
        .collect();
    for p in 2..=r {
        if small[p] == small[p - 1] {
            continue; // p is not prime
        }
        let below = small[p - 1] as u64;
        // u64 throughout: on 32-bit targets (wasm) p * p and i * p overflow usize
        let pu = p as u64;
        let p2 = pu * pu;
        for i in 1..=r.min((x / p2) as usize) {
            let d = i as u64 * pu;
            let s = if d <= r as u64 {
                large[d as usize]
            } else {
                small[(x / d) as usize] as u64
            };
            large[i] -= s - below;
        }
        if p2 <= r as u64 {
            let below = below as u32;
            for v in (p * p..=r).rev() {
                small[v] -= small[v / p] - below;
            }
        }
    }
    large[1]
}

/// the primes in [lo, hi), by a sieve of that window only
fn primes_between(lo: u64, hi: u64) -> Vec<u64> {
    if hi <= lo {
        return vec![];
    }
    let mut mark = vec![true; (hi - lo) as usize];
    for p in crate::numtheory::primes_upto(isqrt(hi) as usize) {
        let p = p as u64;
        let mut m = (lo.div_ceil(p) * p).max(p * p);
        while m < hi {
            mark[(m - lo) as usize] = false;
            m += p;
        }
    }
    (lo.max(2)..hi)
        .filter(|&k| mark[(k - lo) as usize])
        .collect()
}

/// li(x) = integral from 0 to x of dt/ln t, by Ramanujan's series (f64)
fn li(x: f64) -> f64 {
    let l = x.ln();
    let mut sum = 0.0;
    let mut term = -1.0; // (-1)^(k-1) (ln x)^k / (k! 2^(k-1))
    let mut inner = 0.0; // sum over j <= (k-1)/2 of 1/(2j+1)
    for k in 1..200 {
        term *= -l / (k as f64) / if k > 1 { 2.0 } else { 1.0 };
        if (k - 1) % 2 == 0 {
            inner += 1.0 / (k as f64);
        }
        sum += term * inner;
        if term.abs() * inner < 1e-17 * sum.abs() {
            break;
        }
    }
    crate::expr::EULER_GAMMA + l.ln() + x.sqrt() * sum
}

/// the n-th prime, 2 being the first (n from 1 to NTH_MAX)
pub fn nth(n: u64) -> u64 {
    assert!((1..=NTH_MAX).contains(&n));
    if n < 10_000 {
        return crate::numtheory::primes_upto(110_000)[n as usize - 1] as u64;
    }
    // x with li(x) = n, by Newton's method (li'(x) = 1/ln x)
    let nf = n as f64;
    let mut x = nf * nf.ln();
    for _ in 0..50 {
        let step = (li(x) - nf) * x.ln();
        x -= step;
        if step.abs() < 1.0 {
            break;
        }
    }
    let mut x = (x as u64).min(PI_MAX);
    let mut count = pi(x);
    // walk to the n-th prime a window at a time; the gap is about
    // |pi(x) - li(x)| ln x, a tiny fraction of x
    let window = 1u64 << 18;
    if count >= n {
        loop {
            let lo = x.saturating_sub(window);
            let ps = primes_between(lo + 1, x + 1);
            if count - (ps.len() as u64) < n {
                return ps[(n - (count - ps.len() as u64) - 1) as usize];
            }
            count -= ps.len() as u64;
            x = lo;
        }
    }
    loop {
        let ps = primes_between(x + 1, x + 1 + window);
        if count + ps.len() as u64 >= n {
            return ps[(n - count - 1) as usize];
        }
        count += ps.len() as u64;
        x += window;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_match_the_sieve() {
        let ps = crate::numtheory::primes_upto(200_000);
        for x in (0..200_000u64).step_by(997).chain([0, 1, 2, 3, 4, 199_999]) {
            let want = ps.partition_point(|&p| p as u64 <= x) as u64;
            assert_eq!(pi(x), want, "pi({x})");
        }
    }

    #[test]
    fn nth_matches_the_sieve() {
        let ps = crate::numtheory::primes_upto(2_000_000);
        for n in (1..ps.len())
            .step_by(4_093)
            .chain([1, 2, 9_999, 10_000, 10_001])
        {
            assert_eq!(nth(n as u64), ps[n - 1] as u64, "nth({n})");
        }
    }

    #[test]
    fn known_values() {
        assert_eq!(pi(10_000_000_000), 455_052_511);
        assert_eq!(nth(1_000_000_000), 22_801_763_489);
        assert_eq!(pi(22_801_763_489), 1_000_000_000);
        assert_eq!(pi(22_801_763_488), 999_999_999);
    }
}
