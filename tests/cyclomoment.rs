//! cyclomoment(k, j): the mean of the j-th power of the k-th cyclotomic coefficient,
//! checked against a brute-force walk over every set of primes and against cyclomean.

use galileo_rs::Output;
use galileo_rs::cyclomean::{b_exact, d_of, moment_exact, moment_float};
use galileo_rs::eval::Session;
use galileo_rs::print::show;
use num_bigint::BigInt;
use num_rational::BigRational;
use num_traits::{One, ToPrimitive, Zero};

fn run(code: &str) -> String {
    let mut s = Session::tidy();
    let mut last = String::new();
    for (r, _, _) in s.run_notes(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

fn primes(n: u64) -> Vec<u64> {
    (2..=n).filter(|&p| (2..p).all(|d| p % d != 0)).collect()
}

/// zeta(2) * mean over m of a_m(k)^j, straight from the model: for each t | k and L = k/t,
/// every set T of the primes up to L (those of t always in), p in T with weight 1/(p + 1),
/// c = [x^L] F_T^sigma with F_T = prod over U in T of (1 - x^(d_U))^((-1)^|U|), sigma = +-1.
fn brute(k: u64, j: u32) -> BigRational {
    let mut tot = BigRational::zero();
    for t in (1..=k).filter(|t| k % t == 0) {
        let l = (k / t) as usize;
        let mut scale = BigRational::from_integer(BigInt::from(t));
        for p in primes(t).into_iter().filter(|p| t % p == 0) {
            scale *= BigRational::from_integer(BigInt::from(p + 1));
        }
        let ps = primes(l as u64);
        let mut part = BigRational::zero();
        for mask in 0u32..1 << ps.len() {
            let set: Vec<u64> = (0..ps.len())
                .filter(|&i| mask >> i & 1 == 1)
                .map(|i| ps[i])
                .collect();
            if ps.iter().any(|p| t % p == 0 && !set.contains(p)) {
                continue;
            }
            let mut w = BigRational::one();
            for &p in &ps {
                if t % p != 0 {
                    let num = if set.contains(&p) { 1 } else { p };
                    w *= BigRational::new(BigInt::from(num), BigInt::from(p + 1));
                }
            }
            for sigma in [1i64, -1] {
                let mut a = vec![BigInt::zero(); l + 1];
                a[0] = BigInt::one();
                for u in 0u32..1 << set.len() {
                    let d: u64 = (0..set.len())
                        .filter(|&i| u >> i & 1 == 1)
                        .map(|i| set[i])
                        .product();
                    let d = d as usize;
                    if d > l {
                        continue;
                    }
                    let e = if u.count_ones() % 2 == 0 {
                        sigma
                    } else {
                        -sigma
                    };
                    if e == 1 {
                        for i in (d..=l).rev() {
                            let v = a[i - d].clone();
                            a[i] -= v;
                        }
                    } else {
                        for i in d..=l {
                            let v = a[i - d].clone();
                            a[i] += v;
                        }
                    }
                }
                part += &w * BigRational::from_integer(a[l].pow(j)) / BigInt::from(2);
            }
        }
        tot += part / scale;
    }
    tot
}

fn exact(k: u64, j: usize) -> BigRational {
    BigRational::new(moment_exact(k, j), d_of(k))
}

#[test]
fn second_moment_matches_brute_force_up_to_40() {
    for k in 1..=40 {
        let b = brute(k, 2);
        assert_eq!(exact(k, 2), b, "mu_2({})", k);
        let f = moment_float(k, 2);
        assert!(
            (f - b.to_f64().unwrap()).abs() < 1e-13,
            "float mu_2({}) = {}",
            k,
            f
        );
    }
}

#[test]
fn third_and_fourth_moments_match_brute_force_up_to_23() {
    for j in [3, 4] {
        for k in 1..=23 {
            let b = brute(k, j as u32);
            assert_eq!(exact(k, j), b, "mu_{}({})", j, k);
            let f = moment_float(k, j);
            assert!(
                (f - b.to_f64().unwrap()).abs() < 1e-12 * (1.0 + f.abs()),
                "float mu_{}({}) = {}",
                j,
                k,
                f
            );
        }
    }
}

#[test]
fn higher_moments_match_brute_force() {
    for (k, j) in [(12, 5), (10, 6), (8, 7), (6, 8)] {
        assert_eq!(exact(k, j), brute(k, j as u32), "mu_{}({})", j, k);
    }
}

#[test]
fn first_moment_is_the_mean() {
    for k in [1, 2, 12, 30, 60, 211] {
        assert_eq!(moment_exact(k, 1), b_exact(k), "k = {}", k);
    }
}

#[test]
fn mean_square_table() {
    // zeta(2) * mean square, from an independent prototype (pairs walked, no cross term needed)
    for (k, v) in [
        (17, 0.3340660338209357),
        (30, 0.5230835032701351),
        (60, 0.48775542716588266),
        (100, 0.43618578779512424),
        (150, 0.4300081956240173),
        (200, 0.4053261598156757),
        (240, 0.5125467164521983),
    ] {
        let f = moment_float(k, 2);
        assert!((f - v).abs() < 1e-12, "mu_2({}) = {}, table {}", k, f, v);
    }
}

#[test]
fn the_command() {
    // a_m(1) = -mu(m) for m > 1: the mean square is the density 6/pi^2 of the squarefree m
    assert_eq!(run("cyclomoment(1, 2)"), "6/pi^2");
    assert_eq!(run("cyclomoment(12, 1)"), run("cyclomean(12)"));
    assert_eq!(run("cyclomoment(2, 2)"), "4/pi^2");
    let v: f64 = run("eval(cyclomoment(200, 2))").parse().unwrap();
    assert!((v - 0.2464087576).abs() < 1e-9);
    assert!(run("cyclomoment(0, 2)").starts_with("ERROR"));
    assert!(run("cyclomoment(5, 0)").starts_with("ERROR"));
    assert!(run("cyclomoment(5)").starts_with("ERROR"));
}
