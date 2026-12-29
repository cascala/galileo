//! cyclomean(k): the mean k-th coefficient of the cyclotomic polynomials, checked against
//! the integers b(k) of OEIS A086811 (mean = b(k)/D_k / zeta(2), D_k = k prod (p + 1)).

use galileo_rs::Output;
use galileo_rs::cyclomean::{b_exact, d_of, mean_float};
use galileo_rs::eval::Session;
use galileo_rs::print::show;
use num_bigint::BigInt;
use num_traits::ToPrimitive;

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

/// b(1..40), from an exact scan with big integers
const B40: [i128; 40] = [
    0,
    3,
    6,
    16,
    45,
    126,
    224,
    1344,
    684,
    1116,
    4752,
    23760,
    56784,
    286944,
    164664,
    281472,
    2449224,
    7371648,
    27086400,
    160392960,
    49635936,
    68277888,
    1049956992,
    6077306880,
    1252224000,
    3240801792,
    2083408128,
    4066530048,
    35225729280,
    142745587200,
    717382656000,
    6279166033920,
    2442775449600,
    2080906813440,
    2251759104000,
    5759584911360,
    39542741729280,
    196855040655360,
    89355942789120,
    223014717849600,
];

#[test]
fn b_matches_a086811_up_to_40() {
    for (i, &b) in B40.iter().enumerate() {
        let k = i as u64 + 1;
        assert_eq!(b_exact(k), BigInt::from(b), "b({})", k);
        let e = b as f64 / d_of(k).to_f64().unwrap();
        assert!((mean_float(k) - e).abs() < 1e-13, "float e_{}", k);
    }
}

#[test]
fn b_500_all_digits() {
    // here the pairs of mid-size primes (p q <= 500) are averaged in closed form
    let b: BigInt = "53141327816678385307131495995292926082509294814696366725282263387335810401820140538820848781902878741386756834155566196261922190628985984926403546750296562204940864692051302987564318720000000000000000000000000".parse().unwrap();
    assert_eq!(b_exact(500), b);
}

#[test]
fn first_negative_mean_at_3076() {
    // b(3076)/D_3076 = -0.003137760488857705 (exact, 1307 digits)
    let e = mean_float(3076);
    assert!((e + 0.003137760488857705).abs() < 1e-14, "{}", e);
}

#[test]
fn the_command() {
    assert_eq!(run("cyclomean(12)"), "55/(32*pi^2)");
    assert_eq!(run("cyclomean(1)"), "0");
    assert_eq!(run("zeta(2)*cyclomean(12)"), "55/192");
    let v: f64 = run("eval(cyclomean(40))").parse().unwrap();
    assert!((v - 0.11112830790868995).abs() < 1e-14);
    assert!(run("cyclomean(0)").starts_with("ERROR"));
}
