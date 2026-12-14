//! primepi(n) and prime(k) far past what a sieve reaches.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn one(code: &str) -> String {
    let mut s = Session::new();
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

#[test]
fn the_billionth_prime() {
    assert_eq!(one("prime(10^9)"), "22801763489");
    assert_eq!(
        one("p = prime(10^9); primepi(p) == 10^9 && primepi(p - 1) == 10^9 - 1"),
        "true"
    );
}

#[test]
fn known_counts() {
    assert_eq!(one("primepi(10^11)"), "4118054813");
    assert_eq!(one("primepi([0 1 2 10 100 1000])"), "[0, 0, 1, 4, 25, 168]");
    assert_eq!(one("prime(1:10)"), "[2, 3, 5, 7, 11, 13, 17, 19, 23, 29]");
    assert_eq!(one("prime(10^6)"), "15485863");
}

#[test]
fn limits_are_errors() {
    assert_eq!(one("primepi(10^13 + 1)"), "ERROR primepi: n at most 10^13");
    assert_eq!(one("prime(0)"), "ERROR prime(k): k from 1 to 3*10^11");
}
