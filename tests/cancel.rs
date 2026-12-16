//! simplify cancels the gcd of a numerator and denominator in one variable, also
//! factors that appear nowhere in the input, and keeps large powers of a
//! variable as plain monomials (Café Galois found the cyclotomic quotient for
//! n = 105 taking a minute and coming back uncancelled).

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;
use std::time::Instant;

fn run(code: &str) -> String {
    let mut s = Session::tidy();
    let mut last = String::new();
    for (r, _, _) in s.run_notes(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

#[test]
fn a_common_factor_the_input_never_shows_cancels() {
    // (x^3 - 1)(x^5 - 1) and (x^15 - 1)(x - 1) share (x - 1)^2 (x^2 + x + 1)(x^4 + ... + 1)
    assert_eq!(
        run("simplify((x^3-1)*(x^5-1)/((x^15-1)*(x-1)))"),
        "1/(x^8-x^7+x^5-x^4+x^3-x+1)"
    );
    assert_eq!(run("simplify((x^4-1)/(x^6-1))"), "(x^2+1)/(x^4+x^2+1)");
    assert_eq!(run("simplify((2*x^2-2)/(4*x-4))"), "x/2+1/2");
}

#[test]
fn the_cyclotomic_quotient_for_105_cancels_fast() {
    let start = Instant::now();
    let code = "N = (x^105-1)*(x^3-1)*(x^5-1)*(x^7-1);\n\
                D = (x^35-1)*(x^21-1)*(x^15-1)*(x-1);\n\
                simplify(N/D - cyclotomic(105, x))";
    assert_eq!(run(code), "0");
    let code = "simplify((x^105-1)*(x^3-1)*(x^5-1)*(x^7-1)/((x^35-1)*(x^21-1)*(x^15-1)*(x-1)))";
    let r = run(code);
    assert!(r.starts_with("x^48+x^47+x^46-x^43"), "{r}");
    assert!(!r.contains('/'), "{r}");
    assert!(start.elapsed().as_secs() < 10);
}

#[test]
fn large_powers_of_one_variable_stay_monomials() {
    assert_eq!(run("simplify((x^200 - 1)/(x^100 - 1))"), "x^100+1");
    assert_eq!(run("simplify(x^300*x^-299)"), "x");
}
