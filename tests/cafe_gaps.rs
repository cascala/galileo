//! Gaps found at Café Galois (2026-12-21): inverse cyclotomic polynomials built
//! as a product of cyclotomic factors, a piecewise function, and arithmetic on
//! the results of comparisons.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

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

/// psi_n = (x^n - 1)/Phi_n as the product of Phi_d over the divisors d < n
fn psi_height(n: u32) -> String {
    run(&format!(
        "n = {n}; psi = 1; for d = divisors(n), if d < n, psi = psi*cyclotomic(d); end, end\n\
         max(abs(polycoeffs(expand(psi), x)))"
    ))
}

#[test]
fn inverse_cyclotomic_3_5_29_is_flat() {
    // degree 211; expand of the 7 factors used to run out of memory
    assert_eq!(psi_height(3 * 5 * 29), "1");
}

#[test]
fn inverse_cyclotomic_3_5_7_11_has_height_3() {
    // degree 675, 15 factors
    assert_eq!(psi_height(3 * 5 * 7 * 11), "3");
}

#[test]
fn polycoeffs_divides_an_exact_quotient() {
    assert_eq!(
        run("psi = expand((x^435 - 1)/cyclotomic(435)); size(polycoeffs(psi, x))"),
        "[1, 212]"
    );
}

#[test]
fn piecewise_picks_the_first_branch_that_holds() {
    let g = "g(x) := piecewise(x < 0, -x, x < 1, x^2, 1);";
    assert_eq!(run(&format!("{g} [g(-2), g(1/2), g(3)]")), "[2, 1/4, 1]");
    assert_eq!(
        run(&format!("{g} g(t)")),
        "if(t < 0, -t, if(t < 1, t^2, 1))"
    );
    assert_eq!(
        run(&format!("{g} deriv(g(x), x)")),
        "if(x < 0, -1, if(x < 1, 2*x, 0))"
    );
}

#[test]
fn piecewise_needs_a_last_value() {
    assert!(run("piecewise(x < 1, 2)").starts_with("ERROR usage: piecewise"));
}

#[test]
fn comparisons_count_as_one_and_zero() {
    assert_eq!(run("(3 < 4)*(2 < 5)"), "1");
    assert_eq!(run("true + true"), "2");
    assert_eq!(
        run("s = 0; for k = 1:5, s = s + (mod(k, 2) == 1); end; s"),
        "3"
    );
    assert_eq!(run("sum(mod(k, 3) == 0, k, 1, 30)"), "10");
    assert_eq!(run("sum([true false true])"), "2");
    assert_eq!(run("[1 2 3] .* [true false true]"), "[1, 0, 3]");
    assert_eq!(
        run("p = 17; t = 21; (t <= p)*min(t, p - t) + (t > p)*min(t - p, 2*p - t)"),
        "4"
    );
}

#[test]
fn text_still_refuses_arithmetic() {
    assert!(run("\"a\" * 2").starts_with("ERROR"));
}
