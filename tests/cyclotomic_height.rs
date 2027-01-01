//! Heights of ternary cyclotomic polynomials: the largest coefficient of
//! Phi_{pqr} in absolute value, read from polycoeffs. These polynomials have
//! degrees in the thousands, past the old limits of cyclotomic (n <= 20000)
//! and polycoeffs (degree <= 200).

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

#[test]
fn phi_105_has_height_2() {
    assert_eq!(run("max(abs(polycoeffs(cyclotomic(105), x)))"), "2");
}

#[test]
fn phi_1309_has_height_3() {
    // 7*11*17, degree 960
    assert_eq!(run("max(abs(polycoeffs(cyclotomic(7*11*17), x)))"), "3");
}

#[test]
fn phi_17_29_41_breaks_the_beiter_bound() {
    // n = 20213, degree 17920: height 10 > (17+1)/2
    assert_eq!(run("min(polycoeffs(cyclotomic(17*29*41), x))"), "-10");
}

#[test]
fn polycoeffs_still_rejects_a_huge_degree() {
    assert!(run("polycoeffs(x^2000000 + 1, x)").starts_with("ERROR"));
}

#[test]
fn phi_17_23_449_expands_fast() {
    // n = 175559, degree 157696: collecting 158k terms must stay near linear
    let t = std::time::Instant::now();
    assert_eq!(
        run("v = polycoeffs(cyclotomic(17*23*449), x); [max(v), min(v)]"),
        "[2, -3]"
    );
    assert!(t.elapsed().as_secs() < 30, "took {:?}", t.elapsed());
}
