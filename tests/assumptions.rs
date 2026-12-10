//! Branch-sensitive simplification is sound: a symbol is complex until assumed
//! otherwise, and rules such as sqrt(x^2) = x or log(e^x) = x apply only when
//! the assumptions make them true.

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
fn square_root_of_a_square() {
    // sqrt(x^2) is x for x = 3 but -x for x = -3 (and for x = -i), so with no
    // assumption it stays as typed
    assert_eq!(one("simplify(sqrt(x^2))"), "sqrt(x^2)");
    assert_eq!(one("assume(x, real); simplify(sqrt(x^2))"), "abs(x)");
    assert_eq!(one("assume(x > 0); simplify(sqrt(x^2))"), "x");
    assert_eq!(one("assume(x < 0); simplify(sqrt(x^2))"), "-x");
    assert_eq!(one("assume(x, negative); sqrt(x^2)"), "-x");
    assert_eq!(one("assume(n, integer); sqrt(n^2)"), "abs(n)");
}

#[test]
fn roots_of_products_and_powers_with_real_symbols() {
    assert_eq!(one("assume(x, real); sqrt(4*x^2)"), "2*abs(x)");
    assert_eq!(one("assume(x, real); sqrt(x^4)"), "x^2");
    assert_eq!(one("assume(x, real); sqrt(x^6)"), "abs(x)^3");
    assert_eq!(one("assume(x, real); sqrt(x^2*y)"), "sqrt(y)*abs(x)");
    assert_eq!(
        one("assume(x, real); assume(y, real); sqrt(x^2*y^2)"),
        "abs(x)*abs(y)"
    );
    assert_eq!(one("assume(x, real); simplify(sqrt((x+1)^2))"), "abs(x+1)");
    assert_eq!(
        one("assume(x, real); simplify(sqrt(1 - cos(x)^2))"),
        "abs(sin(x))"
    );
    // without an assumption nothing is pulled out
    assert_eq!(one("sqrt(4*x^2)"), "sqrt(4*x^2)");
    assert_eq!(one("sqrt(x^2*y^2)"), "sqrt(x^2*y^2)");
}

#[test]
fn log_of_an_exponential() {
    // log(e^(2*pi*i)) = 0, so log(e^x) = x needs a real x
    assert_eq!(one("simplify(log(exp(x)))"), "log(exp(x))");
    assert_eq!(one("assume(x, real); simplify(log(exp(x)))"), "x");
    assert_eq!(one("assume(x > 0); simplify(log(exp(x)))"), "x");
    // numbers: inverted only when the imaginary part lies strictly between -pi and pi
    assert_eq!(one("log(exp(2+3*i))"), "2+3*i");
    assert_eq!(one("log(exp(2+4*i))"), "log(exp(2+4*i))");
    assert_eq!(one("log(exp(1/2))"), "1/2");
    // e^log(x) = x holds for every x
    assert_eq!(one("simplify(exp(log(x)))"), "x");
}

#[test]
fn powers_of_exponentials() {
    // x = i*pi: sqrt(e^(2*i*pi)) = sqrt(1) = 1, but e^(i*pi) = -1
    assert_eq!(one("simplify(sqrt(exp(2*x)))"), "sqrt(exp(2*x))");
    assert_eq!(one("assume(x, real); simplify(sqrt(exp(2*x)))"), "exp(x)");
    assert_eq!(one("assume(x > 0); (x^a)^(1/2)"), "sqrt(x^a)");
    assert_eq!(
        one("assume(x > 0); assume(a, real); (x^a)^(1/2)"),
        "x^(a/2)"
    );
}

#[test]
fn log_of_even_powers() {
    assert_eq!(one("log(x^2)"), "log(x^2)");
    assert_eq!(one("assume(x, real); log(x^2)"), "2*log(abs(x))");
    assert_eq!(one("assume(x < 0); log(x^2)"), "2*log(-x)");
    assert_eq!(one("assume(x > 0); log(x^3)"), "3*log(x)");
}

#[test]
fn rules_that_hold_for_every_complex_value_still_apply() {
    assert_eq!(one("simplify(sqrt(x)^2)"), "x");
    assert_eq!(one("simplify(x^(1/3)*x^(2/3))"), "x");
    assert_eq!(one("simplify(sin(asin(x)))"), "x");
    // and the inverse the other way round needs a range, so it stays
    assert_eq!(one("simplify(asin(sin(x)))"), "asin(sin(x))");
    assert_eq!(
        one("assume(x, real); simplify(asin(sin(x)))"),
        "asin(sin(x))"
    );
    assert_eq!(one("simplify(atan(tan(x)))"), "atan(tan(x))");
}

#[test]
fn antiderivatives_may_drop_the_branch_constant() {
    // log(e^x) and x differ by a constant 2*pi*i*k, which an antiderivative may absorb
    assert_eq!(one("integrate(1/(1+exp(x)), x)"), "x-log(exp(x)+1)");
}
