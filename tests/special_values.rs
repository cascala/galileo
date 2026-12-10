//! Summation, special-function values and closed-form definite integrals:
//! harmonic numbers, digamma/polygamma at rationals, the constants eulergamma
//! and catalan, rational series by partial fractions, and integrals by series.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn one(code: &str) -> String {
    let mut s = Session::tidy();
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last.replace('\n', "")
}

fn check(cases: &[(&str, &str)]) {
    for (code, want) in cases {
        assert_eq!(one(code), *want, "{}", code);
    }
}

#[test]
fn summation() {
    check(&[
        ("sum(1/n, n, 1, m)", "harmonic(m)"),
        ("sum(1/n^2, n, 1, m)", "harmonic(m, 2)"),
        ("sum(1/(n*(n+1)), n, 1, m)", "m/(m+1)"),
        ("sum(1/(n*(n+1)), n, 1, inf)", "1"),
        ("sum(1/(2*n-1)^2, n, 1, inf)", "pi^2/8"),
        ("sum(1/(2*n+1)^2, n, 0, inf)", "pi^2/8"),
        ("sum(1/(n^2+1), n, 1, inf)", "pi/(2*tanh(pi))-1/2"),
        (
            "sum(1/(n^2+a^2), n, 1, inf)",
            "pi/(2*a*tanh(pi*a))-1/(2*a^2)",
        ),
        ("sum((-1)^n/n^2, n, 1, inf)", "-pi^2/12"),
        ("sum(1/(4*n^2-1), n, 1, inf)", "1/2"),
        ("sum(harmonic(n)/n^2, n, 1, inf)", "2*zeta(3)"),
        ("sum(harmonic(n)/n^3, n, 1, inf)", "pi^4/72"),
        ("sum((-1)^n/(2*n+1)^2, n, 0, inf)", "catalan"),
        ("sum(1/(n^2*(n+1)), n, 1, m)", "harmonic(m, 2)+1/(m+1)-1"),
    ]);
}

#[test]
fn special_function_values() {
    check(&[
        ("digamma(1)", "-eulergamma"),
        ("digamma(2)", "1-eulergamma"),
        ("digamma(1/2)", "-eulergamma-2*log(2)"),
        ("polygamma(1, 1)", "pi^2/6"),
        ("polygamma(1, 1/4)", "pi^2+8*catalan"),
        ("polygamma(2, 1/2)", "-14*zeta(3)"),
        ("harmonic(4)", "25/12"),
        ("harmonic(n)", "harmonic(n)"),
        ("harmonic(1/2)", "2-2*log(2)"),
        ("harmonic(3, 2)", "49/36"),
        ("zeta(2)", "pi^2/6"),
        ("zeta(-1)", "-1/12"),
        ("d(harmonic(x), x)", "polygamma(1, x+1)"),
    ]);
    assert!(one("eval(eulergamma, 30)").starts_with("0.577215664901532860606512090082"));
    assert!(one("eval(catalan, 30)").starts_with("0.915965594177219015054603514932"));
    assert!(one("eval(harmonic(2.5))").starts_with("1.68037230554"));
}

#[test]
fn closed_form_integrals() {
    check(&[
        ("integrate(log(1+x)/(1+x^2), x, 0, 1)", "pi*log(2)/8"),
        ("integrate(log(x)/(1+x^2), x, 0, 1)", "-catalan"),
        ("integrate(log(x)/(x^2-1), x, 0, 1)", "pi^2/8"),
        ("integrate(x/(exp(x)-1), x, 0, inf)", "pi^2/6"),
        ("integrate(x^3/(exp(x)-1), x, 0, inf)", "pi^4/15"),
        ("integrate(1/(exp(x)+1), x, 0, inf)", "log(2)"),
        ("integrate(log(x)^2/(1+x), x, 0, 1)", "3*zeta(3)/2"),
        ("integrate(sin(x)/x, x, 0, inf)", "pi/2"),
        ("integrate(log(x)^2, x, 0, 1)", "2"),
    ]);
}

#[test]
fn guard() {
    check(&[
        ("integrate(1/(1+x^4), x, -inf, inf)", "sqrt(2)*pi/2"),
        ("integrate(exp(-x^2), x, -inf, inf)", "sqrt(pi)"),
        ("sum(1/n^2, n, 1, inf)", "pi^2/6"),
        ("sum(1/n^4, n, 1, inf)", "pi^4/90"),
        ("sum(n^2/2^n, n, 1, inf)", "6"),
        ("sum(binomial(n,k), k, 0, n)", "2^n"),
        ("limit((sin(x)-x)/x^3, x, 0)", "-1/6"),
        ("limit((1+1/n)^n, n, inf)", "e"),
        ("det([1 2 3; 4 5 6; 7 8 10])", "-3"),
        ("solve(x^3-6*x^2+11*x-6==0, x)", "[1, 2, 3]"),
        ("gamma(1/2)", "sqrt(pi)"),
        (
            "dsolve(d(y,x,2)+3*d(y,x)+2*y==0, y, x, 0, [1,0])",
            "2*exp(-x)-exp(-2*x)",
        ),
    ]);
}

#[test]
fn quarter_turn_shifts_simplify() {
    check(&[
        ("simplify(cos(pi/2 - x))", "sin(x)"),
        ("simplify(sin(x + pi))", "-sin(x)"),
        ("simplify(tan(pi/2 - x))", "1/tan(x)"),
        ("simplify(cos(3*pi/2 + 2*y))", "sin(2*y)"),
        ("simplify(sin(pi/2 - x)^2 + sin(x)^2)", "1"),
    ]);
}

#[test]
fn infinite_products() {
    check(&[
        ("prod(1 - 1/k^2, k, 2, inf)", "1/2"),
        ("prod(1 + 1/k^2, k, 1, inf)", "sinh(pi)/pi"),
        ("prod(4*k^2/(4*k^2 - 1), k, 1, inf)", "pi/2"),
        ("prod(cos(pi/2^(k + 1)), k, 1, inf)", "2/pi"),
        ("prod(1 - 1/k^2, k, 2, 10)", "11/20"),
    ]);
    assert!(one("prod(1 + 1/2^k, k, 1, inf)").starts_with("ERROR prod: no closed form"));
}
