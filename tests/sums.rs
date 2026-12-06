//! Closed forms of sums (Gosper's algorithm, the binomial theorem), symbolic
//! binomial coefficients and recurrences (rsolve).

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

#[test]
fn symbolic_binomial() {
    assert_eq!(one("binomial(n, 2)"), "n*(n-1)/2");
    assert_eq!(one("binomial(n, k)"), "binomial(n, k)");
    assert_eq!(one("b = binomial(n, k); n = 6; k = 2; b"), "15");
    assert_eq!(one("binomial(5, 2)"), "10");
}

#[test]
fn gosper_sums() {
    for (code, want) in [
        ("sum(1/(k*(k+1)), k, 1, n)", "n/(n+1)"),
        ("sum(1/(k*(k+1)), k, 1, inf)", "1"),
        ("sum(k*2^k, k, 0, n)", "2^(n+1)*(n-1)+2"),
        ("sum(k*factorial(k), k, 1, n)", "factorial(n+1)-1"),
        ("sum(1/((2*k-1)*(2*k+1)), k, 1, n)", "n/(2*n+1)"),
        ("sum(1/(k^2-1), k, 2, inf)", "3/4"),
        ("sum(x^k/factorial(k), k, 0, inf)", "exp(x)"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    assert_eq!(one("sum(1/k, k, 1, n)"), "harmonic(n)");
    assert!(one("sum(1/(k*sqrt(k)), k, 1, n)").contains("no closed form"));
}

#[test]
fn binomial_sums() {
    assert_eq!(one("sum(binomial(n, k), k, 0, n)"), "2^n");
    assert_eq!(one("sum(k*binomial(n, k), k, 0, n)"), "2^(n-1)*n");
    assert_eq!(one("sum(binomial(n, k)*2^k, k, 0, n)"), "3^n");
    assert_eq!(one("sum(binomial(n, k)^2, k, 0, n)"), "binomial(2*n, n)");
}

#[test]
fn recurrences() {
    for (code, want) in [
        ("rsolve(a(n+2) == a(n+1) + a(n), a, n, [0, 1])", "((sqrt(5)/2+1/2)^n-(1/2-sqrt(5)/2)^n)/sqrt(5)"),
        ("rsolve(a(n) == 2*a(n-1) + 1, a, n, [0])", "2^n-1"),
        ("rsolve(a(n+1) == 3*a(n) + 2^n, a, n, [1])", "2*3^n-2^n"),
        ("rsolve(a(n+2) + a(n) == 0, a, n, [1, 0])", "cos(pi*n/2)"),
        ("rsolve(a(n+1) == (n+1)*a(n), a, n, [1])", "factorial(n)"),
        ("rsolve(a(n+1) == a(n) + n, a, n, [0])", "n*(n-1)/2"),
        ("rsolve(a(n+3) == 6*a(n+2) - 11*a(n+1) + 6*a(n), a, n, [0, 1, 5])", "3^n-2^n"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    assert_eq!(one("rsolve(a(n+2) == a(n+1) + a(n), a, n)"), "C1*((1-sqrt(5))/2)^n+C2*((sqrt(5)+1)/2)^n");
}

#[test]
fn alternating_binomial_sums() {
    assert_eq!(one("sum((-1)^k*binomial(n, k), k, 0, n)"), "0");
    assert_eq!(one("sum((-1)^k*k^2*binomial(n, k), k, 0, n)"), "0");
}

#[test]
fn rational_series() {
    // 1/(a n + b)^k: Hurwitz zeta at rational points, then zeta, pi and logs
    for (code, want) in [
        ("sum(1/(2*n+1)^2, n, 0, inf)", "pi^2/8"),
        ("sum(1/(2*n-1)^2, n, 1, inf)", "pi^2/8"),
        ("sum(1/(2*n+1)^4, n, 0, inf)", "pi^4/96"),
        ("sum(1/(2*n+1)^3, n, 0, inf)", "7*zeta(3)/8"),
        ("sum((-1)^n/(2*n+1), n, 0, inf)", "pi/4"),
        ("sum((-1)^n/(2*n+1)^3, n, 0, inf)", "pi^3/32"),
        ("sum((-1)^(n+1)/n^4, n, 1, inf)", "7*pi^4/720"),
        ("sum((-1)^n/n^3, n, 1, inf)", "-3*zeta(3)/4"),
        ("sum(1/(n^2*(n+1)^2), n, 1, inf)", "pi^2/3-3"),
        ("sum(1/(n*(2*n+1)), n, 1, inf)", "2-2*log(2)"),
        ("sum(1/(n*(3*n+1)), n, 1, inf)", "3-pi/(2*sqrt(3))-3*log(3)/2"),
        ("sum((-1)^n/(3*n+1), n, 0, inf)", "pi/(3*sqrt(3))+log(2)/3"),
        // complex roots: cot and coth by the reflection formula
        ("sum(1/(n^2+1), n, 1, inf)", "pi/(2*tanh(pi))-1/2"),
        ("sum(1/(n^2+n+1), n, 0, inf)", "pi*tanh(sqrt(3)*pi/2)/sqrt(3)"),
        ("sum(n^2/(n^4+4), n, 1, inf)", "pi/(4*tanh(pi))"),
        // cos, sin, cosh, sinh as series
        ("sum((-1)^n/factorial(2*n), n, 0, inf)", "cos(1)"),
        ("sum((-1)^n*x^(2*n+1)/factorial(2*n+1), n, 0, inf)", "sin(x)"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    // values that are not elementary stay exact as polygamma values
    assert_eq!(one("sum(1/(3*n+1)^2, n, 0, inf)"), "polygamma(1, 1/3)/9");
    assert!(one("sum(1/(2*n+1), n, 0, inf)").contains("diverges"));
    assert!(one("sum(1/(n^2-4), n, 1, inf)").contains("infinite at n = 2"));
}

#[test]
fn sums_without_closed_form() {
    // the error gives the number; eval(...) and calc = "eval" return it
    let e = one("sum(1/(n^3+1), n, 0, inf)");
    assert!(e.contains("no closed form") && e.contains("1.68650334"), "{}", e);
    assert!(one("eval(sum(1/(n^3+1), n, 0, inf))").starts_with("1.68650334"));
    assert!(one("calc = \"eval\"; sum(1/binomial(2*n, n), n, 1, inf)").starts_with("0.7363998587"));
    // long sums in floating point, exact ones pairwise
    assert!(one("sum(1.0/n^2, n, 1, 1000000)").starts_with("1.64493306684"));
    assert!(one("eval(sum(1/n^2, n, 1, 200000))").starts_with("1.64492906"));
    assert!(one("sum(1/n^2, n, 1, 200000)").contains("at most 100000 terms with exact arithmetic"));
    assert_eq!(one("sum(1/n^2, n, 1, 3)"), "49/36");
    assert_eq!(one("calc = \"eval\"; sum(n, n, 1, 10)"), "55");
}
