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
    assert!(one("sum(1/k, k, 1, n)").contains("Gosper"));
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
