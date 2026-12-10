//! rootsum: sums over the roots of a polynomial, and over the common roots of a system.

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
fn one_variable() {
    for (code, want) in [
        // closed-form roots: written out
        ("rootsum(t^2 - 2, t, 1/(1 + t))", "-2"),
        // a polynomial or a fraction in t: from the coefficients, no roots needed
        ("rootsum(t^5 + t + 3, t, t^2)", "0"),
        ("rootsum(t^5 + t + 3, t, t^4)", "-4"),
        ("rootsum(t^5 + t + 3, t, 1/(1 + t))", "-6"),
        ("rootsum(t^3 - a*t - b, t, t^2)", "2*a"),
        // otherwise kept, and differentiated term by term
        (
            "rootsum(t^5 + t + 3, t, log(x - t))",
            "rootsum(t^5+t+3, t, log(x-t))",
        ),
        // the sum of 1/(x - t) over the roots is p'(x)/p(x)
        (
            "d(rootsum(t^5 + t + 3, t, log(x - t)), x)",
            "(5*x^4+1)/(x^5+x+3)",
        ),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    // the sum of log(2 - t) is log of the product of (2 - t), which is log(p(2)) = log(37)
    assert!(one("eval(rootsum(t^5 + t + 3, t, log(2 - t)))").starts_with("3.61091791264422"));
    // the integral of 1/(x^5 + x + 3) comes out with it, and matches the number
    let f = "F = integrate(1/(x^5 + x + 3), x); ";
    assert!(one(&format!("{}F", f)).starts_with("rootsum(t^5+t+3, t, "));
    assert_eq!(
        one(&format!("{}eval(subs(F, x, 1) - subs(F, x, 0))", f)),
        "0.27774098455169705"
    );
    // differentiating gives the integrand back exactly (partial fractions read backwards)
    assert_eq!(one(&format!("{}d(F, x)", f)), "1/(x^5+x+3)");
    // a binomial t^5 = 2 has radical roots: 2^(1/5) times the fifth roots of unity
    assert!(one("solve(t^5 == 2, t)").starts_with("[2^(1/5), 2^(1/5)*"));
}

#[test]
fn systems() {
    for (code, want) in [
        // a circle and a line meet at (1, 2) and (-2, -1)
        ("rootsum([x^2 + y^2 - 5, x - y + 1], [x, y], x*y)", "4"),
        // a line meets an elliptic curve in three points; their x add up to m^2
        (
            "rootsum([y^2 - x^3 - a*x - b, y - m*x - c], [x, y], x)",
            "m^2",
        ),
        // no linear equation: the trace of multiplication modulo a Groebner basis
        ("rootsum([x^2 + y^2 - 5, x*y - 2], [x, y], x^2)", "10"),
        ("rootsum([x^2 + y^2 - 5, x*y - 2], [x, y], 1)", "4"),
        (
            "rootsum([x^2 + y^2 - 5, x*y - 2], [x, y], 1/(x + 3))",
            "39/20",
        ),
        ("rootsum([x^3 + y - 1, y^2 - x], [x, y], x + y)", "0"),
        // one equation in a list is the plain form
        ("rootsum([t^2 - 2], [t], t^2)", "4"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    assert!(
        one("rootsum([x^2 + y^2 - 1, x^2 + y^2 - 4], [x, y], 1)").contains("no common solution")
    );
    assert!(one("rootsum([x - y, 2*x - 2*y], [x, y], 1)").contains("infinitely many"));
}
