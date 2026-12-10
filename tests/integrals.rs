//! Antiderivatives a calculus course asks for: complete rational functions,
//! powers of logarithms, trigonometric, hyperbolic and exponential
//! substitutions. Each is also checked by the engine itself (its derivative
//! must match the integrand), so these pin down the form of the answer.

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
fn rational_functions() {
    for (code, want) in [
        ("integrate(1/(x^2+1)^2, x)", "x/(2*(x^2+1))+atan(x)/2"),
        ("integrate(1/((x^2+1)*(x^2+4)), x)", "atan(x)/3-atan(x/2)/6"),
        (
            "integrate(1/(x^3+1), x)",
            "atan((2*x-1)/sqrt(3))/sqrt(3)+log(x+1)/3-log(x^2-x+1)/6",
        ),
        (
            "integrate((x^3+1)/(x^2-1)^2, x)",
            "log(x-1)/4+3*log(x+1)/4+1/(2*(1-x))",
        ),
        (
            "integrate(1/(1+x^4), x)",
            "sqrt(2)*(2*atan(sqrt(2)*x-1)-log(x^2-sqrt(2)*x+1)+2*atan(sqrt(2)*x+1)+log(sqrt(2)*x+x^2+1))/8",
        ),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    // an irreducible cubic: its real root in radicals
    assert!(one("integrate(1/(x^3+2), x)").contains("log(2^(1/3)+x)"));
}

#[test]
fn logarithms_by_parts() {
    assert_eq!(one("integrate(log(x)^2, x)"), "x*(log(x)^2-2*log(x)+2)");
    assert_eq!(
        one("integrate(x*log(x)^2, x)"),
        "x^2*(2*log(x)^2-2*log(x)+1)/4"
    );
    assert_eq!(
        one("integrate(log(x)^3/x^2, x)"),
        "-(log(x)^3+3*log(x)^2+6*log(x)+6)/x"
    );
}

#[test]
fn trigonometric_substitution() {
    for (code, want) in [
        ("integrate(sqrt(1-x^2), x)", "(x*sqrt(1-x^2)+asin(x))/2"),
        ("integrate(sqrt(4-x^2), x)", "(x*sqrt(4-x^2)+4*asin(x/2))/2"),
        ("integrate(sqrt(x^2+1), x)", "(x*sqrt(x^2+1)+asinh(x))/2"),
        ("integrate(1/(x^2*sqrt(1-x^2)), x)", "-sqrt(1-x^2)/x"),
        ("integrate(1/(1+x^2)^(3/2), x)", "x/sqrt(x^2+1)"),
        (
            "integrate(sqrt(2*x-x^2), x)",
            "asin(x-1)/2+(x-1)*sqrt(2*x-x^2)/2",
        ),
        ("integrate(sqrt(1-x^2), x, 0, 1)", "pi/4"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
}

#[test]
fn trigonometric_and_exponential_rational() {
    for (code, want) in [
        (
            "integrate(sec(x)^3, x)",
            "sin(x)/(2*cos(x)^2)+log(sin(x)+1)/4-log(1-sin(x))/4",
        ),
        ("integrate(tan(x)^3, x)", "1/(2*cos(x)^2)+log(cos(x))"),
        (
            "integrate(1/(2+cos(x)), x)",
            "2*atan(tan(x/2)/sqrt(3))/sqrt(3)",
        ),
        ("integrate(cos(x)/(1+sin(x)^2), x)", "atan(sin(x))"),
        ("integrate(1/(1+exp(x)), x)", "x-log(exp(x)+1)"),
        ("integrate(1/cosh(x), x)", "2*atan(exp(x))"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
}

#[test]
fn still_refused() {
    // no elementary antiderivative: an honest refusal, not a wrong answer
    assert!(one("integrate(sin(x)/log(x), x)").starts_with("ERROR"));
    assert!(one("integrate(sin(sin(x)), x)").starts_with("ERROR"));
    // atan(x)^2 has no elementary antiderivative, but one with polylog(2, ...)
    assert_eq!(
        one("eval(integrate(atan(x)^2, x, 0, 1))"),
        "0.24528120346676652"
    );
    assert!(one("integrate(atan(x)^2, x)").contains("polylog"));
}

#[test]
fn square_roots_of_sin_and_cos_are_elliptic() {
    // E(phi | 2) and F(phi | 2): 1 - 2 sin(phi)^2 = cos(2 phi)
    assert_eq!(
        one("integrate(sqrt(sin(x)), x)"),
        "-2*elliptice(pi/4-x/2, 2)"
    );
    assert_eq!(
        one("integrate(sqrt(cos(3*x)), x)"),
        "2*elliptice(3*x/2, 2)/3"
    );
    for f in [
        "sqrt(sin(x))",
        "sqrt(cos(3*x))",
        "1/sqrt(sin(x))",
        "1/sqrt(cos(2*x+1))",
    ] {
        assert_eq!(
            one(&format!("simplify(d(integrate({f}, x), x) - {f})")),
            "0",
            "{f}"
        );
    }
    // the area under one arch, against numeric quadrature
    assert_eq!(
        one("eval(integrate(sqrt(sin(x)), x, 0, pi))")[..10],
        *"2.39628046"
    );
}

#[test]
fn piecewise_integrands_are_split_exactly() {
    for (code, want) in [
        ("integrate(abs(sin(x)), x, 0, 3*pi)", "6"),
        ("integrate(abs(x^2 - 1), x, -2, 2)", "4"),
        ("integrate(max(x, x^2), x, 0, 2)", "17/6"),
        ("integrate(sign(x - 1)*x, x, 0, 3)", "7/2"),
        ("integrate(abs(cos(2*x))*x, x, 0, pi)", "pi"),
    ] {
        assert_eq!(one(code), want, "{code}");
    }
}

#[test]
fn classic_definite_families() {
    for (code, want) in [
        ("integrate(log(2 + 2*cos(x)), x, 0, pi)", "0"),
        (
            "integrate(log(1 + cos(x)/2), x, 0, pi)",
            "pi*log((sqrt(3)+2)/4)",
        ),
        (
            "integrate(log(sin(x))^2, x, 0, pi/2)",
            "pi^3/24+pi*log(2)^2/2",
        ),
        ("integrate(sin(x)/sinh(x), x, 0, inf)", "pi*tanh(pi/2)/2"),
        ("integrate(cos(x)/cosh(x), x, 0, inf)", "pi/(2*cosh(pi/2))"),
        (
            "integrate(exp(-x^2 - 1/x^2), x, 0, inf)",
            "sqrt(pi)/(2*exp(2))",
        ),
        ("integrate((cos(x) - exp(-x))/x, x, 0, inf)", "0"),
    ] {
        assert_eq!(one(code), want, "{code}");
    }
}

#[test]
fn quartics_split_over_the_reals() {
    // irreducible quartics whose resolvent cubic has no rational root: checked by differentiating
    for (f, at) in [
        ("1/(x^4+x+1)", "0.7"),
        ("x^2/(x^4+x+1)", "-1.3"),
        ("1/(x^4+4*x^3+x+1)", "0.4"),
        ("(x^3+2)/(x^4-2*x-1)", "3"),
    ] {
        let code = format!(
            "f = {}; F = integrate(f, x); eval(subs(diff(F, x) - f, x, {}))",
            f, at
        );
        let r: f64 = one(&code).parse().unwrap_or_else(|_| panic!("{}", code));
        assert!(r.abs() < 1e-12, "{}: {}", f, r);
    }
    // about half the size of the formula from the four roots
    assert!(one("integrate(1/(x^4+x+1), x)").len() < 1600);
}

#[test]
fn partial_fractions_with_letters() {
    assert_eq!(one("integrate(s/(r*(r-s)), r)"), "log(r-s)-log(r)");
    let code = "f = (x+a)/((x-a)*(x-b)); eval(subs(subs(subs(diff(integrate(f, x), x) - f, a, 2), b, 5), x, 7))";
    assert_eq!(one(code), "0.0");
}

#[test]
fn symmetric_definite_integrals() {
    // half the integral of f(x) + f(s(x)) |s'(x)| for a symmetry s of the interval
    for (code, want) in [
        ("integrate(log(1+x)/(1+x^2), x, 0, 1)", "pi*log(2)/8"),
        ("integrate(log(1+tan(x)), x, 0, pi/4)", "pi*log(2)/8"),
        ("integrate(x*sin(x)/(1+cos(x)^2), x, 0, pi)", "pi^2/4"),
        (
            "integrate(sin(x)^3/(sin(x)^3+cos(x)^3), x, 0, pi/2)",
            "pi/4",
        ),
        ("integrate(log(x)/(1+x^2), x, 0, inf)", "0"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
}

#[test]
fn log_products_on_the_unit_interval() {
    // Beta-function derivatives
    assert_eq!(one("integrate(log(x)*log(1-x), x, 0, 1)"), "(12-pi^2)/6");
    assert_eq!(
        one("integrate(log(x)^2*log(1-x), x, 0, 1)"),
        "(pi^2+6*zeta(3)-18)/3"
    );
    assert_eq!(
        one("integrate(sqrt(x)*log(x)*log(1-x), x, 0, 1)"),
        "(112-9*pi^2-24*log(2))/27"
    );
    // 1/x or 1/(1-x) next to a log: the series route
    assert_eq!(one("integrate(log(x)*log(1-x)/x, x, 0, 1)"), "zeta(3)");
    assert_eq!(one("integrate(log(x)*log(1-x)/(1-x), x, 0, 1)"), "zeta(3)");
    assert_eq!(one("integrate(log(x)^2*log(1-x)/x, x, 0, 1)"), "-pi^4/45");
    // these stay as they were
    assert_eq!(one("integrate(log(1-x)/x, x, 0, 1)"), "-pi^2/6");
    assert_eq!(one("integrate(log(x)^2/(1-x), x, 0, 1)"), "2*zeta(3)");
    assert_eq!(one("integrate(log(x)^2, x, 0, 1)"), "2");
    assert_eq!(one("integrate(log(sin(x)), x, 0, pi/2)"), "-pi*log(2)/2");
    assert_eq!(one("integrate(log(x)^2/(1+x^2), x, 0, inf)"), "pi^3/8");
    assert_eq!(one("integrate(x^3/(exp(x)-1), x, 0, inf)"), "pi^4/15");
}

#[test]
fn shapes_with_closed_forms() {
    for (code, want) in [
        ("integrate(sqrt(1 + sin(x)), x)", "-2*cos(x)/sqrt(sin(x)+1)"),
        (
            "integrate(x*exp(atan(x))/(1 + x^2)^(3/2), x)",
            "exp(atan(x))*(x-1)/(2*sqrt(x^2+1))",
        ),
        (
            "integrate(1/sqrt(1 + x^4), x)",
            "ellipticf(2*atan(x), 1/2)/2",
        ),
        (
            "integrate(1/(sqrt(1 - x^2)*sqrt(1 - x^2/2)), x)",
            "ellipticf(asin(x), 1/2)",
        ),
        (
            "integrate(sqrt(1 - x^2/4)/sqrt(1 - x^2), x)",
            "elliptice(asin(x), 1/4)",
        ),
        (
            "integrate(sqrt(sin(x))*cos(x)^2, x)",
            "2*(sin(x)^(3/2)*cos(x)-2*elliptice(pi/4-x/2, 2))/5",
        ),
        (
            "integrate(besselj(0, x) - besselj(1, x)/x, x)",
            "besselj(1, x)",
        ),
        ("integrate(log(x)/(x^2 + 4), x, 0, inf)", "pi*log(2)/4"),
        ("integrate(floor(x), x, 0, 7/2)", "9/2"),
        ("integrate(x^i, x, 0, 1)", "1/2-i/2"),
        (
            "integrate(log(x)/(1 + x^2), x, 0, 1) + integrate(log(x)/(1 + x^2), x, 1, inf)",
            "0",
        ),
        ("floor(x) + floor(5/2)", "floor(x)+2"),
    ] {
        assert_eq!(one(code), want, "{code}");
    }
    // answers checked by differentiating back
    for f in [
        "sqrt(x + sqrt(x^2 + 1))",
        "1/sqrt(1 - x^3)",
        "sin(x)^(5/2)",
        "cos(x)^(-3/2)",
    ] {
        let v = one(&format!(
            "eval(subs(deriv(integrate({f}, x), x) - ({f}), x, 0.4))"
        ));
        assert!(v.parse::<f64>().unwrap().abs() < 1e-9, "{f}: {v}");
    }
}

#[test]
fn letters_in_definite_integrals() {
    for (code, want) in [
        (
            "assume(a > 0); integrate(exp(-a*x^2)*cos(b*x), x, 0, inf)",
            "sqrt(pi)*exp(-b^2/(4*a))/(2*sqrt(a))",
        ),
        (
            "assume(a > 0); integrate(1/(a^2 + x^2)^2, x, 0, inf)",
            "pi/(4*a^3)",
        ),
        ("sum(integrate(x^k, x, 0, 1)/2^k, k, 0, inf)", "2*log(2)"),
    ] {
        assert_eq!(one(code), want, "{code}");
    }
}

#[test]
fn log_series_on_the_unit_interval_is_fast() {
    // tried before the long search for an antiderivative that does not exist
    let t = std::time::Instant::now();
    assert_eq!(one("integrate(log(x)^2/(1 + x^2), x, 0, 1)"), "pi^3/16");
    assert_eq!(one("integrate(log(x)^3/(1 - x), x, 0, 1)"), "-pi^4/15");
    assert!(t.elapsed().as_secs() < 5, "took {:?}", t.elapsed());
}

/// (e^w)^k for a fraction k is integrated as e^(k w) and the answer is put back in
/// terms of (e^w)^k, where differentiating it is exact for complex w too
#[test]
fn fractional_powers_of_exp() {
    for (code, want) in [
        (
            "integrate(cos(x)^2*sqrt(exp(-x)), x)",
            "sqrt(exp(-x))*(4*sin(2*x)-cos(2*x)-17)/17",
        ),
        (
            "integrate(sqrt(exp(x))*sin(x), x)",
            "2*sqrt(exp(x))*(sin(x)-2*cos(x))/5",
        ),
        (
            "integrate(exp(x)^(1/3)*x*cos(x), x)",
            "3*exp(x)^(1/3)*(15*x*sin(x)+5*x*cos(x)-9*sin(x)+12*cos(x))/50",
        ),
        (
            "integrate(sqrt(exp(2*x+1))*sin(x)^3, x)",
            "sqrt(exp(2*x+1))*(15*sin(x)-15*cos(x)-sin(3*x)+3*cos(3*x))/40",
        ),
        (
            "integrate(sin(x)^2/sqrt(exp(x)), x)",
            "(cos(2*x)-4*sin(2*x)-17)/(17*sqrt(exp(x)))",
        ),
        // e^(n w) and (e^w)^k are powers of one base
        ("exp(-x)/sqrt(exp(-x))", "sqrt(exp(-x))"),
        (
            "f = cos(x)^2*sqrt(exp(-x)); simplify(trigreduce(deriv(integrate(f, x), x) - f))",
            "0",
        ),
        // a positive number comes out of the root first: sqrt(4*e^w) = 2*sqrt(e^w)
        (
            "integrate(cos(x)^2*sqrt(4*exp(-x)), x)",
            "2*sqrt(exp(-x))*(4*sin(2*x)-cos(2*x)-17)/17",
        ),
        (
            "integrate(sqrt(pi*exp(x))*sin(x), x)",
            "2*sqrt(pi)*sqrt(exp(x))*(sin(x)-2*cos(x))/5",
        ),
        // with x real the root opens up
        (
            "assume(x, real); integrate(cos(x)^2*sqrt(exp(-x)), x)",
            "exp(-x/2)*(4*sin(2*x)-cos(2*x)-17)/17",
        ),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    // a high power: the derivative matches at sample points
    let code =
        "f = cos(x)^23*sqrt(4*exp(-x)); F = integrate(f, x); eval(subs(deriv(F, x) - f, x, 0.7))";
    let r: f64 = one(code).parse().unwrap_or_else(|_| panic!("{}", code));
    assert!(r.abs() < 1e-12, "{}", r);
    // a polynomial times powers of sines: still found, checked by the engine
    assert!(
        one("integrate(x^2*sqrt(exp(3*x))*cos(2*x)^2*sin(x), x)").starts_with("sqrt(exp(3*x))*(")
    );
}
