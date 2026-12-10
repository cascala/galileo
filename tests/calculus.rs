//! The calculus sequence: teach notes for d, integrate and limit, series
//! convergence tests, Riemann sums and inequalities.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

/// The last value and its notes (plain text)
fn run(code: &str) -> (String, String) {
    let mut s = Session::tidy();
    let mut last = String::new();
    let mut notes = String::new();
    for (r, _, n) in s.run_notes(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
        notes = n
            .into_iter()
            .map(|n| n.plain)
            .collect::<Vec<_>>()
            .join("\n");
    }
    (last, notes)
}

fn has(code: &str, value: &str, parts: &[&str]) {
    let (v, n) = run(code);
    assert_eq!(v, value, "{}", code);
    for p in parts {
        assert!(n.contains(p), "{}: missing {:?} in\n{}", code, p, n);
    }
}

const T: &str = "explain = \"teach\"; ";

#[test]
fn derivative_steps() {
    has(
        &format!("{T}d(sin(x^2), x)"),
        "2*x*cos(x^2)",
        &["Chain rule", "u = x^2", "Power rule"],
    );
    has(
        &format!("{T}d((x^2+1)/(x-1), x)"),
        "2*x/(x-1)-(x^2+1)/(x-1)^2",
        &[
            "Quotient rule",
            "(2*x·(x-1) − (x^2+1)·1)",
            "(x^2-2*x-1)/(x-1)^2",
        ],
    );
    has(
        &format!("{T}deriv(x^2*exp(3*x), x)"),
        "3*exp(3*x)*x^2+2*exp(3*x)*x",
        &["Product rule", "exponential"],
    );
    has(
        &format!("{T}d(x^x, x)"),
        "x^x*(log(x)+1)",
        &["base and the exponent"],
    );
    has(
        &format!("{T}d(5*x^4 - 3*x + 7, x)"),
        "20*x^3-3",
        &["Sum rule", "Constant factor"],
    );
    // brief: no steps
    let (_, n) = run("d(sin(x^2), x)");
    assert!(!n.contains("Chain rule"), "{}", n);
}

#[test]
fn integral_methods() {
    has(
        &format!("{T}integrate(x*exp(x), x)"),
        "exp(x)*(x-1)",
        &["by parts", "u = x", "Check by differentiating"],
    );
    has(
        &format!("{T}integrate(2*x*cos(x^2), x)"),
        "sin(x^2)",
        &["Substitution", "u = x^2", "cos(u) du"],
    );
    has(
        &format!("{T}integrate(1/(x^2-1), x)"),
        "(log(x-1)-log(x+1))/2",
        &["Partial fractions"],
    );
    has(
        &format!("{T}integrate(3*x^2 + 2*x - 5, x)"),
        "x^3+x^2-5*x",
        &["Term by term", "power rule"],
    );
    has(
        &format!("{T}integrate(sin(x)^2, x)"),
        "x/2-sin(2*x)/4",
        &["sin(a)^2"],
    );
    has(
        &format!("{T}integrate(x^2, x, 0, 3)"),
        "9",
        &["fundamental theorem", "F(3) − F(0)"],
    );
    // a power of x times a logarithm goes by parts
    has(
        &format!("{T}integrate(log(x)/x^2, x)"),
        "-(log(x)+1)/x",
        &["u = log(x)"],
    );
}

#[test]
fn limit_steps() {
    has(
        &format!("{T}limit(sin(t)/t, t, 0)"),
        "1",
        &["0/0", "L'Hôpital"],
    );
    has(
        &format!("{T}limit((x^2-1)/(x-1), x, 1)"),
        "2",
        &["Factor and cancel", "(x-1)*(x+1)", "x+1"],
    );
    has(
        &format!("{T}limit((3*x^2+1)/(2*x^2-x), x, inf)"),
        "3/2",
        &["highest powers", "equal degrees"],
    );
    has(&format!("{T}limit(x^2+3, x, 2)"), "7", &["Plug in"]);
}

#[test]
fn series_tests() {
    has("converges(1/n^2, n)", "true", &["p-series"]);
    has("converges(1/n, n)", "false", &["p-series", "p = 1"]);
    has("converges(n/(n+1), n)", "false", &["Divergence test"]);
    has(
        "converges(2^n/factorial(n), n)",
        "true",
        &["Ratio test", "2/(n+1)"],
    );
    has(
        "converges((2/3)^n, n)",
        "true",
        &["Ratio test", "always 2/3"],
    );
    has(
        "converges((-1)^n/n, n)",
        "true",
        &["Alternating series test", "conditionally"],
    );
    has("converges((-1)^n/n^2, n)", "true", &["absolutely"]);
    has(
        "converges(1/(n*log(n)), n)",
        "false",
        &["Integral test", "log(log(n))"],
    );
    has("converges(1/(n^2+1), n)", "true", &["limit comparison"]);
    has("converges(log(n)/n^2, n)", "true", &["Comparison test"]);
    has("converges(1/log(n), n)", "false", &["harmonic"]);
    has("converges(1/sqrt(n^3+1), n)", "true", &["p = 3/2"]);
}

#[test]
fn riemann_sums() {
    has(
        "riemannsum(x^2, x, 0, 1, 4)",
        "21/64",
        &["Midpoint sum", "1/3"],
    );
    has(
        "riemannsum(x^2, x, 0, 1, 4, \"left\")",
        "7/32",
        &["Left Riemann sum"],
    );
    has("riemannsum(x^2, x, 0, 1, 4, \"right\")", "15/32", &[]);
    has("riemannsum(x^2, x, 0, 1, 4, \"trap\")", "11/32", &[]);
    // Simpson's rule is exact for cubics
    has("riemannsum(x^3, x, 0, 2, 2, \"simpson\")", "4", &[]);
    let (v, _) = run("riemannsum(sin(x), x, 0, pi, 6, \"simpson\")");
    assert!((v.parse::<f64>().unwrap() - 2.000863).abs() < 1e-5, "{}", v);
    assert!(
        run("riemannsum(x, x, 0, 1, 3, \"simpson\")")
            .0
            .contains("even")
    );
    let (_, n) = run(&format!("{T}riemannsum(x^2, x, 0, 1, 4, \"trap\")"));
    assert!(n.contains("f(x0)/2") && n.contains("factor 4"), "{}", n);
    let (v, _) = run("riemannplot(x^2, x, 0, 1, 4, \"left\")");
    assert!(v.contains("left Riemann sum") && v.contains("x^2"), "{}", v);
}

#[test]
fn inequalities() {
    has(
        "solve(x^2 - 4 > 0, x)",
        "[-inf, -2; 2, inf]",
        &["x < -2 or x > 2"],
    );
    has("solve(x^2 - 4 <= 0, x)", "[-2, 2]", &["-2 <= x <= 2"]);
    has(
        "solve((x-1)/(x+2) >= 0, x)",
        "[-inf, -2; 1, inf]",
        &["x < -2 or x >= 1"],
    );
    has("solve(x^2 + 1 < 0, x)", "[]", &["no real number"]);
    has("solve((x-1)^2 <= 0, x)", "[1, 1]", &["x = 1"]);
    has("solve((x-1)^2 >= 0, x)", "[-inf, inf]", &["every x"]);
    has("solve(x^3 - x > 0, x)", "[-1, 0; 1, inf]", &[]);
    has("solve(2*x + 3 < 7, x)", "[-inf, 2]", &["x < 2"]);
    has("solve(x^2 < 2, x)", "[-sqrt(2), sqrt(2)]", &[]);
    has(
        &format!("{T}solve((x-1)/(x+2) >= 0, x)"),
        "[-inf, -2; 1, inf]",
        &["sign table", "-2 (undefined)"],
    );
}
