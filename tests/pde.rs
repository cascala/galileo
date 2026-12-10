//! Partial differential equations: heat (Crank-Nicolson), wave (leapfrog),
//! Laplace and Poisson (five-point formula), checked against exact solutions.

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

fn num(code: &str) -> f64 {
    let r = one(code);
    r.parse().unwrap_or_else(|_| panic!("{} gave {}", code, r))
}

fn close(code: &str, want: f64, tol: f64) {
    let got = num(code);
    assert!(
        (got - want).abs() < tol,
        "{}: got {}, want {}",
        code,
        got,
        want
    );
}

#[test]
fn heat_equation() {
    // one Fourier mode decays like exp(-pi^2 k t)
    let e = (-std::f64::consts::PI.powi(2) * 0.1).exp();
    close(
        "s = heat(sin(pi*x), x, 0, 1, 0.1); u = s.u; max(u(end))",
        e,
        1e-4,
    );
    close(
        "s = heat(sin(pi*x), x, 0, 1, 0.2, {k: 1/2}); u = s.u; max(u(end))",
        e,
        1e-4,
    );
    // fixed end values: the straight line is the steady state
    close(
        "s = heat(0, x, 0, 2, 20, {left: 1, right: 3}); u = s.u; r = u(end); r(51)",
        2.0,
        1e-6,
    );
    // insulated ends keep the total heat: the average stays 1/2
    close(
        "s = heat(x, x, 0, 1, 1, {left: \"insulated\", right: \"insulated\"}); u = s.u; mean(u(end))",
        0.5,
        2e-3,
    );
    // a source: u_t = u_xx + 2 tends to x (1 - x)
    close(
        "s = heat(0, x, 0, 1, 5, {source: 2}); u = s.u; r = u(end); r(51)",
        0.25,
        1e-4,
    );
    // shape of the record
    assert_eq!(
        one("s = heat(0, x, 0, 1, 1, {n: 10, frames: 4}); size(s.u)"),
        "[5, 11]"
    );
    assert!(one("heat(0, x, 0, 1, 1, {q: 1})").starts_with("ERROR heat: unknown option q"));
    assert!(one("heat(0, x, 0, 1, -1)").starts_with("ERROR heat: the time T must be positive"));
}

#[test]
fn wave_equation() {
    // a standing wave comes back inverted after half a period
    close(
        "s = wave(sin(pi*x), 0, x, 0, 1, 1, {frames: 2}); u = s.u; min(u(end))",
        -1.0,
        1e-3,
    );
    close(
        "s = wave(sin(pi*x), 0, x, 0, 1, 2, {frames: 2}); u = s.u; max(u(end))",
        1.0,
        1e-3,
    );
    // speed c: same after T / c
    close(
        "s = wave(sin(pi*x), 0, x, 0, 1, 1/2, {c: 2, frames: 1}); u = s.u; min(u(end))",
        -1.0,
        1e-3,
    );
    // d'Alembert: a bump splits into two halves
    close(
        "s = wave(exp(-400*(x - 1/2)^2), 0, x, 0, 1, 1/4, {n: 400, frames: 1}); u = s.u; max(u(end))",
        0.5,
        1e-2,
    );
    // starting velocity: u = sin(pi x) sin(pi t) / pi
    close(
        "s = wave(0, sin(pi*x), x, 0, 1, 1/2, {frames: 1}); u = s.u; max(u(end))",
        1.0 / std::f64::consts::PI,
        1e-3,
    );
    // damping takes energy out
    assert!(
        num("s = wave(sin(pi*x), 0, x, 0, 1, 2, {damping: 1, frames: 1}); u = s.u; max(u(end))")
            < 0.5
    );
}

#[test]
fn laplace_and_poisson() {
    use std::f64::consts::PI;
    // u = sin(pi x) sinh(pi y) / sinh(pi) at the centre
    close(
        "s = poisson(0, 0, x, 0, 1, y, 0, 1, {top: sin(pi*x)}); u = s.u; u(21, 21)",
        (PI / 2.0).sinh() / PI.sinh(),
        5e-4,
    );
    // a harmonic edge function is reproduced exactly
    close(
        "s = poisson(0, x^2 - y^2, x, -1, 1, y, -1, 1); u = s.u; u(31, 21)",
        -0.25,
        1e-8,
    );
    // u_xx + u_yy = -2 with u = 0 on the edge of the unit square
    close(
        "s = poisson(-2, 0, x, 0, 1, y, 0, 1); u = s.u; u(21, 21)",
        0.147352,
        1e-3,
    );
    // a non-square rectangle: rows follow y
    assert_eq!(
        one("s = poisson(0, 0, x, 0, 2, y, 0, 1, {n: 20}); size(s.u)"),
        "[11, 21]"
    );
    // laplace is only the Laplace transform; the old solver form names poisson
    assert_eq!(one("laplace(exp(-t), t, s)"), "1/(s+1)");
    assert!(one("laplace(0, x, 0, 1, y, 0, 1)").contains("poisson(0, g"));
}

#[test]
fn pdeplot_kinds() {
    for code in [
        "pdeplot(heat(sin(pi*x), x, 0, 1, 0.1))",
        "pdeplot(heat(sin(pi*x), x, 0, 1, 0.1), \"lines\")",
        "pdeplot(wave(sin(pi*x), 0, x, 0, 1, 1), \"map\")",
        "pdeplot(poisson(0, 0, x, 0, 1, y, 0, 1, {top: 1}))",
        "pdeplot(poisson(0, 0, x, 0, 1, y, 0, 1, {top: 1}), \"surface\")",
    ] {
        assert!(
            !one(code).starts_with("ERROR"),
            "{} gave {}",
            code,
            one(code)
        );
    }
    assert!(one("pdeplot(poisson(0, 0, x, 0, 1, y, 0, 1), \"animate\")").starts_with("ERROR"));
}

#[test]
fn more_equations() {
    for (code, want) in [
        ("dsolve(d(y, x)^2 == 4*y, y, x)", "(C1+x)^2"),
        (
            "dsolve(x*d(y, x, 2) - d(y, x) + 4*x^3*y == 0, y, x)",
            "C1*cos(x^2)+C2*sin(x^2)",
        ),
        (
            "dsolve(d(u, x, 2) + d(u, y, 2) == 0, u, [x, y], [u(x, 0) == sin(x), u(x, pi) == 0, u(0, y) == 0, u(pi, y) == 0])",
            "-sin(x)*sinh(y-pi)/sinh(pi)",
        ),
        (
            "dsolve(d(u, x, 2) + 2*d(d(u, x), y) + d(u, y, 2) == 0, u, [x, y])",
            "x*G(y-x)+F(y-x)",
        ),
        (
            "dsolve(d(u, t) == d(u, x, 2) + d(u, y, 2), u, [x, y, t], [u(0, y, t) == 0, u(pi, y, t) == 0, u(x, 0, t) == 0, u(x, pi, t) == 0, u(x, y, 0) == sin(x)*sin(2*y)])",
            "exp(-5*t)*sin(x)*sin(2*y)",
        ),
    ] {
        assert_eq!(one(code), want, "{code}");
    }
    // an Euler system: the answer put back into both equations
    let r = one(
        "s = dsolve([t*d(x, t) == x + y, t*d(y, t) == x - y], [x, y], t); [x, y] = s; C1 = 2; C2 = -3; eval(subs(t*d(x, t) - x - y, t, 1.7))",
    );
    assert!(r.parse::<f64>().unwrap().abs() < 1e-9, "{r}");
    // a start that is not a sum of modes is refused
    assert!(
        one("dsolve(d(u, t) == d(u, x, 2) + d(u, y, 2), u, [x, y, t], [u(x, y, 0) == x^2*y^3])")
            .starts_with("ERROR")
    );
}
