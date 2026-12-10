//! Gaps found by the physics lessons (thermodynamics, electromagnetism,
//! quantum, special relativity), fixed together with decimals as floats.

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
fn decimals_are_floats_inside_functions() {
    assert_eq!(one("exp(0.9)"), "2.45960311115695");
    assert_eq!(
        one("function y = g(x)\n y = exp(-(x - 0.3)^2/0.01);\nend\ng(0.4)"),
        "0.36787944117144206"
    );
    // a vector built from a decimal grid stays a vector of floats
    assert_eq!(
        one("xs = 0:0.25:0.5; exp(-(xs - 0.25).^2)"),
        "[0.9394130628134758, 1.0, 0.9394130628134758]"
    );
}

#[test]
fn schrodinger_and_evolve() {
    // harmonic oscillator: E = n + 1/2
    let e = one("s = schrodinger(x^2/2, x, -8, 8, 400); round(s.E(1:3), 2)");
    assert_eq!(e, "[0.5, 1.5, 2.5]");
    // box of length 1: E = n^2 pi^2/2
    let b = one("s = schrodinger(0, x, 0, 1, 200); round(s.E(1)/(pi^2/2), 3)");
    assert_eq!(b, "1.0");
    // normalized: sum |psi|^2 h = 1
    assert_eq!(
        one("s = schrodinger(0, x, 0, 1, 99); round(sum(s.psi(:, 1).^2)/100, 9)"),
        "1.0"
    );
    // a two-level system flips in time pi/2
    assert_eq!(
        one("evolve([1; 0], [0 1; 1 0], pi/2)"),
        "[   0.0;\n -1.0*i]"
    );
    // an eigenstate only changes phase; the norm stays 1
    assert_eq!(
        one(
            "s = schrodinger(x^2/2, x, -6, 6, 120); p = evolve(s.psi(:, 1), s, 3.0); round(sum(abs(p).^2)*12/121, 9)"
        ),
        "1.0"
    );
    assert!(one("evolve([1; 0], [0 1; 2 0], 1)").contains("symmetric"));
}

#[test]
fn complex_matrix_exponential() {
    // e^(-i X t) at t = pi/2 is -i X
    assert_eq!(
        one("expm(-i*[0 1; 1 0], pi/2.0)"),
        "[   0.0, -1.0*i;\n -1.0*i,    0.0]"
    );
}

#[test]
fn subs_with_lists() {
    assert_eq!(one("subs(x*y + y, [x, y], [2, 3])"), "9");
    assert_eq!(one("subs(x - y, [x, y], [y, x])"), "y-x");
    assert!(one("subs(x, [x, y], [1])").contains("2 names but 1 values"));
}

#[test]
fn square_factors_leave_roots() {
    assert_eq!(
        one("assume(u > 0); assume(v > 0); sqrt((1 - u^2)*(1 - v^2)/(u*v + 1)^2)"),
        "sqrt((u^2-1)*(v^2-1))/(u*v+1)"
    );
}

#[test]
fn real_symbols() {
    assert_eq!(
        one("assume(theta, real); abs(cos(theta))^2"),
        "cos(theta)^2"
    );
    assert_eq!(one("abs(cos(theta))^2"), "abs(cos(theta))^2");
    assert_eq!(one("assume(theta, real); assumptions()"), "theta real");
}

#[test]
fn constant_factors_in_definite_integrals() {
    assert_eq!(
        one("integrate((cos(t)^2 + 1)*r^2*exp(-r), r, 0, inf)"),
        "2*(cos(t)^2+1)"
    );
}

#[test]
fn polynomial_systems_with_parameters() {
    assert_eq!(
        one("solve([k - w*B, k*B - m*w], [w, B])"),
        "[-k/sqrt(m), -sqrt(m);\n  k/sqrt(m),  sqrt(m)]"
    );
}

#[test]
fn atomic_mass_unit() {
    assert_eq!(one("const.u"), "1.66053906892e-27 kg");
    assert_eq!(one("convert(12 Da, kg)"), "1.992646882704e-26 kg");
}

#[test]
fn zeta_to_many_digits() {
    assert_eq!(one("eval(zeta(3), 30)"), "1.20205690315959428539973816151");
    assert_eq!(one("eval(zeta(2), 20)"), "1.6449340668482264365");
    assert_eq!(one("eval(zeta(5), 15)"), "1.03692775514337");
}

#[test]
fn tanh_from_sinh_over_cosh() {
    assert_eq!(one("simplify(sinh(x)/cosh(x))"), "tanh(x)");
    assert_eq!(one("simplify(sin(x)/cos(x))"), "tan(x)");
}

#[test]
fn contour_legends_and_field_lines() {
    let l = one("p = legend(contour(x^2 + y^2, x, -2, 2, y, -2, 2), \"r^2\"); p");
    assert!(l.contains("r^2 = 1") && l.contains("r^2 = 3"), "{}", l);
    let f = one("fieldlines([x, y]/(x^2 + y^2), x, -2, 2, y, -2, 2, [0.3 0; 0 0.3])");
    assert!(f.contains("*"), "{}", f);
    assert!(one("fieldplot([x, y]/(x^2 + y^2), x, -2, 2, y, -2, 2, \"unit\")").contains("*"));
}
