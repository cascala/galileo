//! Structural engineering: the engine fixes found while writing the structures
//! lessons (numbers, step functions and beams, generalized eigenvalues, units).
//! Each test is a case that once failed or gave a wrong or unreadable answer.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn one(code: &str) -> String {
    let mut s = Session::new();
    s.set("explain", galileo_rs::Expr::Str("off".into()));
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v)
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" ")
                .replace("[ ", "["),
            Ok(Output::Nothing) => String::new(),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

#[test]
fn float_formulas_keep_full_precision() {
    // coefficients used to be rounded to 12 digits inside formulas
    assert_eq!(
        one("calc = \"eval\"; f = 0.1*x + 0.2; subs(f, x, 1)"),
        "0.3"
    );
    assert_eq!(
        one("calc = \"eval\"; [150.00000000000023; 1]"),
        "[150.0; 1]"
    );
}

#[test]
fn quantities_stay_exact_decimals() {
    assert_eq!(one("wd = 39.825 kN/m; value(wd*(6 m), kN)"), "238.95");
    assert_eq!(one("convert(1.35*(19.5 kN/m)*(2 m), kN)"), "52.65 kN");
}

#[test]
fn a_single_solution_can_be_indexed() {
    assert_eq!(one("solve(3*x - 7.5 == 0, x)(1)"), "2.5");
    assert_eq!(one("k = 5; k(1)"), "5");
}

#[test]
fn impulses_sift() {
    assert_eq!(one("x^2*dirac(x - 2)"), "4*dirac(x-2)");
    assert_eq!(
        one("d(heaviside(x - 2)*(x - 2)^2, x)"),
        "2*heaviside(x-2)*(x-2)"
    );
    assert_eq!(
        one("x^2*d(dirac(x - 2), x)"),
        "4*d(dirac, x-2)-4*dirac(x-2)"
    );
    assert_eq!(one("subs(d(dirac(x - 2), x), x, 5)"), "0");
}

#[test]
fn steps_stay_in_macaulay_form() {
    assert_eq!(
        one("heaviside(x - 2)*(x^2 - 4*x + 4)"),
        "heaviside(x-2)*(x-2)^2"
    );
    assert_eq!(
        one("heaviside(x - 2)*(x - 2)^3/6 - x"),
        "heaviside(x-2)*(x-2)^3/6-x"
    );
}

#[test]
fn step_functions_integrate() {
    assert_eq!(
        one("integrate(heaviside(x - 2)*(x - 2), x)"),
        "heaviside(x-2)*(x-2)^2/2"
    );
    assert_eq!(one("integrate(dirac(x - 2), x)"), "heaviside(x-2)");
    assert_eq!(
        one("integrate(5*dirac(x - 2) + 3*heaviside(x - 1)*(x - 1)^2, x)"),
        "5*heaviside(x-2)+heaviside(x-1)*(x-1)^3"
    );
    assert_eq!(one("integrate(3*d(dirac(x - 1), x), x)"), "3*dirac(x-1)");
    // a step that switches off
    assert_eq!(
        one("integrate(heaviside(2 - x)*x, x)"),
        "x^2/2-heaviside(x-2)*(x-2)^2/2-2*heaviside(x-2)*(x-2)"
    );
}

#[test]
fn beam_as_a_boundary_value_problem() {
    // simply supported, 6 long, unit load from x = 2 to the end
    assert_eq!(
        one(
            "dsolve(d(y, x, 4) == -heaviside(x - 2), y, x, [y(0) == 0, d(y, 0, 2) == 0, y(6) == 0, d(y, 6, 2) == 0])"
        ),
        "2*x^3/9-56*x/9-heaviside(x-2)*(x-2)^4/24"
    );
    assert_eq!(
        one("dsolve(d(y, x, 2) == -1, y, x, [y(0) == 0, y(L) == 0])"),
        "x*(L-x)/2"
    );
    assert!(one("dsolve(d(y, x, 2) == -1, y, x, [y(0) == 0])").starts_with("ERROR"));
}

#[test]
fn step_and_impulse_forcing() {
    assert_eq!(
        one("dsolve(d(y, t, 2) + 4*y == heaviside(t - 1), y, t)"),
        "C1*cos(2*t)+C2*sin(2*t)+heaviside(t-1)*(1/4-cos(2*(t-1))/4)"
    );
    assert_eq!(
        one("dsolve(d(y, t, 2) + 4*y == dirac(t - 1), y, t, 0, [0, 0])"),
        "sin(2*(t-1))*heaviside(t-1)/2"
    );
}

#[test]
fn generalized_eigenvalues() {
    assert_eq!(
        one("eig([400 -200; -200 200], [2 0; 0 1])"),
        "[200-100*sqrt(2), 100*(sqrt(2)+2)]"
    );
    assert_eq!(
        one("eig(eval([400 -200; -200 200]), eval([2 0; 0 1]))"),
        "[58.5786437627, 341.421356237]"
    );
    assert_eq!(
        one("eigvec(eval([400 -200; -200 200]), eval([2 0; 0 1]))"),
        "[0.5, 0.5; 0.707106781187, -0.707106781187]"
    );
}

#[test]
fn large_exact_matrices_get_numeric_eigenvalues() {
    // used to run out of memory on the exact characteristic polynomial
    let r = one("eig([1 2 3 4 5; 6 7 8 9 10; 1 0 0 2 1; 3 3 1 0 0; 0 1 0 1 9])");
    assert_eq!(
        r,
        "[-2.1564509149438402, -1.54539273680248, -0.537393931711666, 6.7388919307306265, 14.50034565272736]"
    );
}

#[test]
fn engineering_units() {
    assert_eq!(one("convert(1 ksi, MPa)"), "6.89475729316836 MPa");
    assert_eq!(one("convert(1 lbf, N)"), "4.4482216152605 N");
    assert_eq!(one("convert(5 kip, kN)"), "22.2411080763025 kN");
    assert_eq!(one("convert(2 t, kg)"), "2000 kg");
}

#[test]
fn results_in_one_simple_unit() {
    let beam = "w = 12 kN/m; L = 6 m; E = 210 GPa; I = 8000 cm^4;";
    assert_eq!(
        one(&format!("{beam} 5*w*L^4/(384*E*I)")),
        "12.0535714285714 mm"
    );
    assert_eq!(one(&format!("{beam} (w*L^2/8)*(0.15 m)/I")), "101.25 MPa");
    assert_eq!(one(&format!("{beam} w*L^2/8")), "54 kN*m");
    assert_eq!(one("3 kg*9.81 m/s^2"), "29.43 N");
}

#[test]
fn solve_with_units() {
    assert_eq!(one("solve(2 kN*x == 10 kN*m, x)"), "5 m");
    let beam = "L = 6 m; E = 210 GPa; I = 8000 cm^4;";
    assert_eq!(
        one(&format!("{beam} solve(P*L^3/(48*E*I) == 10 mm, P)")),
        "37.3333333333333 kN"
    );
}
