//! Chemistry: the engine fixes found while writing the reaction rates and
//! equilibrium lessons (molar concentrations, rate laws, reaction networks).
//! Each test is a case that once failed or gave an unreadable answer.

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
fn molar_is_a_unit() {
    assert_eq!(one("convert(0.1 M, mol/L)"), "0.1 mol/L");
    assert_eq!(one("convert(250 uM, mM)"), "0.25 mM");
    assert_eq!(one("convert(0.02 mol/L, mM)"), "20.0 mM");
}

#[test]
fn concentration_times_volume_is_an_amount() {
    assert_eq!(one("c = 0.1 M; c*(25 mL)"), "2.5 mmol");
    assert_eq!(one("(0.5 M)*(2 L)"), "1 mol");
}

#[test]
fn rate_constant_times_concentration_is_a_rate() {
    assert_eq!(one("k = 0.5 L/(mol*s); k*(0.1 M)"), "0.05 s^-1");
    assert_eq!(one("k = 3 L/(mol*min); k*(0.1 M)"), "0.3 min^-1");
    assert_eq!(
        one("k = 0.2 L/(mol*s); c0 = 0.05 mol/L; 1/(k*c0)"),
        "100.0 s"
    );
    // a second-order rate: k [A]^2 in M/s
    assert_eq!(one("k = 0.5 L/(mol*s); (0.1 M)^2*k"), "0.005 M/s");
}

#[test]
fn solve_gives_volumes_and_concentrations_in_lab_units() {
    // used to be 0.0000375 m^3
    assert_eq!(one("solve((2.00 M)*V == (0.150 M)*(500 mL), V)"), "37.5 mL");
    assert_eq!(one("solve(x*(2 L) == 0.3 mol, x)"), "150.0 mM");
}

#[test]
fn eval_gives_digits_for_quantities() {
    // used to stay (25/974) mol
    assert_eq!(
        one("calc = \"eval\"; (1.5 g)/(58.44 g/mol)"),
        "0.02566735112936345 mol"
    );
    // a terminating decimal stays exact
    assert_eq!(one("calc = \"eval\"; (39 kN)/2"), "19.5 kN");
}

#[test]
fn second_order_rate_law_is_explicit() {
    // the check of the start value used to fail on the symbols k and A0, leaving 1/(A k) == ...
    assert_eq!(
        one("dsolve(d(A, t) == -k*A^2, A, t, 0, A0)"),
        "A0/(A0*k*t+1)"
    );
}

#[test]
fn consecutive_reactions_solve_exactly() {
    // A -> B -> C with symbolic rate constants: the eigenvalues of a triangular
    // matrix are its diagonal (they used to hide in sqrt((k1 - k2)^2))
    let r = one("dsolve([d(A, t) == -k1*A, d(B, t) == k1*A - k2*B], [A, B], t, 0, [A0, 0])");
    assert!(r.starts_with("[exp(-k1*t)*A0, "), "{}", r);
    let b = one(
        "s = dsolve([d(A, t) == -k1*A, d(B, t) == k1*A - k2*B], [A, B], t, 0, [A0, 0]); simplify(subs(subs(subs(subs(s(2), k1, 1), k2, 2), A0, 1), t, 1) - (exp(-1) - exp(-2)))",
    );
    assert_eq!(b, "0");
    // A <-> B
    let r = one(
        "s = dsolve([d(A, t) == -kf*A + kr*B, d(B, t) == kf*A - kr*B], [A, B], t, 0, [A0, 0]); eval(subs(subs(subs(subs(s(2) - A0*kf*(1 - exp(-(kf + kr)*t))/(kf + kr), kf, 2), kr, 3), A0, 1), t, 1/2))",
    );
    assert_eq!(r, "0.0");
}

#[test]
fn two_exponentials_solve_by_logarithms() {
    // the time the intermediate of A -> B -> C peaks: k1 e^(-k1 t) = k2 e^(-k2 t)
    assert_eq!(one("solve(2*exp(-x) - 3*exp(-2*x) == 0, x)"), "log(3/2)");
    let r = one(
        "s = dsolve([d(A, t) == -k1*A, d(B, t) == k1*A - k2*B], [A, B], t, 0, [A0, 0]); tm = solve(d(s(2), t) == 0, t); eval(subs(subs(tm, k1, 2), k2, 1))",
    );
    assert_eq!(r, "0.6931471805599453");
}

#[test]
fn tiny_coefficients_are_kept() {
    // the pH of water: h^2 = Kw used to give h = 0
    assert_eq!(
        one("calc = \"eval\"; solve(h^2 == 1.0e-14, h)"),
        "[-1e-7, 1e-7]"
    );
    // 1e-8 M HCl with water's own ions: the double root 5e-9 was wrong
    let r = one("calc = \"eval\"; r = solve(h^2 - 1.0e-8*h - 1.0e-14 == 0, h); -log10(r(2))");
    assert!(r.starts_with("6.97"), "{}", r);
}
