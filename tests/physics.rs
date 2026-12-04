//! Fixes found while writing the physics lessons (thermodynamics, electromagnetism,
//! quantum mechanics, special relativity).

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

fn check(cases: &[(&str, &str)]) {
    for (code, want) in cases {
        assert_eq!(one(code), *want, "{}", code);
    }
}

#[test]
fn time_from_energy_over_power() {
    check(&[
        ("Q = 167440 J; Q/(2000 W)", "83.72 s"),
        ("2 C/(1 mA)", "2000 s"),
        ("t = 3 h*2 km/km", "6 h"),
    ]);
}

#[test]
fn tera_and_femto_prefixes() {
    check(&[
        ("convert(1 THz, Hz)", "1000000000000 Hz"),
        ("convert(2 fm, m)", "2e-15 m"),
        ("convert(1 TeV, GeV)", "1000 GeV"),
        ("x = 3 ft; convert(x, inch)", "36 inch"),
    ]);
}

#[test]
fn logs_and_powers_of_positive_symbols() {
    check(&[
        ("assume(V1 > 0); integrate(n*R*T/V, V, V1, 2*V1)", "R*T*n*log(2)"),
        ("assume(V > 0); log(V^3)", "3*log(V)"),
        ("log(a*b) - log(b)", "log(a*b)-log(b)"),
        ("log(2*pi)", "log(2*pi)"),
        (
            "assume(m > 0); assume(T > 0); assume(k > 0); \
             f = 4*pi*(m/(2*pi*k*T))^(3/2)*v^2*exp(-m*v^2/(2*k*T)); \
             simplify(integrate(f, v, 0, inf))",
            "1",
        ),
        (
            "assume(m > 0); assume(T > 0); assume(k > 0); \
             f = 4*pi*(m/(2*pi*k*T))^(3/2)*v^2*exp(-m*v^2/(2*k*T)); \
             g = integrate(m*v^2/2*f, v, 0, inf); simplify(g)",
            "3*T*k/2",
        ),
    ]);
}

#[test]
fn spins_as_a_picture() {
    let out = one("seed(1); r = ising(8, 1.5, 20); xs = 1:8; pdeplot({x: xs, y: xs, u: r.spins}, \"map\")");
    assert!(!out.starts_with("ERROR"), "{}", out);
}

#[test]
fn integrals_with_positive_symbols() {
    check(&[
        ("assume(a > 0); integrate(1/(u^2 + a^2)^(3/2), u)", "u/(a^2*sqrt(a^2+u^2))"),
        ("assume(y > 0); assume(L > 0); integrate(y/(u^2 + y^2)^(3/2), u, -L, L)", "2*L/(y*sqrt(L^2+y^2))"),
        ("integrate(1/(u^2 + 4)^(3/2), u)", "u/(4*sqrt(u^2+4))"),
    ]);
}
