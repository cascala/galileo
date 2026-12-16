//! Problems an assistant met while driving Galileo through MCP on the Schwarzschild and
//! Kerr black holes (2026-12-06): wrong "no real solution" answers, a solve that needed
//! a denominator cleared by hand, an exact solve that ran for minutes, and plot calls
//! whose result was silently dropped.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

/// the last result, or its error, on one line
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
    last.split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
        .replace("[ ", "[")
}

/// every note of the run, joined
fn notes(code: &str) -> String {
    let mut s = Session::new();
    s.run_notes(code)
        .into_iter()
        .flat_map(|(_, _, n)| n)
        .map(|n| n.plain)
        .collect::<Vec<_>>()
        .join("\n")
}

const SCHWARZSCHILD: &str = "V = (1 - 2*M/r)*(1 + L^2/r^2)\n";

#[test]
fn schwarzschild_isco_with_symbolic_mass() {
    // was "solve: no real solution": the check of each solution evaluated it as a number,
    // and r = 6*M has no numeric value while M is a letter
    let isco = format!("{SCHWARZSCHILD}solve([d(V, r) == 0, d(V, r, 2) == 0], [r, L])");
    assert_eq!(one(&isco), "[6*M, -2*sqrt(3)*M; 6*M, 2*sqrt(3)*M]");
    let swapped = format!("{SCHWARZSCHILD}solve([d(V, r) == 0, d(V, r, 2) == 0], [L, r])");
    assert_eq!(one(&swapped), "[2*sqrt(3)*M, 6*M; -2*sqrt(3)*M, 6*M]");
    // a letter in the answer is a parameter, not a free unknown
    assert!(!notes(&isco).contains("whole family"));
    assert_eq!(
        one("solve([x^2 + y^2 == R^2, x == y], [x, y])"),
        "[-sqrt(2)*R/2, -sqrt(2)*R/2; sqrt(2)*R/2, sqrt(2)*R/2]"
    );
}

#[test]
fn system_solutions_where_an_equation_is_undefined_are_dropped() {
    // with M = 1 the cleared system also has r = 0, where V and its derivatives are undefined
    let isco = format!("M = 1\n{SCHWARZSCHILD}solve([d(V, r) == 0, d(V, r, 2) == 0], [r, L])");
    assert_eq!(one(&isco), "[6, -2*sqrt(3); 6, 2*sqrt(3)]");
    assert!(one("solve([x^2/x == 0, y == 1], [x, y])").starts_with("ERROR solve: no solution"));
    assert_eq!(one("solve([x*y == 1, x == y], [x, y])"), "[-1, -1; 1, 1]");
}

#[test]
fn circular_orbit_system_with_a_letter_left() {
    // was "no real solution": long root formulas in r were turned into their numeric
    // value, NaN while r is a letter. Now an elimination too large to finish stops
    // quickly and points to the numeric solver instead of running for minutes (r is a
    // parameter here, so no Gröbner basis over the rationals applies).
    let kerr = "a = 9/10\nDelta = r^2 - 2*r + a^2\nR = (E*(r^2 + a^2) - a*L)^2 - Delta*(r^2 + (L - a*E)^2)\n";
    let circular = one(&format!("{kerr}solve([R == 0, d(R, r) == 0], [E, L])"));
    assert!(
        circular.contains("can't solve this system exactly") && circular.contains("fsolve"),
        "{circular}"
    );
    // three equations in r, E, L with rational coefficients: a Gröbner basis gives every
    // solution, the prograde ISCO r = 2.3209 (the one fsolve finds below) among them
    let isco = one(&format!(
        "{kerr}solve([R == 0, d(R, r) == 0, d(R, r, 2) == 0], [r, E, L])"
    ));
    assert!(isco.contains("2.32088304176"), "{isco}");
    let numeric = one(&format!(
        "{kerr}fsolve([R == 0, d(R, r) == 0, d(R, r, 2) == 0], [r, E, L], [2.3 0.8 2])"
    ));
    assert!(numeric.starts_with("[2.32088304176"), "{numeric}");
}

#[test]
fn ergosphere_without_clearing_the_denominator_by_hand() {
    // was "not a polynomial in r": a minus sign in front of the sum hid its fraction
    let g = "g = metric([t r theta phi], -(1 - 2*M*r/(r^2 + a^2*cos(theta)^2))*dt^2 + (r^2 + a^2*cos(theta)^2)/(r^2 - 2*M*r + a^2)*dr^2 + (r^2 + a^2*cos(theta)^2)*dtheta^2 + (r^2 + a^2)*sin(theta)^2*dphi^2)\n";
    assert_eq!(
        one(&format!("{g}solve(g[0,0] == 0, r)")),
        "[M+sqrt(M^2-a^2*cos(theta)^2), M-sqrt(M^2-a^2*cos(theta)^2)]"
    );
    assert_eq!(one("solve(-(1 - 2*r/(r^2 + 1)) == 0, r)"), "1");
    // square factors come out of the root: the horizons read M -+ sqrt(M^2 - a^2)
    assert_eq!(
        one("solve(r^2 - 2*M*r + a^2 == 0, r)"),
        "[M-sqrt(M^2-a^2), M+sqrt(M^2-a^2)]"
    );
}

#[test]
fn a_plot_label_call_that_is_not_kept_says_so() {
    // the titled copy is dropped and p, shown again, has no title
    let n = notes("p = plot(sin(x), x, 0, 1);\ntitle(p, \"A sine\")\np");
    assert!(n.contains("p = title(p, ...)"), "{n}");
    let n = notes("p = plot(sin(x), x, 0, 1);\nlegend(p, \"sine\");");
    assert!(n.contains("p = legend(p, ...)"), "{n}");
    // kept, or shown as the result: nothing to say
    let n = notes("p = plot(sin(x), x, 0, 1);\np = title(p, \"A sine\");\np");
    assert!(!n.contains("leaves p unchanged"), "{n}");
    let n = notes("p = plot(sin(x), x, 0, 1);\nwindow(p, 0, 1, -1, 1)");
    assert!(!n.contains("leaves p unchanged"), "{n}");
}

#[test]
fn a_plot_flattened_by_an_old_value_says_so() {
    // r was worked out while s = 0.9, so it no longer depends on s
    let n = notes("s = 0.9;\nr = 1 + sqrt(1 - s^2);\nplot(r, s, 0, 1)");
    assert!(
        n.contains("r does not change with s") && n.contains("clear(s)"),
        "{n}"
    );
    // the plot variable shadows the value when the expression is typed in the call
    let n = notes("s = 0.9;\nplot(1 + sqrt(1 - s^2), s, 0, 1)");
    assert!(!n.contains("does not change"), "{n}");
}
