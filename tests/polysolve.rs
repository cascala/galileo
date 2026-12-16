//! Polynomial systems through Gröbner bases: complete solution lists, complex solutions,
//! proofs of no solution, and lex bases by FGLM.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn run(code: &str) -> (String, String) {
    let mut s = Session::tidy();
    let mut last = String::new();
    let mut notes = vec![];
    for (r, _, ns) in s.run_notes(code) {
        notes.extend(ns.into_iter().map(|n| n.plain));
        last = match r {
            Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    (last, notes.join(" "))
}

fn one(code: &str) -> String {
    run(code).0
}

/// the number of rows of the last result
fn rows(code: &str) -> usize {
    one(&format!("{code}; size(ans)(1)")).parse().unwrap()
}

#[test]
fn complete_lists_with_complex_solutions() {
    assert_eq!(
        one("solve([x^2 + y^2 == 1, x == 2], [x, y])"),
        "[2, -sqrt(3)*i; 2, sqrt(3)*i]"
    );
    let (v, note) = run("solve([x^2 + y^2 == 1, y == x], [x, y])");
    assert_eq!(v, "[-sqrt(2)/2, -sqrt(2)/2; sqrt(2)/2, sqrt(2)/2]");
    assert!(
        note.contains("exactly 2, so the list is complete"),
        "{note}"
    );
    // cyclic 3: the cube roots of unity, in every order
    assert_eq!(
        rows("solve([x + y + z, x*y + y*z + z*x, x*y*z - 1], [x, y, z])"),
        6
    );
    // Bezout-many solutions of dense systems, most of them complex
    assert_eq!(
        rows("solve([x^3 - 3*x*y^2 + y - 1, 3*x^2*y - y^3 + x - 2], [x, y])"),
        9
    );
    assert_eq!(
        rows("solve([x^3 + y^2 - z - 1, y^3 + z^2 - x - 2, z^3 + x^2 - y - 3], [x, y, z])"),
        27
    );
}

#[test]
fn systems_elimination_could_not_finish() {
    let katsura4 = "[x0 + 2*x1 + 2*x2 + 2*x3 + 2*x4 - 1, x0^2 + 2*x1^2 + 2*x2^2 + 2*x3^2 + 2*x4^2 - x0, 2*x0*x1 + 2*x1*x2 + 2*x2*x3 + 2*x3*x4 - x1, x1^2 + 2*x0*x2 + 2*x1*x3 + 2*x2*x4 - x2, 2*x1*x2 + 2*x0*x3 + 2*x1*x4 - x3]";
    let vars = "[x0, x1, x2, x3, x4]";
    assert_eq!(rows(&format!("solve({katsura4}, {vars})")), 16);
    let real = format!(
        "assume(x0, real); assume(x1, real); assume(x2, real); assume(x3, real); assume(x4, real); solve({katsura4}, {vars})"
    );
    assert_eq!(rows(&real), 12);
    let cyclic5 = "[a + b + c + d + f, a*b + b*c + c*d + d*f + f*a, a*b*c + b*c*d + c*d*f + d*f*a + f*a*b, a*b*c*d + b*c*d*f + c*d*f*a + d*f*a*b + f*a*b*c, a*b*c*d*f - 1]";
    assert_eq!(rows(&format!("solve({cyclic5}, [a, b, c, d, f])")), 70);
}

#[test]
fn real_solutions_only_when_assumed_real() {
    let (v, note) =
        run("assume(x, real); assume(y, real); solve([x^2 + y^2 == 2, x*y == 1 + x], [x, y])");
    assert!(
        v.starts_with("[ -1.38647091396835") || v.starts_with("[-1.38647091396835"),
        "{v}"
    );
    assert!(note.contains("4 solutions in all"), "{note}");
    assert!(
        one("assume(x, real); assume(y, real); solve([x^2 + y^2 == 1, x == 2], [x, y])")
            .contains("no real solution (the system has 2 complex solutions")
    );
}

#[test]
fn contradictions_are_proved() {
    assert!(
        one("solve([x*y == 1, x^2 - y^2 == 1, x + y == 3], [x, y])")
            .contains("Gröbner basis is [1]")
    );
}

#[test]
fn repeated_solutions_are_counted() {
    let (v, note) = run("solve([(x - 1)^2 + (y - 1)^2, x - y], [x, y])");
    assert_eq!(v, "[1, 1]");
    assert!(note.contains("2 counted with multiplicity"), "{note}");
}

#[test]
fn lex_bases_by_fglm() {
    assert_eq!(
        one(
            "size(groebner([x0 + 2*x1 + 2*x2 + 2*x3 + 2*x4 - 1, x0^2 + 2*x1^2 + 2*x2^2 + 2*x3^2 + 2*x4^2 - x0, 2*x0*x1 + 2*x1*x2 + 2*x2*x3 + 2*x3*x4 - x1, x1^2 + 2*x0*x2 + 2*x1*x3 + 2*x2*x4 - x2, 2*x1*x2 + 2*x0*x3 + 2*x1*x4 - x3], [x0, x1, x2, x3, x4]))"
        ),
        "[1, 5]"
    );
}
