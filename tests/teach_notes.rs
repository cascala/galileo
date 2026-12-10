//! explain = "teach" for the everyday algebra, series and matrix commands:
//! every note must appear, name its method, and say nothing false. The notes are
//! built from the run's own numbers, so these tests check the numbers too.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

/// (last result, all notes joined) for code run with explain = "teach"
fn teach(code: &str) -> (String, String) {
    let mut s = Session::tidy();
    let mut last = String::new();
    let mut notes = vec![];
    for (r, _, ns) in s.run_notes(&format!("explain = \"teach\"\n{}", code)) {
        notes.extend(ns.into_iter().map(|n| n.plain));
        last = match r {
            Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    (last, notes.join("\n"))
}

fn has(note: &str, parts: &[&str], what: &str) {
    for p in parts {
        assert!(
            note.contains(p),
            "the {} note should mention {:?}:\n{}",
            what,
            p,
            note
        );
    }
}

#[test]
fn simplify_says_what_cancelled() {
    let (r, n) = teach("simplify((x^2 - 1)/(x - 1))");
    assert_eq!(r, "x+1");
    has(
        &n,
        &[
            "one fixed form",
            "(x-1)*(x+1)",
            "What the two share cancels",
            "x = 7/3",
        ],
        "simplify",
    );
}

#[test]
fn expand_shows_pascals_row() {
    let (r, n) = teach("expand((x + 1)^3)");
    assert_eq!(r, "x^3+3*x^2+3*x+1");
    has(&n, &["binomial theorem", "1, 3, 3, 1", "4 terms"], "expand");
}

#[test]
fn factor_names_the_roots_and_checks_back() {
    let (r, n) = teach("factor(x^4 - 1)");
    assert_eq!(r, "(x-1)*(x+1)*(x^2+1)");
    has(
        &n,
        &[
            "Rational roots",
            "x^2+1 (degree 2)",
            "expand((x-1)*(x+1)*(x^2+1)) is x^4-1",
        ],
        "factor",
    );
    // a shared factor is its own step
    let (_, n2) = teach("factor(6*x^2 + 6*x - 12)");
    has(
        &n2,
        &["1. Shared factor", "carries 6", "2. Rational roots"],
        "factor",
    );
}

#[test]
fn taylor_shows_the_derivatives_it_used() {
    let (r, n) = teach("taylor(exp(x), x, 0, 4)");
    assert_eq!(r, "x^4/24+x^3/6+x^2/2+x+1");
    has(&n, &["k!", "| 4 | exp(x) | 1 | 1/24 |"], "taylor");
}

#[test]
fn sum_names_its_method_and_checks_a_few_terms() {
    let (r, n) = teach("sum(k^2, k, 1, n)");
    assert_eq!(r, "n*(n+1)*(2*n+1)/6");
    // the telescoping term of this very run, not a description of the method
    has(
        &n,
        &[
            "Write g(k) = k*(k+1)*(2*k+1)/6",
            "g(k) \u{2212} g(k\u{2212}1) = k^2",
            "Faulhaber",
            "g(0) = 0",
            "1 + 4 + 9 + 16 + 25 = 55",
        ],
        "sum",
    );
    let (_, g) = teach("sum(k*2^k, k, 0, n)");
    has(
        &g,
        &[
            "Write g(k) = 2^(k+1)*(k-1)+2",
            "g(k) \u{2212} g(k\u{2212}1) = 2^k*k",
            "degree 1 times 2^k",
            "0 + 2 + 8 + 24 + 64 = 98",
        ],
        "sum",
    );
    let (_, fa) = teach("sum(k*factorial(k), k, 1, n)");
    has(
        &fa,
        &[
            "Write g(k) = factorial(k+1)-1",
            "g(k) \u{2212} g(k\u{2212}1) = k*factorial(k)",
        ],
        "sum",
    );
    let (_, t) = teach("sum(1/(k*(k+1)), k, 1, n)");
    has(
        &t,
        &["Write g(k) = k/(k+1)", "the total is g(n) = n/(n+1)"],
        "sum",
    );
}

#[test]
fn a_sum_of_numbers_shows_its_terms() {
    let (r, n) = teach("sum(k^3, k, 1, 10)");
    assert_eq!(r, "3025");
    has(
        &n,
        &[
            "Both limits are numbers",
            "1 + 8 + 27 + 64 + 125 + ... = 3025",
            "the last one, at k = 10, is 1000",
        ],
        "sum",
    );
    // a short one is written out whole
    let (_, p) = teach("prod(k, k, 1, 6)");
    has(&p, &["1 * 2 * 3 * 4 * 5 * 6 = 720"], "prod");
}

#[test]
fn shifted_numeric_powers_and_factorials_meet_their_neighbours() {
    // what the telescoping note needs from simplify, and useful on its own
    for (code, want) in [
        ("simplify(2^(k+1) - 2*2^k)", "0"),
        ("simplify(factorial(k+1) - (k+1)*factorial(k))", "0"),
        ("simplify((1/2)^k - 2^(-k))", "0"),
        ("simplify(3^(n+2)/9)", "3^n"),
        ("simplify(factorial(n+1)/factorial(n))", "n+1"),
        // the display of an ordinary expression does not change
        ("2^(k+1)", "2^(k+1)"),
        ("factorial(k+1)", "factorial(k+1)"),
        ("(1/2)^k", "(1/2)^k"),
    ] {
        let (r, _) = teach(code);
        assert_eq!(r, want, "{}", code);
    }
}

#[test]
fn dsolve_checks_the_answer_in_the_equation() {
    let (r, n) = teach("dsolve(d(y, t, 2) + 4*y == 0, y, t)");
    assert_eq!(r, "C1*cos(2*t)+C2*sin(2*t)");
    has(
        &n,
        &[
            "order 2, so 2 conditions",
            "characteristic equation",
            "e^(r·t)",
            "leaves 0 on every side",
        ],
        "dsolve",
    );
}

#[test]
fn det_walks_the_cofactors() {
    let (r, n) = teach("det([1 2 3; 4 5 7; 2 0 1])");
    assert_eq!(r, "-5");
    has(
        &n,
        &["3 × 3 by the first row", "1·5 − 2·(-10) + 3·(-10) = -5"],
        "det",
    );
    let (r2, n2) = teach("det([1 2; 3 4])");
    assert_eq!(r2, "-2");
    has(&n2, &["ad − bc", "1·4 − 2·3 = -2"], "det");
}

#[test]
fn inv_gives_the_rule_and_the_identity_check() {
    let (r, n) = teach("inv([1 2; 3 4])");
    assert_eq!(r, "[ -2, 1; 3/2, -1/2]");
    has(
        &n,
        &["det(A) = -2", "2 × 2 rule", "[1 0; 0 1], the identity"],
        "inv",
    );
}

#[test]
fn rref_counts_the_pivots() {
    let (r, n) = teach("rref([1 2 3; 2 4 6])");
    assert_eq!(r, "[1, 2, 3; 0, 0, 0]");
    has(
        &n,
        &[
            "1 of the 3 columns carries a leading 1",
            "2 columns that are left",
        ],
        "rref",
    );
}

#[test]
fn eig_shows_the_characteristic_polynomial_and_checks_trace_and_det() {
    let (r, n) = teach("eig([2 1; 1 2])");
    assert_eq!(r, "[1, 3]");
    has(
        &n,
        &["det(A − λ·I) = λ^2-4*λ+3", "1 + 3 = 4", "determinant, 3"],
        "eig",
    );
}

#[test]
fn teach_notes_do_not_break_anything() {
    // every note runs on awkward input too: no panic, no error, same answers
    for code in [
        "simplify(x)",
        "expand(x)",
        "factor(x)",
        "factor(x^2 + y^2)",
        "taylor(sin(x)/x, x, 0, 6)",
        "sum(1/(k*(k+1)), k, 1, n)",
        "sum(1/k^2, k, 1, inf)",
        "dsolve(d(y, x) == x*y, y, x)",
        "det([5 1; 1 5])",
        "det([1 2 3 4; 5 6 7 8; 9 1 2 3; 4 5 6 8])",
        "inv([1 2 3; 0 1 4; 5 6 0])",
        "rref([0 0; 0 0])",
        "eig([2 0; 0 2])",
        "eig([0 1; -1 0])",
    ] {
        let (r, _) = teach(code);
        assert!(!r.starts_with("ERROR"), "{} gave {}", code, r);
        // the answer must not depend on the explanations
        let mut plain = Session::tidy();
        let mut want = String::new();
        for (res, _, _) in plain.run_notes(code) {
            want = match res {
                Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
                Ok(o) => format!("{:?}", o),
                Err(e) => format!("ERROR {}", e),
            };
        }
        assert_eq!(r, want, "{} answers differently in teach mode", code);
    }
}
