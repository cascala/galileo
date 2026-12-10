//! Four leftovers from earlier work: ranges and relations in assume, floor of a
//! many-digit decimal, the length of a vector with complex entries, and the
//! three ways a repeated root is reported.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn run(code: &str) -> String {
    let mut s = Session::tidy();
    let mut last = String::new();
    for (r, _, _) in s.run_notes(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

// ---------- ranges: assume(0 < u, u < 1) ----------

#[test]
fn a_range_decides_the_sign_of_a_whole_expression() {
    // 1 - u^2 and 1 - u*v are positive, so they come out of a square root
    assert_eq!(
        run("assume(0 < u, u < 1, 0 < v, v < 1);\nsimplify(sqrt((1 - u^2)^2))"),
        "1-u^2"
    );
    assert_eq!(
        run("assume(0 < u, u < 1, 0 < v, v < 1);\nsimplify(sqrt((1 - u*v)^2))"),
        "1-u*v"
    );
    // without the upper end the sign of 1 - u^2 is unknown, so abs stays
    assert_eq!(
        run("assume(u > 0);\nsimplify(sqrt((1 - u^2)^2))"),
        "abs(1-u^2)"
    );
}

#[test]
fn a_root_splits_over_positive_factors_in_different_symbols() {
    let r = run("assume(0 < u, u < 1, 0 < v, v < 1);\nsqrt((1 - u^2)*(1 - v^2))");
    assert_eq!(r, "sqrt(1-u^2)*sqrt(1-v^2)");
    // a root in one symbol stays whole
    assert_eq!(run("assume(0 < u, u < 1);\nsqrt(1 - u^2)"), "sqrt(1-u^2)");
}

#[test]
fn velocity_addition_needs_no_squares() {
    // gamma of the relativistic difference, directly: (1 - u*v)*gm(u)*gm(v)
    let code = "assume(0 < u, u < 1, 0 < v, v < 1);\n\
                gm(x) := 1/sqrt(1 - x^2);\n\
                w = (u - v)/(1 - u*v);\n\
                gw = gm(u)*gm(v)*(1 - u*v);\n\
                simplify(gm(w) - gw)";
    assert_eq!(run(code), "0");
}

#[test]
fn a_range_is_listed_as_one_line() {
    assert_eq!(run("assume(0 < u, u < 1);\nassumptions()"), "0 < u < 1");
    assert_eq!(run("assume(u <= 2);\nassumptions()"), "u <= 2");
    // the tighter of two bounds wins
    assert_eq!(run("assume(u < 5, u < 1);\nassumptions()"), "u < 1");
}

#[test]
fn a_bound_against_another_symbol_is_kept_as_a_relation() {
    assert_eq!(
        run("assume(c > 0, v < c);\nsimplify(sqrt((c - v)^2))"),
        "c-v"
    );
    assert_eq!(
        run("assume(c > 0, v < c);\nassumptions()"),
        "c > 0, c-v > 0"
    );
    // and it goes away with forget
    assert_eq!(
        run("assume(c > 0, v < c);\nforget(v);\nsimplify(sqrt((c - v)^2))"),
        "sqrt((c-v)^2)"
    );
}

#[test]
fn ranges_do_not_make_a_false_claim() {
    // u could be either side of 1/2, so the sign stays open and abs stays
    assert_eq!(
        run("assume(0 < u, u < 1);\nsimplify(sqrt((1/2 - u)^2))"),
        "abs((1-2*u)/2)"
    );
    // u - 2 is negative, so its square root takes the other sign
    assert_eq!(
        run("assume(0 < u, u < 1);\nsimplify(sqrt((u - 2)^2))"),
        "2-u"
    );
}

// ---------- floor of a many-digit decimal ----------

#[test]
fn floor_keeps_every_digit_of_a_long_decimal() {
    // the first 21 digits of pi, which a 64-bit float cannot hold
    assert_eq!(run("floor(eval(pi, 60)*10^20)"), "314159265358979323846");
    assert_eq!(run("ceil(eval(e, 40)*10^20)"), "271828182845904523537");
    assert_eq!(run("round(eval(pi, 60)*10^20)"), "314159265358979323846");
    // exact numbers and ordinary floats are unchanged
    assert_eq!(run("floor(7/2)"), "3");
    assert_eq!(run("floor(2.7)"), "2");
}

// ---------- the length of a vector that may be complex ----------

#[test]
fn a_vector_length_squares_through_abs() {
    assert_eq!(run("norm([a b])"), "sqrt(abs(a)^2+abs(b)^2)");
    assert_eq!(
        run("assume(a, real);\nassume(b, real);\nnorm([a b])"),
        "sqrt(a^2+b^2)"
    );
    // numbers, real and complex, are unchanged
    assert_eq!(run("norm([3 4])"), "5");
    assert_eq!(run("norm([3+4*i, 0])"), "5");
    assert_eq!(run("norm([1 1])"), "sqrt(2)");
}

// ---------- a repeated root: solve, polyroots, eig ----------

#[test]
fn a_repeated_root_is_reported_three_ways() {
    // solve gives the set of solutions, so once
    assert_eq!(run("solve(s^2 + 12*s + 36 == 0, s)"), "-6");
    // polyroots lists it as often as it repeats
    assert_eq!(run("polyroots([1 12 36])"), "[-6.0, -6.0]");
    // and so does eig
    assert_eq!(run("eig([2 0; 0 2])"), "[2, 2]");
}

#[test]
fn solve_says_how_often_a_root_repeats() {
    let mut s = Session::tidy();
    let text: String = s
        .run_notes("solve(x^3 - 3*x + 2 == 0, x)")
        .into_iter()
        .flat_map(|(_, _, notes)| notes.into_iter().map(|n| n.plain))
        .collect::<Vec<_>>()
        .join(" ");
    assert!(
        text.contains("twice"),
        "the note should say a root repeats: {}",
        text
    );
}
