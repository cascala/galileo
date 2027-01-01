//! Polynomials of high degree and of many terms: degree and coeff past the dense limit of
//! 200, error messages that stay short when the expression in them is long, and sums of
//! 100,000 terms compared, added and simplified in about the time it takes to build them.
//! The large case throughout is the cyclotomic polynomial of 17*23*449 = 175559: degree
//! 157696, 86109 terms.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;
use std::time::{Duration, Instant};

fn last(s: &mut Session, code: &str) -> String {
    let mut out = String::new();
    for (r, _, _) in s.run_notes(code) {
        out = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    out
}

fn run(code: &str) -> String {
    last(&mut Session::tidy(), code)
}

/// The tests build with little optimization and may share the machine: the limits are
/// far above what a linear pass takes, and far below what the quadratic ones took.
fn within(limit: u64, what: &str, t: Instant) {
    assert!(
        t.elapsed() < Duration::from_secs(limit),
        "{what} took {:?}",
        t.elapsed()
    );
}

// ---------- degree and coeff at any degree ----------

#[test]
fn degree_up_to_200_is_as_before() {
    assert_eq!(run("degree(x^100 + 1, x)"), "100");
    assert_eq!(run("degree(x^200 + 1, x)"), "200");
    assert_eq!(run("degree(cyclotomic(105), x)"), "48");
    assert_eq!(run("degree(a*x^3 + b, x)"), "3");
    assert_eq!(run("degree((a - a)*x^3 + x, x)"), "1");
    assert_eq!(run("degree(0, x)"), "0");
    assert_eq!(run("degree(7, x)"), "0");
}

#[test]
fn coeff_of_small_polynomials_is_as_before() {
    assert_eq!(run("coeff((x+1)^3, x, 2)"), "3");
    assert_eq!(run("coeff(3*cos(phi) + 2, cos(phi), 1)"), "3");
    assert_eq!(run("coeff(a*x^2 + b*x^2 + x, x, 2)"), "a+b");
    assert_eq!(run("coeff(x^3 + x, x, 2)"), "0");
    assert_eq!(run("coeff(x^3 + x, x, 9)"), "0");
}

#[test]
fn degree_past_200() {
    assert_eq!(run("degree(x^201 + 1, x)"), "201");
    assert_eq!(run("degree(x^256 + 1, x)"), "256");
    assert_eq!(run("degree(x^500 + 1, x)"), "500");
    assert_eq!(run("degree(x^1024 + 1, x)"), "1024");
    assert_eq!(run("degree(x^200000 + x + 1, x)"), "200000");
    assert_eq!(run("degree(cyclotomic(1009), x)"), "1008");
    assert_eq!(run("degree(cyclotomic(17*23*5), x)"), "1408");
}

#[test]
fn coeff_past_200() {
    assert_eq!(run("coeff(x^256 + 1, x, 256)"), "1");
    assert_eq!(run("coeff(x^256 + 1, x, 0)"), "1");
    assert_eq!(run("coeff(x^256 + 1, x, 255)"), "0");
    assert_eq!(run("coeff(3*x^300*y + 5*x^300 + 1, x, 300)"), "3*y+5");
    assert_eq!(run("coeff(cyclotomic(1009), x, 1008)"), "1");
    assert_eq!(run("coeff(cyclotomic(1009), x, 500)"), "1");
    assert_eq!(run("coeff(cyclotomic(1009), x, 1009)"), "0");
    // a polynomial in a subexpression
    assert_eq!(run("coeff(cos(phi)^300 + 2*cos(phi), cos(phi), 300)"), "1");
}

#[test]
fn a_sparse_polynomial_takes_no_room_for_the_powers_between() {
    // a list of coefficients by power would not fit in memory here
    let t = Instant::now();
    assert_eq!(run("degree(x^200000000000 + x + 1, x)"), "200000000000");
    assert_eq!(run("coeff(4*x^200000000000 + x + 1, x, 200000000000)"), "4");
    assert_eq!(run("coeff(4*x^200000000000 + x + 1, x, 100000000000)"), "0");
    within(5, "degree and coeff of a sparse polynomial", t);
}

#[test]
fn degree_and_coeff_of_phi_17_23_449() {
    let mut s = Session::tidy();
    last(&mut s, "p = cyclotomic(17*23*449);");
    let t = Instant::now();
    assert_eq!(last(&mut s, "degree(p, x)"), "157696");
    assert_eq!(last(&mut s, "coeff(p, x, 157696)"), "1");
    assert_eq!(last(&mut s, "coeff(p, x, 0)"), "1");
    assert_eq!(last(&mut s, "coeff(p, x, 157697)"), "0");
    // four passes over 86109 terms
    within(20, "degree and three coefficients of 86109 terms", t);
    // the terms agree with the dense list of coefficients
    assert_eq!(
        last(
            &mut s,
            "v = polycoeffs(p, x); [coeff(p, x, 157695) == v(2), coeff(p, x, 78848) == v(157696 - 78848 + 1)]"
        ),
        "[true, true]"
    );
}

#[test]
fn powers_that_expand_leaves_alone_are_multiplied_out() {
    // expand multiplies a power out up to the 64th; these said "not a polynomial"
    assert_eq!(run("degree((x+1)^64, x)"), "64");
    assert_eq!(run("degree((x+1)^65, x)"), "65");
    assert_eq!(run("degree((x^2+1)^65*(x+1), x)"), "131");
    assert_eq!(run("degree((x^2+1)^65*(x+1) - x^131, x)"), "130");
    assert_eq!(run("coeff((x+1)^1000, x, 2)"), "499500");
    assert_eq!(run("coeff((x+a)^70, x, 68)"), "2415*a^2");
}

#[test]
fn what_is_not_a_polynomial_still_says_so() {
    assert_eq!(
        run("degree(sin(x), x)"),
        "ERROR degree: sin(x) is not a polynomial in x"
    );
    assert_eq!(
        run("degree(x^256 + sin(x), x)"),
        "ERROR degree: x^256+sin(x) is not a polynomial in x"
    );
    assert_eq!(
        run("degree(1/x, x)"),
        "ERROR degree: 1/x is not a polynomial in x"
    );
    assert_eq!(
        run("degree(x^n, x)"),
        "ERROR degree: x^n is not a polynomial in x"
    );
    assert_eq!(
        run("coeff(sqrt(x), x, 1)"),
        "ERROR coeff: sqrt(x) is not a polynomial in x"
    );
    assert_eq!(
        run("coeff(sin(cos(phi)), cos(phi), 1)"),
        "ERROR coeff: sin(cos(phi)) is not a polynomial in cos(phi)"
    );
}

// ---------- a size limit is called a size limit ----------

#[test]
fn a_power_too_long_to_multiply_out_is_a_size_limit() {
    let e = run("degree((x+1)^3000000, x)");
    assert!(e.starts_with("ERROR degree: size limit:"), "{e}");
    assert!(!e.contains("is not a polynomial"), "{e}");
}

#[test]
fn commands_with_a_degree_limit_name_the_limit() {
    // these work on a dense list of coefficients, up to degree 200
    for code in [
        "gcd(x^300 - 1, x^200 - 1)",
        "polydiv(x^300 - a, x - 1, x)",
        "solve(x^300 - 1, x, 7)",
        "solve(x^202 - x^201 == 0, x)",
        "galois(x^201 + x + 1, x)",
        "partfrac(1/(x^201 - x^200), x)",
        "rootsum(x^201 + x + 1, x, x^2)",
        "quotientring(x^201 + 1, x)",
    ] {
        let e = run(code);
        assert!(e.starts_with("ERROR"), "{code}: {e}");
        assert!(e.contains("size limit"), "{code}: {e}");
        assert!(e.contains("degree up to 200"), "{code}: {e}");
        assert!(!e.contains("is not a polynomial"), "{code}: {e}");
        assert!(!e.contains("must be a polynomial"), "{code}: {e}");
    }
    // and below the limit they work as before
    assert_eq!(run("gcd(x^200 - 1, x^150 - 1)"), "x^50-1");
    // polydiv with number coefficients goes much higher
    assert_eq!(run("[q, r] = polydiv(x^300 - 1, x - 1, x); r"), "0");
    // what is no polynomial keeps its message
    assert_eq!(
        run("galois(sin(x), x)"),
        "ERROR galois: sin(x) is not a polynomial in x"
    );
}

// ---------- errors with a long expression in them ----------

#[test]
fn an_error_cuts_a_long_expression_and_keeps_its_reason() {
    let e = run("degree(cyclotomic(1009) + sin(x), x)");
    assert!(e.starts_with("ERROR degree: x^1008+x^1007+"), "{e}");
    assert!(e.ends_with(" is not a polynomial in x"), "{e}");
    assert!(e.contains("… (1010 terms, "), "{e}");
    assert!(
        e.chars().count() < 320,
        "{} characters: {e}",
        e.chars().count()
    );

    let e = run("galois(cyclotomic(1009), x)");
    assert!(e.starts_with("ERROR galois: size limit: x^1008+"), "{e}");
    assert!(
        e.ends_with("has degree 1008 in x, and this command takes polynomials of degree up to 200"),
        "{e}"
    );
    assert!(e.chars().count() < 400, "{e}");
}

#[test]
fn an_error_about_86000_terms_is_a_few_lines() {
    let mut s = Session::tidy();
    last(&mut s, "p = cyclotomic(17*23*449);");
    let e = last(&mut s, "degree(p + sin(x), x)");
    assert!(
        e.starts_with("ERROR degree: x^157696+x^157695+"),
        "{}",
        &e[..80]
    );
    assert!(e.ends_with(" is not a polynomial in x"));
    assert!(e.contains("(86110 terms, "));
    assert!(e.chars().count() < 320, "{} characters", e.chars().count());
}

#[test]
fn brief_prints_short_values_in_full() {
    use galileo_rs::print::{BRIEF_MAX, brief_text};
    assert_eq!(brief_text("x^256+1", Some(2)), "x^256+1");
    let exactly = "a".repeat(BRIEF_MAX);
    assert_eq!(brief_text(&exactly, None), exactly);
    let long = (0..400)
        .map(|k| format!("x^{k}"))
        .collect::<Vec<_>>()
        .join("+");
    let b = brief_text(&long, Some(400));
    assert!(b.starts_with("x^0+x^1+"), "{b}");
    assert!(
        b.ends_with(&format!("… (400 terms, {} characters)", long.len())),
        "{b}"
    );
    assert!(b.chars().count() < BRIEF_MAX + 40, "{b}");
    // no list of terms to count: the length alone
    let b = brief_text(&"sin(x)*".repeat(100), None);
    assert!(b.ends_with("… (700 characters)"), "{b}");
}

#[test]
fn any_very_long_error_keeps_its_beginning_and_its_end() {
    // the shared path, for messages that print an expression without cutting it
    let long = format!("frobnicate: {} is not a thing", "x+".repeat(60_000));
    let short = galileo_rs::eval::shorten_error(&long);
    assert!(short.starts_with("frobnicate: x+x+"), "{}", &short[..40]);
    assert!(short.ends_with("x+ is not a thing"));
    assert!(short.contains("characters left out"));
    assert!(short.chars().count() < 1600, "{}", short.chars().count());
    // up to a few lines nothing changes
    let fine = format!("frobnicate: {} is not a thing", "x+".repeat(900));
    assert_eq!(galileo_rs::eval::shorten_error(&fine), fine);
}

// ---------- long sums: ==, +, -, simplify ----------

#[test]
fn equal_expressions_compare_as_before() {
    assert_eq!(run("x == x"), "true");
    assert_eq!(run("x^2 + 2*x + 1 == (x + 1)^2"), "true");
    assert_eq!(run("x^2 + 1 != x^2 + 1"), "false");
    assert_eq!(run("x^2 + 1 == x^2 + 2"), "false");
    assert_eq!(run("x/x == 1"), "true");
    assert_eq!(run("inf == inf"), "true");
    assert_eq!(run("0.1 + 0.2 == 0.3"), "false");
    assert_eq!(run("cyclotomic(105) == cyclotomic(105)"), "true");
    assert_eq!(run("cyclotomic(105) == cyclotomic(105) + 1"), "false");
}

#[test]
fn two_copies_of_phi_17_23_449_compare_fast() {
    let mut s = Session::tidy();
    last(
        &mut s,
        "w = cyclotomic(17*23*449); w2 = cyclotomic(17*23*449);",
    );
    let t = Instant::now();
    assert_eq!(last(&mut s, "w == w2"), "true");
    assert_eq!(last(&mut s, "w != w2"), "false");
    within(10, "w == w2 and w != w2 on 86109 terms", t);
}

#[test]
fn long_sums_add_subtract_and_simplify_near_linearly() {
    // 17*23*59 = 23069: degree 20416. Each line took over two minutes when like terms
    // were found by a scan and a sum was added up one term at a time.
    // the default session, as the prompt and the server run it: results are simplified
    let mut s = Session::new();
    last(
        &mut s,
        "w = cyclotomic(17*23*59); w2 = cyclotomic(17*23*59);",
    );
    let t = Instant::now();
    assert_eq!(last(&mut s, "w - w2"), "0");
    assert_eq!(last(&mut s, "degree(w + 1, x)"), "20416");
    assert_eq!(last(&mut s, "coeff(w + 1, x, 0)"), "2");
    assert_eq!(last(&mut s, "coeff(2*w, x, 20416)"), "2");
    assert_eq!(last(&mut s, "simplify(w) == w"), "true");
    assert_eq!(last(&mut s, "w == w2 + 1"), "false");
    assert_eq!(last(&mut s, "w + x == w2 + x"), "true");
    assert_eq!(last(&mut s, "degree(w + sin(y), x)"), "20416");
    within(60, "sums of 10,000 terms", t);
}

#[test]
fn sums_are_still_collected_and_simplified() {
    // the paths that changed: like terms across the arguments of a sum, a sum of terms
    // without denominators followed by ones with, and terms that are plain monomials
    assert_eq!(run("(x + 2*y + 3) + (4*x - 2*y + z) - 3"), "5*x+z");
    assert_eq!(
        run("simplify(x^2 + x + 1/x + 1/x^2 - x)"),
        run("simplify(x^2 + 1/x + 1/x^2)")
    );
    assert_eq!(
        run("simplify(x + y + 1/(x + y) - x)"),
        run("simplify(y + 1/(x + y))")
    );
    assert_eq!(run("simplify(sin(t)^2 + cos(t)^2 + x^300)"), "x^300+1");
    assert_eq!(run("simplify(x^300/x^298 + 3*x^2)"), "4*x^2");
    assert_eq!(run("simplify((x^3 - 1)/(x - 1))"), "x^2+x+1");
    assert_eq!(run("simplify(i^5*x^3)"), "i*x^3");
    assert_eq!(run("assume(x > 0); simplify(sqrt(x^2)*x^3)"), "x^4");
}
