//! cyclocoeff, cyclowitness, cycloheight, cyclovalues, cycloinv and cycloclass, checked
//! against polycoeffs(cyclotomic(n), x) and against each other.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn run(code: &str) -> String {
    let mut s = Session::tidy();
    let mut last = String::new();
    for (r, _, _) in s.run_notes(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

#[test]
fn series_commands_match_the_polynomial() {
    let code = "ok = true; \
        for n = [1 2 3 4 6 8 9 12 18 30 105 210 315 385 1155 1785 2730 4199]; \
          c = polycoeffs(cyclotomic(n), x); d = length(c) - 1; \
          if cyclocoeff(n, 0:d) != c(end:-1:1); ok = false; end; \
          if cycloheight(n) != max(abs(c)); ok = false; end; \
          v = cyclovalues(n); \
          if sum(v(:, 2)) != d + 1; ok = false; end; \
          if sum(v(:, 2) .* v(:, 1).^2) != sum(c.^2); ok = false; end; \
          if cycloinv(n) != expand((x^n - 1)/cyclotomic(n)); ok = false; end; \
        end; ok";
    assert_eq!(run(code), "true");
}

#[test]
fn single_coefficients() {
    assert_eq!(run("cyclocoeff(105, 7)"), "-2");
    assert_eq!(run("cyclocoeff(105, 41)"), "-2");
    assert_eq!(run("cyclocoeff(105, 49)"), "0");
    assert_eq!(run("cyclocoeff(1, 0)"), "-1");
    assert_eq!(run("cyclocoeff(1, 1)"), "1");
    // positions that are not multiples of n / rad(n) are 0
    assert_eq!(run("cyclocoeff(9, 3)"), "1");
    assert_eq!(run("cyclocoeff(9, 4)"), "0");
    // a huge n: only the small divisors matter near the bottom
    assert_eq!(
        run("cyclocoeff(3*5*7*11*13*17*19*23*29*31*37*41*43, 3000)"),
        "1634802"
    );
    assert!(run("cyclocoeff(3*5*7*11*13*17*19*23*29*31*37*41*43, 30000)").contains("64 bits"));
}

#[test]
fn witness_and_flatness() {
    assert_eq!(run("cyclowitness(105)"), "[7, -2]");
    assert_eq!(
        run("cyclowitness(3*5*7*11)"),
        run("[k, a] = cyclowitness(1155); [k, cyclocoeff(1155, k)]")
    );
    // Kaplan's flat four-prime family 3*5*31*s, s = -1 mod 465
    assert_eq!(run("cyclowitness(3*5*31*929)"), "[]");
    assert_eq!(run("cyclowitness(7)"), "[]");
    assert_eq!(run("cyclowitness(3*5*31*61*1831)"), "[63, -2]");
}

#[test]
fn class_heights_match_a_prime_of_the_class() {
    let code = "bad = 0; \
        for M = [12 15 21 30 35 105 165]; C = cycloclass(M); \
          for r = 1:size(C, 1); u = C(r, 1); t = u + M; \
            while !isprime(t); t = t + M; end; \
            if cycloheight(M*t) != C(r, 2); bad = bad + 1; end; \
          end; \
        end; bad";
    assert_eq!(run(code), "0");
    assert_eq!(run("cycloclass(105, 2)"), run("cycloheight(105*107)"));
    // flat classes over 3*5*31: Kaplan's s = +-1 mod 465
    assert_eq!(run("C = cycloclass(465); C(C(:, 2) == 1, 1).'"), "[1, 464]");
    assert!(run("cycloclass(15, 5)").starts_with("ERROR"));
}

#[test]
fn exact_division_of_large_polynomials() {
    assert_eq!(
        run("n = 1155; polycoeffs((x^n - 1)/cyclotomic(n), x) == polycoeffs(cycloinv(n), x)"),
        "true"
    );
    assert_eq!(
        run("[q, r] = polydiv(x^1155 - 1, cyclotomic(1155), x); [r == 0, q == cycloinv(1155)]"),
        "[true, true]"
    );
    assert_eq!(
        run("polydiv(x^3 + 2*x + 1, 2*x - 1, x)"),
        "[x^2/2+x/4+9/8, 17/8]"
    );
}
