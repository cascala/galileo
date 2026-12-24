//! Loops over indices and counts (Café Galois gaps #531 and #534, 2026-12-23): the
//! moment loops over the units of Z/M timed out. Inside a loop, entries v(i), writes
//! V(i) = number, mod/abs/floor/ceil/round of exact numbers and arithmetic on exact
//! fractions take quick paths. These tests pin the values and that the quick paths
//! hand every other case to the general rules.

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

/// the walk V_k(x) of Phi_M dilated by u against the inverse cyclotomic polynomial,
/// summed over k: sum of V.^p (W_2 for p = 2, the fourth-moment excess for p = 4)
fn moments(m: u32, units: &str, fourth: bool) -> String {
    let add = if fourth {
        "sum(V.^4) - sum(V.^2)"
    } else {
        "sum(V.^2)"
    };
    run(&format!(
        "M = {m}; a = polycoeffs(cyclotomic(M, x), x); h = polycoeffs(simplify((x^M - 1)/cyclotomic(M, x)), x);\n\
         h = -h(length(h):-1:1); U = {units}; W = zeros(1, length(U));\n\
         for n = 1:length(U)\n V = zeros(1, M);\n for k = 1:length(a)\n  for e = 1:length(h)\n\
         i = mod((k - 1)*U(n) + e - 1, M) + 1;\n   V(i) = V(i) + a(k)*h(e);\n  end\n\
         W(n) = W(n) + {add};\n end\nend\nW"
    ))
}

#[test]
fn second_moment_at_105() {
    assert_eq!(
        moments(105, "[1 2 53 104]", false),
        "[1160, 3976, 2676, 1160]"
    );
}

#[test]
fn fourth_moment_excess_at_flat_435() {
    assert_eq!(moments(435, "[1 2 218]", true), "[0, 15504, 18672]");
}

#[test]
fn quick_entries_keep_the_general_rules() {
    // positions with end, a growing vector, symbols and fractions in entries
    assert_eq!(
        run("v = [1 2 3]; s = 0; for k = 1:3, s = s + v(end - k + 1)*k; end\ns"),
        "10"
    );
    assert_eq!(
        run("v = [1 2]; for k = 1:4, v(k) = k^2; end\nv"),
        "[1, 4, 9, 16]"
    );
    assert_eq!(
        run("v = [0 0]; for k = 1:2, v(k) = x + k; end\nv"),
        "[x+1, x+2]"
    );
    assert_eq!(
        run("v = [1/2 1/3]; t = 0; for k = 1:2, t = t + v(k); end\nt"),
        "5/6"
    );
    assert_eq!(
        run("A = [1 2; 3 4]; t = 0; for i = 1:2, for j = 1:2, t = t + i*A(i, j); end, end\nt"),
        "17"
    );
    // a position outside the vector or not a whole number is still an error
    assert!(run("v = [1 2]; for k = 1:3, t = v(k); end").starts_with("ERROR"));
    assert!(run("v = [1 2]; for k = 1:1, t = v(k + 1/2); end").starts_with("ERROR"));
}

#[test]
fn quick_number_functions_match_the_general_ones() {
    let out = |f: &str| {
        let looped = run(&format!("r = 0; for k = 1:1, r = {}; end\nr", f));
        assert_eq!(looped, run(f), "{}", f);
        looped
    };
    assert_eq!(out("mod(-7, 3)"), "2");
    assert_eq!(out("mod(7, -3)"), "1");
    assert_eq!(out("floor(-7/2)"), "-4");
    assert_eq!(out("ceil(-7/2)"), "-3");
    assert_eq!(out("abs(-7/2)"), "7/2");
    assert_eq!(out("round(5)"), "5");
    out("round(7/2)");
    out("mod(7/2, 2)");
    out("mod(7.5, 2)");
    assert!(run("for k = 1:1, r = mod(k, 0); end").starts_with("ERROR"));
}

#[test]
fn exact_arithmetic_in_loops_does_not_overflow() {
    assert_eq!(
        run("p = 1; for k = 1:130, p = p*2; end\np == 2^130"),
        "true"
    );
    assert_eq!(run("s = 0; for k = 1:3, s = s + (1/2)^k; end\ns"), "7/8");
    assert_eq!(run("s = 0; for k = 1:2, s = s + 0.5^k; end\ns"), "0.75");
}
