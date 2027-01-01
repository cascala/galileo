//! Wrong answers and unreadable output found in the bug hunt of 2026-12-05.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;
use std::sync::Mutex;

/// Factoring effort is a process-global, and tests run in parallel, so the two
/// tests below that depend on it must not overlap: one asserts the default
/// (effort 1) give-up, the other raises effort to 50.
static FACTOR_EFFORT: Mutex<()> = Mutex::new(());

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

#[test]
fn two_sided_limit_when_both_sides_agree() {
    // was "the limit does not exist (from the left 0, from the right 0)"
    assert_eq!(one("limit(x*log(x), x, 0)"), "0");
    assert_eq!(one("limit(x^x, x, 0)"), "1");
    assert!(one("limit(1/x, x, 0)").starts_with("ERROR limit: the limit does not exist"));
    assert_eq!(one("limit(1/x^2, x, 0)"), "inf");
}

#[test]
fn alternating_harmonic_series_converges() {
    // was "the series diverges"
    assert_eq!(one("sum((-1)^k/k, k, 1, inf)"), "-log(2)");
    assert_eq!(one("sum((-1)^(k+1)/k, k, 1, inf)"), "log(2)");
    assert!(one("sum(1/k, k, 1, inf)").contains("diverges"));
    assert!(one("sum((-1)^k*k, k, 1, inf)").contains("diverges"));
}

#[test]
fn solve_equation_whose_sides_differ_by_a_constant() {
    // x/(x-1) == 1/(x-1) turned into false before solve saw it, and false read as 0 = 0
    assert_eq!(one("solve(x/(x-1) == 1/(x-1), x)"), "ERROR no solution");
    assert_eq!(
        one("solve((x-1)/(x-1) == 1, x)"),
        "ERROR every value is a solution"
    );
    assert_eq!(
        one("solve([x/(x-1) == 1/(x-1) + y, x == 2], [x, y])"),
        "[2, 1]"
    );
    // a value already decided is refused, not solved as 0 = 0 or 1 = 0
    assert!(
        one("eq = (x/(x-1) == 1/(x-1)); solve(eq, x)")
            .starts_with("ERROR solve: the equation was decided")
    );
}

#[test]
fn binomial_with_a_negative_top() {
    // binomial(n, k) = n (n-1) ... (n-k+1)/k!, was 0 for n < 0
    assert_eq!(one("binomial(-1, 2)"), "1");
    assert_eq!(one("binomial(-3, 3)"), "-10");
    assert_eq!(one("binomial(-2, -1)"), "0");
    assert_eq!(one("binomial(5, 7)"), "0");
}

#[test]
fn atan2_of_exact_numbers() {
    // was left as atan2(0, -1)
    assert_eq!(one("atan2(0, -1)"), "pi");
    assert_eq!(one("atan2(-1, -1)"), "-3*pi/4");
    assert_eq!(one("atan2(1, 0)"), "pi/2");
    assert_eq!(one("atan2(-sqrt(3), 1)"), "-pi/3");
    assert!(one("atan2(0, 0)").starts_with("ERROR"));
    assert_eq!(one("atan2(y, x)"), "atan2(y, x)");
    assert_eq!(one("atan2(1, -sqrt(3))"), "5*pi/6");
    assert_eq!(one("atan2(-1, -sqrt(3))"), "-5*pi/6");
    assert_eq!(one("atan2(3, -4)"), "pi-atan(3/4)");
}

#[test]
fn float_overflow_reads_back() {
    // Inf was printed but read back as an unknown, so Inf - Inf gave 0
    assert_eq!(one("1e308*10"), "Inf");
    assert_eq!(one("Inf - Inf"), "NaN");
    assert_eq!(one("Inf > 1e308"), "true");
    assert_eq!(one("-Inf < 0"), "true");
}

#[test]
fn latex_escapes_a_string() {
    assert_eq!(one("latex(\"a_b & 50%\")"), "\\text{a\\_b \\& 50\\%}");
}

#[test]
fn integral_with_log_singularity_at_an_end() {
    // log(x^9 + 1) is -inf at x = -1 but integrable; was "does not seem to converge"
    let v = one("integrate(log(x^9 + 1), x, -1, 2)");
    assert!(v.starts_with("3.49229122934"), "{}", v);
}

#[test]
fn factor_gives_up_with_a_pointer_to_algfactor() {
    let _lock = FACTOR_EFFORT.lock().unwrap();
    galileo_rs::numtheory::set_effort(1);
    // 2^128 + 1 splits at effort 1 since the ECM ladder (spot check 2026-12-07);
    // two 30-digit primes are still out of reach there
    assert!(
        one("factor(nextprime(10^29)*nextprime(3*10^29))")
            .ends_with("algfactor(n, 50) searches longer")
    );
}

#[test]
fn algfactor_splits_large_factors_through_ecm() {
    let _lock = FACTOR_EFFORT.lock().unwrap();
    // Speeding up factoring (2026-12-05): Pollard rho's budget no longer grows
    // without bound with effort, since past ~12-digit factors the elliptic
    // curve method is faster. algfactor(2^128 + 1, 50) went from ~77s to ~8s.
    // These numbers have no rho-reachable small factor, so they exercise the
    // ECM path (and the <=120-bit factorize path's ECM fallback, which 2^101-1
    // needs). Before, 2^101 - 1 came back as an unsplit 31-digit composite.
    let f7 = one("algfactor(2^128 + 1, 50)");
    assert!(f7.contains("59649589127497217"), "{f7}");
    assert!(f7.contains("5704689200685129054721"), "{f7}");
    assert!(!f7.contains("composite"), "{f7}");

    let m101 = one("algfactor(2^101 - 1, 50)");
    assert!(m101.contains("7432339208719"), "{m101}");
    assert!(m101.contains("341117531003194129"), "{m101}");
    assert!(!m101.contains("composite"), "{m101}");
}

#[test]
fn min_max_sort_keep_fractions_exact() {
    // sorting or picking only reorders: 1/3 among decimals stays 1/3
    assert_eq!(one("min([1/3, 0.5])"), "1/3");
    assert_eq!(one("max(1/3, 0.5)"), "0.5");
    assert_eq!(one("sort([1/3, 0.5, 1/2])"), "[1/3, 0.5, 1/2]");
    assert_eq!(one("unique([1/2, 0.5, 1/3])"), "[1/3, 1/2]");
}

#[test]
fn solve_excludes_points_outside_the_domain() {
    // x^2/x = 0 has no solution: x = 0 is outside the domain (together would reduce it to x)
    assert!(one("solve(x^2/x == 0, x)").starts_with("ERROR no solution"));
    assert!(one("solve(x^3/x^2 == 0, x)").starts_with("ERROR no solution"));
    assert_eq!(one("solve((x^2-1)/(x-1) == 0, x)"), "-1");
    assert_eq!(one("solve((x+1)/x^2 == 0, x)"), "-1");
    assert_eq!(one("solve(x^2 - 2 == 0, x)"), "[-sqrt(2), sqrt(2)]");
    // a reciprocal of a quotient: 1/(sigma/delta) = 0 where delta = 0, a valid root (a
    // pole of the inner quotient), not a point barred from the domain -- the Kerr horizons
    assert_eq!(
        one("g = metric.kerr\nsolve(1/g[1,1] == 0, r)"),
        "[(r_s-sqrt(r_s^2-4*a^2))/2, (r_s+sqrt(r_s^2-4*a^2))/2]"
    );
    assert_eq!(one("solve(1/(a/(x-1)) == 0, x)"), "1");
}

#[test]
fn colon_flattens_a_matrix_to_a_column() {
    assert_eq!(one("A = [1, 2; 3, 4]; A(:)"), "[1;\n 2;\n 3;\n 4]");
    assert_eq!(one("A = [1, 2; 3, 4]; sum(A(:))"), "10");
    // a vector's (:) is unchanged; one index still picks a row
    assert_eq!(one("A = [1, 2; 3, 4]; A(2)"), "[3, 4]");
}

#[test]
fn a_free_symbol_is_complex() {
    // a letter is complex unless assumed real: conj, real, imag stay symbolic
    assert_eq!(one("conj(z)"), "conj(z)");
    assert_eq!(one("imag(z)"), "imag(z)");
    assert_eq!(one("z*conj(z)"), "z*conj(z)");
    assert_eq!(one("conj(x + i*y)"), "conj(x)-i*conj(y)");
    assert_eq!(one("conj(conj(z))"), "z");
    assert_eq!(one("conj(2 + 3*i)"), "2-3*i");
    // once assumed real, the old behaviour returns
    assert_eq!(one("assume(z, real)\nconj(z)"), "z");
    assert_eq!(one("assume(z, real)\nimag(z)"), "0");
}

#[test]
fn conjugate_transpose_conjugates_symbolic_entries() {
    // a letter is complex, so A' conjugates it; .' is the plain transpose
    assert_eq!(
        one("[a, b; c, d]'"),
        "[conj(a), conj(c);\n conj(b), conj(d)]"
    );
    assert_eq!(one("[a, b; c, d].'"), "[a, c;\n b, d]");
    assert_eq!(one("[1, i; 2, 3]'"), "[ 1, 2;\n -i, 3]");
    // once assumed real, A' and A.' agree
    assert_eq!(one("assume(a, real); assume(b, real)\n[a; b]'"), "[a, b]");
}

#[test]
fn negative_cube_root_of_a_fraction_is_not_a_square_root() {
    // found 2026-12-10: (9/4)^(-1/3) gave 3/2 and 2/(9/2)^(1/3) gave 3*sqrt(2), since a
    // negative exponent was treated as -1/2 when moving roots out of denominators
    assert_eq!(one("(9/4)^(-1/3)"), "1/(9/4)^(1/3)");
    assert_eq!(one("simplify((27/8)^(-1/3))"), "2/3");
    assert_eq!(one("simplify((9/4)^(-1/2))"), "2/3");
    assert_eq!(one("simplify(sqrt(1/2))"), "sqrt(2)/2");
    assert_eq!(
        one("af = (9/2)^(1/3)*t^(2/3)\nsimplify(d(af, t)^2 - 2/af)"),
        "0"
    );
}

#[test]
fn power_of_a_quantity_reached_through_a_later_variable() {
    // found 2026-12-10: z = sqrt(w); w = 4 s^2; convert(z, min) said "dimensionless is not time"
    assert_eq!(
        one("z = sqrt(w)\nw = 4 s^2\nconvert(z, min)"),
        "0.0333333333333333 min"
    );
    assert_eq!(
        one(
            "A = sqrt(R^3/(8*M))\nR = const.Rsun; M = const.G*const.Msun\nround(eval(convert(pi*A, min)))"
        ),
        "29 min"
    );
}

#[test]
fn arguments_that_use_the_parameter_names_are_put_in_at_once() {
    // y goes in for x and x for y together, not one after the other
    assert_eq!(one("V(x, y) := x - 2*y\nV(y, x)"), "y-2*x");
    assert_eq!(
        one("W(x, y) := x^3 + 3*x*y^2\nexpand(W(x + y, x - y)/4)"),
        "x^3+y^3"
    );
    // a function that calls another with the same letters
    assert_eq!(
        one("V(x, y) := x - 2*y\nT(x, y) := V(y, x)\nT(y, x)"),
        "x-2*y"
    );
    // vectors, and a function ... end with a local variable
    assert_eq!(one("S(x, y) := x(1) + 2*y\nS([y, 1], x)"), "2*x+y");
    assert_eq!(
        one("function q(x, y)\n  s = x - 2*y;\n  return s\nend\nq(y, x)"),
        "y-2*x"
    );
    assert_eq!(
        one("function z(x)\n  s = x^2;\n  return s\nend\nz(x + 1)"),
        "(x+1)^2"
    );
    // a stored expression still picks up the parameter
    assert_eq!(one("K = x^2\ng(x) := K + x\ng(3)"), "12");
}
