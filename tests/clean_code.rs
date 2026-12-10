//! Features and fixes from the 2026-12-05 lesson review: what clean lesson code
//! (results chained through variables, no retyped numbers) relies on.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

/// every result of running `code`, one string each (errors as "ERROR ...")
fn all(code: &str) -> Vec<String> {
    let mut s = Session::new();
    s.run(code)
        .into_iter()
        .map(|r| match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => o.render(),
            Err(e) => format!("ERROR {}", e),
        })
        .map(|t| t.replace('\n', ""))
        .collect()
}

fn last(code: &str) -> String {
    all(code).pop().unwrap_or_default()
}

#[test]
fn unpacking_hands_out_entries_columns_and_fit_coefficients() {
    assert_eq!(
        last(
            "s = solve(x^4 == x, x); [l, u] = sort(s(imag(s) == 0)); integrate(sqrt(x) - x^2, x, l, u)"
        ),
        "1/3"
    );
    assert_eq!(
        last("[a, b] = solve([x + y == 3, x - y == 1], [x, y]); a - b"),
        "1"
    );
    assert_eq!(
        last("[xs, ys] = solve([x^2 + y^2 == 2, x - y == 0], [x, y]); xs"),
        "[-1;  1]"
    );
    assert_eq!(last("[m, k] = max([3 7 2]); [m k]"), "[7, 2]");
    assert_eq!(last("[m, k] = min([3 7 2]); k"), "3");
    assert_eq!(last("[p, q] = {1, \"a\"}; q"), "a");
    assert!(last("[a, b, c] = [1 2]").contains("3 names on the left"));
    assert_eq!(
        last("x = [1 2 3 4]; y = [3 5 7 10]; [c0, c1] = fit(y ~ x); [c0 c1]"),
        "[1/2, 23/10]"
    );
    // a nonlinear fit's parameters by name, in any order
    let k = last("t = [0 1 2 3]; c = [10 6.1 3.6 2.2]; [k, A] = fit(c ~ A*exp(-k*t)); round(k, 3)");
    assert_eq!(k, "0.505");
    // later, from the variable holding the fitted formula
    assert_eq!(
        last("x = [1 2 3 4]; y = [3 5 7 10]; f = fit(y ~ x); g = 2*x; [c0, c1] = f; c1"),
        "23/10"
    );
    let k = last(
        "t = [0 1 2 3]; c = [10 6.1 3.6 2.2]; fo = fit(c ~ A*exp(-k*t)); [A0, k0] = fo; round(k0, 3)",
    );
    assert_eq!(k, "0.505");
}

#[test]
fn a_mask_that_marks_one_entry_gives_the_entry() {
    assert_eq!(
        last("s = solve(x == 1 + 1/x, x); s(s > 0)"),
        "(sqrt(5)+1)/2"
    );
    assert_eq!(last("v = [1 5 9]; v(v > 3)"), "[5, 9]");
    assert_eq!(last("A = [1 2; 3 4]; A(A > 3)"), "4");
    // with one root, solve gives a value that still indexes as a vector of one
    assert_eq!(last("r = solve(d(A/R^2 - B/R, R) == 0, R); r(1)"), "2*A/B");
    assert!(last("r = solve(2*x == 1, x); r(2)").contains("outside 1..1"));
    // residue at a root picked by a mask
    assert_eq!(
        last("r = solve(z^2 + 4*z + 1 == 0, z); residue(1/(z^2 + 4*z + 1), z, r(abs(r) < 1))"),
        "1/(2*sqrt(3))"
    );
}

#[test]
fn functions_see_the_session_and_apply_entry_by_entry() {
    assert_eq!(
        last("r = 5;\nfunction y = f(x)\n  y = x*r;\nend\nf(2)"),
        "10"
    );
    // a one-line function using a variable, called from a block function
    assert_eq!(
        last("agpk = 3; g(t) := agpk*t;\nfunction y = h(x)\n  y = g(x) + 1;\nend\nh(2)"),
        "7"
    );
    assert_eq!(last("f(x) := x^2; f([1 2 3])"), "[1, 4, 9]");
    assert_eq!(last("f(x) := x^2; f([1 2; 3 4])"), "[ 7, 10; 15, 22]");
    assert_eq!(last("h(x) := if(x > 1, 1, 0); h([0 2])"), "[0, 1]");
    assert_eq!(
        last("function y = q(x)\n y = x^2 + 1;\nend\nq([1; 2])"),
        "[2; 5]"
    );
    // what a block function assigns stays its own
    assert_eq!(
        last("r = 5;\nfunction y = f(x)\n  r = 1; y = x;\nend\nf(2); r"),
        "5"
    );
}

#[test]
fn clear_forgets_names_and_keeps_settings() {
    assert_eq!(last("x = 3; y = 4; clear(x); [x + 1, y]"), "[x+1, 4]");
    assert_eq!(last("explain = \"teach\"; clear\nexplain"), "teach");
    assert!(last("clear(zz)").contains("zz has no value"));
}

#[test]
fn names_held_in_a_variable_work_as_the_unknowns() {
    assert_eq!(
        last("X = [x y]; D = odedata([y, -x], X, t, [1 0], 0, 1, 10); size(D)"),
        "[11, 3]"
    );
}

#[test]
fn small_helpers() {
    assert_eq!(last("all([1 1 0])"), "false");
    assert_eq!(last("any([0 0 1] > 0)"), "true");
    assert_eq!(last("setdiff([1 2 3 4], [2 4])"), "[1, 3]");
    assert_eq!(last("intersect([1 2 3], [2 3 4])"), "[2, 3]");
    assert_eq!(last("union([3 1], [2 3])"), "[1, 2, 3]");
    assert_eq!(last("size([1 2 3; 4 5 6], 2)"), "3");
    assert_eq!(last("bezout(1071, 462)"), "[21, -3, 7]");
    assert_eq!(last("det(metric([r phi], [1 0; 0 r^2]))"), "r^2");
    assert_eq!(
        last("v = tinv(0.975, [4 9]); round(v, 3)"),
        "[2.776, 2.262]"
    );
    assert_eq!(last("coeff(3*cos(phi) + 2*sin(phi) + 1, cos(phi), 1)"), "3");
    assert_eq!(last("coeff(5*exp(-2*t), exp(-2*t), 1)"), "5");
}

#[test]
fn review_bugs_stay_fixed() {
    // indexing sees values assigned later, as the whole vector does
    assert_eq!(last("L = [r*cos(theta) r]; r = 1; L(1)"), "cos(theta)");
    assert_eq!(
        last("g = metric([u v], [a^2 0; 0 a^2*sin(u)^2]); a = 2; g[1,1]"),
        "4*sin(u)^2"
    );
    // decimal roots at full precision
    assert_eq!(
        last("u = solve(0.3*u == 0.1*u^3, u); u(end)"),
        "1.7320508075688772"
    );
    assert_eq!(
        last("x = [755.03, 652.4] Hz; eval(x, 4)"),
        "[755.0, 652.4] Hz"
    );
    assert_eq!(last("cumsum([1+i, 2, 3*i])"), "[1+i, 3+i, 3+4*i]");
    assert_eq!(last("w = 2 + 3*i; subs(w, i, m)"), "3*m+2");
    assert_eq!(last("1/sqrt(4/27)"), "3*sqrt(3)/2");
    assert_eq!(last("simplify(sqrt(sin(t)^2 + cos(t)^2))"), "1");
    assert_eq!(last("abs(sqrt(3) - 2)"), "2-sqrt(3)");
    assert_eq!(last("cos(atan(4/3)/2)"), "2*sqrt(5)/5");
    assert!(last("fsolve(2*c*sinh(1/c) - 4, c, 1)").contains("wandered from the guess"));
    let v = last("L(z) := exp(z); nintegrate(L(z)*(1 + L(z))*normpdf(z), z, -inf, inf)");
    assert!(v.starts_with("9.037777"), "{v}");
    assert!(last("nintegrate(exp(x), x, 0, inf)").starts_with("ERROR"));
}
