//! Numerical methods: interpolation, splines, least-squares polynomials, the
//! trapezoid rule, the stiff ODE solver and constrained optimization.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show_value;

fn last(code: &str) -> String {
    let mut s = Session::tidy();
    s.run_quiet(code)
        .into_iter()
        .filter(|(_, quiet)| !quiet)
        .filter_map(|(r, _)| match r {
            Ok(Output::Value(v)) => Some(show_value(&v)),
            Ok(Output::Nothing) => None,
            Ok(o) => Some(o.render()),
            Err(e) => Some(format!("ERROR {}", e)),
        })
        .last()
        .unwrap_or_default()
}

fn floats(s: &str) -> Vec<f64> {
    s.trim_matches(|c| c == '[' || c == ']')
        .split([',', ';'])
        .map(|t| {
            t.trim()
                .parse::<f64>()
                .unwrap_or_else(|_| panic!("not a number: {:?} in {}", t, s))
        })
        .collect()
}

fn close(got: &str, want: &[f64], tol: f64) {
    let g = floats(got);
    assert_eq!(g.len(), want.len(), "{}", got);
    for (a, b) in g.iter().zip(want) {
        assert!(
            (a - b).abs() <= tol * (1.0 + b.abs()),
            "{} vs {:?}",
            got,
            want
        );
    }
}

#[test]
fn interpolation() {
    assert_eq!(last("interp([0 1 2], [0 1 4], 3/2)"), "5/2");
    assert_eq!(last("interp([2 0 1], [4 0 1], [1/2 3/2])"), "[1/2, 5/2]");
    assert_eq!(last("interp([0 1 2], [0 1 4], 1.5)"), "2.5");
    assert_eq!(last("interp([0 1 2], [0 1 4], 0.4, \"nearest\")"), "0.0");
    assert_eq!(last("interp([0 1 2], [0 1 0], 1/2, \"spline\")"), "11/16");
    assert!(last("interp([0 1 2], [0 1 4], 3)").contains("outside the data"));
    assert!(last("interp([0 1 1], [0 1 4], 1/2)").contains("appears twice"));
    // the shape-preserving cubic stays within the data
    let v = floats(&last(
        "interp([0 1 2 3], [0 0 1 1], linspace(0, 3, 31), \"monotone\")",
    ));
    assert!(v.iter().all(|y| (0.0..=1.0).contains(y)));
}

#[test]
fn splines() {
    assert_eq!(
        last("spline([0 1 2], [0 1 0])"),
        "[0, 1,         3*x/2-x^3/2;\n 1, 2, (x^3-6*x^2+9*x-2)/2]"
    );
    assert_eq!(last("spline([0 1 2], [0 1 0], t)[0, 2]"), "3*t/2-t^3/2");
    // not-a-knot reproduces a cubic exactly
    assert_eq!(
        last("spline([0 1 3 4 7], [0 1 27 64 343], 5/2, \"notaknot\")"),
        "125/8"
    );
    assert_eq!(last("spline([0 1], [1 3])"), "[0, 1, 2*x+1]");
}

#[test]
fn least_squares_polynomials() {
    assert_eq!(last("polyfit([0 1 2 3], [1 3 7 13], 2)"), "x^2+x+1");
    assert_eq!(last("polyfit([0 1 2 3 4], [1 2 2 4 5], 1)"), "x+4/5");
    assert_eq!(last("polyfit([0 1 2 3 4], [1 2 2 4 5], 1, t)"), "t+4/5");
    let p = last("polyfit([0.0 0.5 1 1.5 2 2.5], [2 0.625 -0.5 -1.375 -2 -2.375], 2)");
    assert_eq!(p, "0.5*x^2-3.0*x+2.0");
    assert!(last("polyfit([1 2], [1 2], 2)").contains("needs at least 3 points"));
}

#[test]
fn trapezoid_rule() {
    assert_eq!(last("trapz([0 1 2], [0 1 4])"), "3");
    assert_eq!(last("trapz([1 2 3])"), "4");
    close(
        &last("x = linspace(0, pi, 1001); trapz(x, sin(x))"),
        &[2.0],
        1e-5,
    );
}

#[test]
fn stiff_odes() {
    // chemical kinetics with rates from 0.04 to 3e7
    close(
        &last(
            "odesolve([-0.04*a + 10^4*b*c, 0.04*a - 10^4*b*c - 3*10^7*b^2, 3*10^7*b^2], [a b c], t, [1 0 0], 0, 40, \"stiff\")",
        ),
        &[0.7158270687, 9.185534764e-6, 0.2841637457],
        1e-7,
    );
    let exact = (1e6 * 1f64.cos() + 1e3 * 1f64.sin() - 1e6 * (-1000f64).exp()) / (1e6 + 1.0);
    close(
        &last("odesolve(-1000*(y - cos(t)), y, t, 0, 0, 1, \"stiff\")"),
        &[exact],
        1e-8,
    );
    close(
        &last("odesolve([v, -x], [x v], t, [1 0], 0, pi, \"stiff\")"),
        &[-1.0, 0.0],
        1e-7,
    );
    assert!(last("odesolve(y, y, t, 1, 0, 1, \"fast\")").contains("unknown option"));
}

#[test]
fn linear_programs() {
    let cons = "[x + y <= 4, x + 3*y <= 6, x >= 0, y >= 0]";
    assert_eq!(
        last(&format!("maximize(3*x + 2*y, [x y], {})", cons)),
        "[4, 0]"
    );
    assert_eq!(
        last(&format!("maximize(x + 3*y, [x y], {})", cons)),
        "[3, 1]"
    );
    assert_eq!(last("minimize(x, x, [0 <= x <= 1])"), "0");
    assert_eq!(
        last("minimize(x + y, [x y], [x + 2*y == 3, x >= 0, y >= 0])"),
        "[0, 3/2]"
    );
    assert_eq!(last("minimize(x, x, [x >= 2, x <= 1])"), "[]");
    assert_eq!(last("minimize(x + y, [x y], [x >= 0])"), "[]");
    assert!(last("minimize(x, x, [x > 1])").contains("strict"));
}

#[test]
fn vector_constraints() {
    // A*x >= b and x >= 0 hold entry by entry (they used to be dropped silently)
    assert_eq!(
        last("minimize(a + 2*b, [a b], [[a; b] >= 0, a + b >= 1])"),
        "[1, 0]"
    );
    assert_eq!(
        last("A = [6 4; 1 2]; maximize(5*p + 4*q, [p q], [A*[p; q] <= [24; 6], [p q] >= 0])"),
        "[3, 3/2]"
    );
    // the variables can be a name holding a vector of names
    assert_eq!(
        last("x = [x1; x2; x3]; minimize([2 3 1]*x, x, [[1 1 1]*x >= 3, x >= 0, x <= [5; 5; 2]])"),
        "[1, 0, 2]"
    );
    assert!(last("x = [a b]; minimize(a + b, x, [x >= [1 2 3]])").contains("1×3"));
    // relations of a vector of names are relations entry by entry, and can be kept in a name
    assert_eq!(last("x = [x1; x2]; x >= 0"), "[x1 >= 0;\n x2 >= 0]");
    assert_eq!(
        last(
            "cons = [x + 2*y <= 40, 3*x + 2*y <= 60, x >= 0, y >= 0]; maximize(30*x + 50*y, [x y], cons)"
        ),
        "[10, 15]"
    );
    assert_eq!(
        last(
            "x = [x1; x2; x3]; A = [1 1 1; 1 -1 0]; cons = [A*x >= [3; 1]; x >= 0; x <= [5; 5; 2]]; minimize([2 3 1]*x, x, cons)"
        ),
        "[1, 0, 2]"
    );
    assert_eq!(
        last("x = [x1; x2]; base = x >= 0; minimize(x1 + x2, x, [base; x1 + x2 >= 2])"),
        "[2, 0]"
    );
    // a matrix of unknowns gives an answer of its shape (a transportation problem)
    assert_eq!(
        last(
            "X = [x11 x12; x21 x22]; minimize(sum([1 3; 2 1] .* X), X, [X*[1; 1] <= [5; 5], ([1 1]*X).' >= [3; 4], X >= 0])"
        ),
        "[3, 0;\n 0, 4]"
    );
    // [u v] with u and v names holding names: all of them, in order
    assert_eq!(
        last(
            "u = [u1 u2]; v = [v1 v2]; minimize(u1 + 2*u2 + v1 + v2, [u v], [[u v] >= [1 2 3 4]])"
        ),
        "[1, 2, 3, 4]"
    );
    // a start point is still a start point
    assert_eq!(
        last("p = minimize(x^2 + y^2, [x y], [1 1]); round(p)"),
        "[0, 0]"
    );
}

#[test]
fn quadratic_programs() {
    assert_eq!(
        last("minimize((x - 2)^2 + (y - 2)^2, [x y], [x + y <= 2])"),
        "[1, 1]"
    );
    assert_eq!(
        last("minimize(x^2 + y^2, [x y], [x + y == 1])"),
        "[1/2, 1/2]"
    );
    // a maximized quadratic is concave, and the note says so
    let mut s = Session::new();
    let r = s.run_notes("maximize(-(x - 1)^2 - y^2, [x y], [x + y <= 0])");
    let notes: String = r
        .last()
        .map(|(_, _, n)| {
            n.iter()
                .map(|n| n.plain.clone())
                .collect::<Vec<_>>()
                .join(" ")
        })
        .unwrap_or_default();
    assert!(notes.contains("f is concave"), "{}", notes);
    // not convex, on a box: the best corner
    assert_eq!(
        last("maximize(x^2 + y^2, [x y], [0 <= x <= 1, 0 <= y <= 2])"),
        "[1, 2]"
    );
    assert_eq!(last("minimize(x^2 - y, [x y], [x >= 0])"), "[]");
}

#[test]
fn nonlinear_constraints() {
    // two minima, (1, 1) and (-1, -1)
    let p = floats(&last("minimize(x^2 + y^2, [x y], [x*y >= 1], [2 2])"));
    assert!(
        (p[0] - p[1]).abs() < 1e-9 && (p[0].abs() - 1.0).abs() < 1e-9,
        "{:?}",
        p
    );
    close(
        &last("maximize(x*y*z, [x y z], [x + 2*y + 2*z <= 72, x >= 0, y >= 0, z >= 0], [1 1 1])"),
        &[24.0, 12.0, 12.0],
        1e-9,
    );
    close(
        &last("minimize(exp(x) + y^2, [x y], [x^2 + y^2 == 1])"),
        &[-1.0, 0.0],
        1e-9,
    );
}

// Floats are compared exactly, as the hardware does: no hidden tolerance
#[test]
fn float_equality_is_exact() {
    assert_eq!(last("eval(0.1) + eval(0.2) == eval(0.3)"), "false");
    assert_eq!(last("eval(0.1) + eval(0.2) - eval(0.3) == 0"), "false");
    assert_eq!(last("eval(0.1) + eval(0.2) ~= eval(0.3)"), "true");
    assert_eq!(last("eval(1/3)*3 == 1"), "true");
    assert_eq!(
        last("s = 0; for k = 1:10, s = s + eval(0.1); end; s == 1"),
        "false"
    );
    // decimals are floats; fractions keep exact equality
    assert_eq!(last("0.1 + 0.2 == 0.3"), "false");
    assert_eq!(last("1/10 + 2/10 == 3/10"), "true");
    assert_eq!(last("sqrt(2)^2 == 2"), "true");
}

// cond uses the singular values as computed, so ill-conditioned float matrices get a
// large finite number, and a least-squares (tall) matrix has a condition number too
#[test]
fn condition_numbers() {
    let h = "hilb(n) := table(table(1/(i + j - 1), j, 1, n), i, 1, n); ";
    let c12: f64 = last(&format!("{}cond(eval(hilb(12)))", h)).parse().unwrap();
    assert!(c12 > 1e15 && c12 < 1e18, "{}", c12);
    let c10: f64 = last(&format!("{}cond(eval(hilb(10)))", h)).parse().unwrap();
    assert!((c10 / 1.6025e13 - 1.0).abs() < 0.01, "{}", c10);
    let tall: f64 = last("V = table(table(t^j, j, 0, 8), t, table(k/20, k, 0, 20)); cond(eval(V))")
        .parse()
        .unwrap();
    assert!((tall / 617386.67 - 1.0).abs() < 1e-3, "{}", tall);
    assert_eq!(last("cond([1 2; 2 4])"), "inf");
    // small singular values are not set to 0 in absolute terms
    close(&last("svd(eval(1e-14*eye(2)))"), &[1e-14, 1e-14], 1e-12);
}

// qr of floats keeps Q orthogonal to rounding level (Householder), so least squares by QR
// loses only about log10(cond) digits
#[test]
fn qr_in_floats() {
    let r: f64 = last("V = eval(table(table(t^j, j, 0, 8), t, table(k/20, k, 0, 20))); [Q, R] = qr(V); norm(transpose(Q)*Q - eye(9))")
        .parse()
        .unwrap();
    assert!(r < 1e-13, "{}", r);
    let e: f64 = last("V = table(table(t^j, j, 0, 8), t, table(k/20, k, 0, 20)); Vf = eval(V); yf = eval(V*ones(9, 1)); [Q, R] = qr(Vf); norm(R \\ (transpose(Q)*yf) - ones(9, 1), inf)")
        .parse()
        .unwrap();
    assert!(e < 1e-8, "{}", e);
    // R has a positive diagonal and Q*R gives A back
    let d: f64 = last("A = eval([1 1; 1 0; 0 1]); [Q, R] = qr(A); norm(Q*R - A)")
        .parse()
        .unwrap();
    assert!(d < 1e-14, "{}", d);
    assert_eq!(
        last("A = eval([1 1; 1 0; 0 1]); [Q, R] = qr(A); R(1, 1) > 0 && R(2, 2) > 0"),
        "true"
    );
    // exact entries keep the exact Gram-Schmidt factors
    assert_eq!(last("[Q, R] = qr([1 1; 1 0; 0 1]); R(2, 2)"), "sqrt(6)/2");
}

// the kind of spline or interpolation can come from a variable
#[test]
fn method_names_in_variables() {
    assert_eq!(
        last("kind = \"notaknot\"; spline([0 1 2 3], [0 1 8 27], 3/2, kind)"),
        "27/8"
    );
    assert_eq!(
        last("m = \"monotone\"; interp([0 1 2 3], [0 0 1 1], [1/2], m)"),
        last("interp([0 1 2 3], [0 0 1 1], [1/2], \"monotone\")")
    );
}
