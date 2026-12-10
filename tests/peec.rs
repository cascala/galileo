//! The integrals of circuit models with partial elements: 1/r over pairs of segments,
//! rectangles and bars (partial inductances and coefficients of potential). Iterated
//! integrate(...) gives the classical closed forms; nested integrals with number limits
//! and no closed form (skewed cells) give numbers by adaptive Gauss-Kronrod quadrature.
//! Reference values are from an independent quadrature at higher precision.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn one(code: &str) -> String {
    let mut s = Session::tidy();
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last.replace('\n', "")
}

fn num(code: &str) -> f64 {
    let r = one(code);
    r.parse::<f64>()
        .unwrap_or_else(|_| panic!("{} gave {}", code, r))
}

fn close(code: &str, want: f64, tol: f64) {
    let v = num(code);
    assert!(
        (v - want).abs() <= tol * want.abs().max(1.0),
        "{} = {}, want {}",
        code,
        v,
        want
    );
}

const POS: &str = "assume(a > 0); assume(b > 0); assume(d > 0); assume(l > 0); assume(w > 0); assume(t > 0); assume(p > 0); assume(D > 0); ";

#[test]
fn segments_and_rectangles_in_closed_form() {
    // two parallel filaments of length l at distance d
    assert_eq!(
        one(&format!(
            "{POS}integrate(integrate(1/sqrt((x - s)^2 + d^2), x, 0, l), s, 0, l)"
        )),
        "2*(d+l*asinh(l/d)-sqrt(d^2+l^2))"
    );
    // a rectangle seen from a point over its corner, and from a corner in its plane
    assert_eq!(
        one(&format!(
            "{POS}integrate(integrate(1/sqrt(x^2 + y^2 + d^2), x, 0, a), y, 0, b)"
        )),
        "a*asinh(b/sqrt(a^2+d^2))+b*asinh(a/sqrt(b^2+d^2))-d*atan(a*b/(d*sqrt(a^2+b^2+d^2)))"
    );
    assert_eq!(
        one(&format!(
            "{POS}integrate(integrate(1/sqrt(x^2 + y^2), x, 0, a), y, 0, b)"
        )),
        "a*asinh(b/a)+b*asinh(a/b)"
    );
    // the self term of a rectangle, 4-fold
    assert_eq!(
        one(&format!(
            "{POS}integrate(integrate(integrate(integrate(1/sqrt((x - u)^2 + (y - v)^2), x, 0, a), u, 0, a), y, 0, b), v, 0, b)"
        )),
        "2*(a^3+3*a^2*b*asinh(b/a)+3*a*b^2*asinh(a/b)+b^3-(a^2+b^2)^(3/2))/3"
    );
}

#[test]
fn closed_forms_match_quadrature() {
    let rect = "integrate(integrate(integrate(integrate(1/sqrt((x - u)^2 + (y - v)^2 + d^2), x, 0, a), u, 0, a), y, 0, b), v, 0, b)";
    close(
        &format!("{POS}M = {rect}; eval(subs(M, [a, b, d], [1, 2, 1/2]))"),
        4.63359066505512,
        1e-12,
    );
    close(
        &format!(
            "{POS}M = integrate(integrate(1/sqrt((x - u)^2 + D^2), x, 0, l), u, p, p + l); eval(subs(M, [l, D, p], [2, 1/3, 1/2]))"
        ),
        6.043556965799001,
        1e-12,
    );
    close(
        &format!(
            "{POS}M = integrate(integrate(integrate(integrate(1/sqrt((x - u)^2 + (y - v)^2), x, 0, l), u, 0, l), y, 0, w), v, D, D + w); eval(subs(M, [l, w, D], [2, 1/2, 1]))"
        ),
        0.8453845180859629,
        1e-12,
    );
}

#[test]
fn bars_in_closed_form() {
    let start = std::time::Instant::now();
    let bar = "integrate(integrate(integrate(integrate(integrate(integrate(1/sqrt((x - u)^2 + (y - v)^2 + (z - r)^2), x, 0, l), u, 0, l), y, 0, w), v, 0, w), z, 0, t), r, 0, t)";
    // the 6-fold closed form is the slow part: work it out once, then check its form and value
    let mut s = Session::tidy();
    let mut outs = vec![];
    for r in s
        .run(&format!("{POS}L = {bar}; L"))
        .into_iter()
        .chain(s.run("eval(subs(L, [l, w, t], [3, 1, 1/2]))"))
    {
        outs.push(match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        });
    }
    let (form, value) = (&outs[outs.len() - 2], &outs[outs.len() - 1]);
    assert!(
        !form.contains("ERROR") && !form.contains('.') && form.contains("atan"),
        "{}",
        form
    );
    let v: f64 = value
        .parse()
        .unwrap_or_else(|_| panic!("bar self term gave {}", value));
    assert!(
        (v - 3.018839139449266).abs() <= 1e-10 * v.abs().max(1.0),
        "bar self term = {}",
        v
    );
    // two parallel bars side by side
    let two = "integrate(integrate(integrate(integrate(integrate(integrate(1/sqrt((x - u)^2 + (y - v)^2 + (z - r)^2), x, 0, l), u, 0, l), y, 0, w), v, D, D + w), z, 0, t), r, 0, t)";
    close(
        &format!("{POS}M = {two}; eval(subs(M, [l, w, t, D], [3, 1, 1/2, 2]))"),
        1.0120892480765153,
        1e-9,
    );
    assert!(
        start.elapsed().as_secs() < 120,
        "bars took {:?}",
        start.elapsed()
    );
}

#[test]
fn nested_numbers_without_closed_form() {
    // the inner limit depends on the outer variable
    close(
        "integrate(integrate(exp(-x*y)*sin(x + y^2), x, 0, y), y, 0, 2)",
        0.41053838954434796,
        1e-10,
    );
    // skewed cells: 1/r with a cross term, singular where the cells meet
    // a 4-fold with a cross term now has a closed form too (see skewed_cells_in_closed_form)
    close(
        "P = integrate(integrate(integrate(integrate(1/sqrt((x - u)^2 + (y - v)^2 + (x - u)*(y - v)/2), x, 0, 1), u, 0, 1), y, 0, 1), v, 0, 1); eval(P)",
        3.0089601197949797,
        1e-12,
    );
    close(
        "integrate(integrate(integrate(integrate(integrate(integrate(1/sqrt((x - u)^2 + (y - v)^2 + (z - r)^2 + (x - u)*(y - v)/2), x, 0, 3), u, 0, 3), y, 0, 1), v, 0, 1), z, 0, 1/2), r, 0, 1/2)",
        3.04274431968874,
        1e-9,
    );
}

#[test]
fn inner_variables_are_real_on_a_real_interval() {
    // y in [0, b] is real and positive inside, so d^2 + y^2 > 0
    assert_eq!(
        one("assume(a > 0); assume(b > 0); assume(d > 0); integrate(asinh(a/y), y, 0, b)"),
        "a*asinh(b/a)+b*asinh(a/b)"
    );
    // the assumption ends with the integral
    assert_eq!(
        one("integrate(integrate(1, x, 0, y), y, 0, 1); sqrt(y^2)"),
        one("sqrt(y^2)")
    );
}

#[test]
fn logs_of_a_root_by_parts() {
    // d/dt log(2s + t + 2R) = 1/t - s/(t R), R = sqrt(s^2 + s t + t^2): rationalized first
    let r =
        one("assume(s > 0); assume(t > 0); integrate(t*log(2*s + t + 2*sqrt(s^2 + s*t + t^2)), t)");
    assert!(!r.contains("ERROR"), "{}", r);
}

#[test]
fn skewed_cells_in_closed_form() {
    // two unit cells sheared by 60 degrees: the kernel has a cross term, and the corner sum
    // takes it with the sign of each difference
    let p = "integrate(integrate(integrate(integrate(1/sqrt((x - u)^2 + (y - v)^2 + (x - u)*(y - v)), x, 0, 1), u, 0, 1), y, 0, 1), v, 0, 1)";
    let r = one(p);
    assert!(
        !r.contains("ERROR") && !r.contains('.') && r.contains("log"),
        "{}",
        r
    );
    close(&format!("P = {p}; eval(P)"), 3.13417403211271, 1e-12);
}

#[test]
fn nintegrate_nests() {
    // nintegrate inside nintegrate: numbers only, no closed form tried
    close(
        "nintegrate(nintegrate(1/sqrt((x - u)^2 + 1), x, 0, 3), u, 0, 3)",
        6.586123435055641,
        1e-12,
    );
    // the skewed 60 degree cell with itself (exact: 2(1-sqrt3)/3 + log(3)/2 + (7/3)log(2+sqrt3))
    close(
        "nintegrate(nintegrate(nintegrate(nintegrate(1/sqrt((x - u)^2 + (y - v)^2 + (x - u)*(y - v)), x, 0, 1), u, 0, 1), y, 0, 1), v, 0, 1)",
        3.13417403211271,
        1e-10,
    );
    // an inner limit that depends on the outer variable
    close(
        "nintegrate(nintegrate(exp(-x*y)*sin(x + y^2), x, 0, y), y, 0, 2)",
        0.41053838954434796,
        1e-10,
    );
}
