//! Two traps found while writing the chemistry lessons: a `function` whose loop
//! runs on a variable without a value (plot, fsolve) built a formula that
//! doubled every round and never finished; and an unknown named e in a stored
//! expression had silently become Euler's number.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;
use std::time::Instant;

fn one(code: &str) -> String {
    let mut s = Session::new();
    s.set("explain", galileo_rs::Expr::Str("off".into()));
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
            Ok(Output::Nothing) => String::new(),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

const OSC: &str =
    "function x = osc(t, n)\n  x = 0.3;\n  for i = 1:n\n    x = x + 0.1*cos(x*t);\n  end\nend\n";

fn osc(t: f64, n: usize) -> f64 {
    let mut x = 0.3;
    for _ in 0..n {
        x += 0.1 * (x * t).cos();
    }
    x
}

#[test]
fn loop_of_decimals_gives_a_number() {
    let r = one(&format!("{}osc(0.5, 30)", OSC));
    let v: f64 = r.parse().unwrap_or_else(|_| panic!("{}", r));
    assert!((v - osc(0.5, 30)).abs() < 1e-12, "{}", r);
}

#[test]
fn plot_runs_a_growing_loop_point_by_point() {
    let start = Instant::now();
    let r = one(&format!("{}p = plot(osc(t, 30), t, 0, 1); size(p)", OSC));
    assert!(!r.starts_with("ERROR"), "{}", r);
    assert!(start.elapsed().as_secs() < 20);
}

#[test]
fn fsolve_runs_a_growing_loop_point_by_point() {
    let r = one(&format!("{}fsolve(osc(t, 30) == 2.5, t, 0.4)", OSC));
    let t: f64 = r.parse().unwrap_or_else(|_| panic!("{}", r));
    assert!((osc(t, 30) - 2.5).abs() < 1e-9, "{}", r);
}

#[test]
fn table_of_a_growing_loop() {
    let r = one(&format!("{}table(osc(t, 30), t, [0, 1])", OSC));
    assert!(r.starts_with("[3.3"), "{}", r);
}

#[test]
fn loops_that_stay_small_stay_symbolic() {
    let code = "function y = series(x, n)\n  y = 0;\n  for k = 0:n\n    y = y + x^k/factorial(k);\n  end\nend\n";
    assert_eq!(one(&format!("{}series(x, 3)", code)), "x^3/6+x^2/2+x+1");
    let r = one(&format!("{}fsolve(series(x, 6) == 2, x, 1)", code));
    assert!(r.starts_with("0.6931"), "{}", r);
}

#[test]
fn stored_e_with_unknown_e_is_an_error() {
    let r = one("rhs = [-e*s, e*s - 0.5*e]; odesolve(rhs, [s e], t, [1 0.5], 0, 2)");
    assert!(
        r.starts_with("ERROR") && r.contains("Euler's number") && r.contains("rhs"),
        "{}",
        r
    );
    let r = one("f = e^2 - 2; fsolve(f, e, 1)");
    assert!(r.contains("Euler's number"), "{}", r);
}

#[test]
fn e_typed_as_an_unknown_still_works() {
    assert_eq!(one("solve(e + 2 == 5, e)"), "3");
    let r = one("odesolve([-e*s, e*s - 0.5*e], [s e], t, [1 0.5], 0, 2)");
    assert!(r.starts_with("[0.29255"), "{}", r);
    // a stored exp(-t) is Euler's number on purpose, not the unknown
    assert_eq!(
        one("h = exp(-t); dsolve(d(y, t) == h - y, y, t)").contains("ERROR"),
        false
    );
    let r = one("h = exp(-t); odesolve([h - e], [e], t, [0], 0, 1)");
    assert!(r.starts_with("0.367"), "{}", r);
}
