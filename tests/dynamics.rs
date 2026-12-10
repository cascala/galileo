//! Tools for dynamical systems, added for the double pendulum lesson: crossings
//! (Poincaré sections, first flip times), the largest Lyapunov exponent, heatmap
//! and the animated linkage.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn one(code: &str) -> String {
    let mut s = Session::new();
    s.set("explain", galileo_rs::Expr::Str("off".into()));
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v)
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" ")
                .replace("[ ", "["),
            Ok(Output::Nothing) => String::new(),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

fn num(code: &str) -> f64 {
    let s = one(code);
    s.parse().unwrap_or_else(|_| panic!("{} gave {}", code, s))
}

#[test]
fn crossings_of_the_harmonic_oscillator() {
    // x = cos t crosses zero going up at t = 3 pi / 2 + 2 pi k
    let t1 = num("c = crossings([v, -x], [x v], t, [1 0], 0, 20, x); c(1, 1)");
    assert!((t1 - 1.5 * std::f64::consts::PI).abs() < 1e-9, "{}", t1);
    assert_eq!(
        num("c = crossings([v, -x], [x v], t, [1 0], 0, 20, x); size(c)(1)"),
        3.0
    );
    // at the crossing x is zero and v = 1
    assert!(num("c = crossings([v, -x], [x v], t, [1 0], 0, 20, x); c(1, 2)").abs() < 1e-9);
    assert!((num("c = crossings([v, -x], [x v], t, [1 0], 0, 20, x); c(1, 3)") - 1.0).abs() < 1e-9);
    // the count stops the search
    assert_eq!(
        num("c = crossings([v, -x], [x v], t, [1 0], 0, 20, x, 1); size(c)(1)"),
        1.0
    );
    // none: the empty matrix
    assert_eq!(
        one("crossings([v, -x], [x v], t, [1 0], 0, 20, x - 5)"),
        "[]"
    );
    // a condition in t
    let t2 = num("c = crossings([1], [x], t, [0], 0, 10, t - 2.5); c(1, 1)");
    assert!((t2 - 2.5).abs() < 1e-9, "{}", t2);
}

#[test]
fn crossings_errors() {
    assert!(one("crossings([v, -x], [x v], t, [1 0], 0, 20, x + k)").starts_with("ERROR"));
    assert!(one("crossings([v, -x], [x v], t, [1 0], 20, 0, x)").starts_with("ERROR"));
    assert!(one("crossings([v, -x], [x v], t, [1], 0, 20, x)").starts_with("ERROR"));
}

#[test]
fn lyapunov_exponents() {
    // a linear system: the exponent is the largest eigenvalue
    let l = num("lyapunov([2*x, -y], [x y], t, [1 1], 0, 50)");
    assert!((l - 2.0).abs() < 0.01, "{}", l);
    // the harmonic oscillator is regular
    let l = num("lyapunov([v, -x], [x v], t, [1 0], 0, 50)");
    assert!(l.abs() < 0.05, "{}", l);
    // the Lorenz system: about 0.9
    let l = num("lyapunov([10*(y - x), x*(28 - z) - y, x*y - 8/3*z], [x y z], t, [1 1 1], 0, 200)");
    assert!((l - 0.9).abs() < 0.1, "{}", l);
}

#[test]
fn double_pendulum_is_chaotic_at_high_energy_only() {
    let setup = "g = 9.81; A = (-3*g*sin(a) - g*sin(a - 2*b) - 2*sin(a - b)*(v^2 + w^2*cos(a - b))) / (3 - cos(2*a - 2*b)); \
                 B = (2*sin(a - b)*(2*w^2 + 2*g*cos(a) + v^2*cos(a - b))) / (3 - cos(2*a - 2*b));";
    let hi = num(&format!(
        "{} lyapunov([w, v, A, B], [a, b, w, v], t, [2, 2, 0, 0], 0, 100)",
        setup
    ));
    assert!(hi > 1.0, "{}", hi);
    let lo = num(&format!(
        "{} lyapunov([w, v, A, B], [a, b, w, v], t, [0.1, 0.1, 0, 0], 0, 100)",
        setup
    ));
    assert!(lo.abs() < 0.05, "{}", lo);
}

#[test]
fn heatmap_and_linkage_are_plots() {
    assert!(one("heatmap([1, 2; 3, 4])").contains("from 1 (blue) to 4 (red)"));
    assert!(one("heatmap([1, 2; 3, 4], 0, 1, 0, 1)").contains("from 1 (blue) to 4 (red)"));
    assert!(one("heatmap(5)").starts_with("ERROR"));
    assert!(one("animate([0, 0, 0; 1, 0, -1], [0, 0, 0; -1, -1, -1])").contains("the linkage"));
    assert!(one("animate([0, 0; 1, 0], [0, 0, 0; -1, -1, -1])").starts_with("ERROR"));
}
