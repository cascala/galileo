//! Control and signals: the engine fixes found while writing the control and
//! signal processing lessons, and the control toolbox. Each test is a case that
//! once failed or gave a wrong or unreadable answer.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn one(code: &str) -> String {
    let mut s = Session::new();
    s.set("explain", galileo_rs::Expr::Str("off".into()));
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            // matrices on one line: [1, 2; 3, 4]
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

/// the number a result shows
fn num(code: &str) -> f64 {
    let s = one(code);
    s.parse().unwrap_or_else(|_| panic!("{} gave {}", code, s))
}

#[test]
fn eig_of_decimal_matrices_is_numeric() {
    // a float matrix (from eval) gets numbers, not radicals with decimals mixed in
    assert_eq!(
        one("eig(eval([0.9135 0.1594; -0.7971 0.5947]))"),
        "[0.7541-0.31882499901983846*i, 0.7541+0.31882499901983846*i]"
    );
    assert_eq!(
        one("eig(eval([0 1 0; 0 0 1; -6.5 -11 -6]))"),
        "[-3.1914878839531156, -1.4042560580234418-0.25442588941636873*i, -1.4042560580234418+0.25442588941636873*i]"
    );
    assert_eq!(
        one("eig(eval([0 1 0; 0 0 1; -6 -11 -6]))"),
        "[-3.0, -2.0, -1.0]"
    );
    // from a matrix exponential at a time step
    assert_eq!(
        one("A = [0 1; -4 -1]; eig(eval(expm(A, 0.2)))"),
        "[0.8378186666795-0.34174644817737254*i, 0.8378186666795+0.34174644817737254*i]"
    );
}

#[test]
fn eig_lists_repeated_eigenvalues() {
    assert_eq!(one("eig([2 0; 0 2])"), "[2, 2]");
    assert_eq!(one("eig([1 1; 0 1])"), "[1, 1]");
    assert_eq!(one("eig([2 0 0; 0 2 0; 0 0 3])"), "[2, 2, 3]");
    assert_eq!(one("eig(eval([2 1; 0 2]))"), "[2.0, 2.0]");
}

#[test]
fn polynomial_roots_with_decimals_are_numeric() {
    let r = one("solve(x^3 + 2.5*x^2 + 3*x + 1 == 0, x)");
    assert!(!r.contains("sqrt") && !r.contains("^(1/3)"), "{}", r);
}

#[test]
fn laplace_takes_a_bare_unknown_function() {
    assert_eq!(one("laplace(2*d(y, t) + y, t, s)"), "2*s*Y(s)+Y(s)-2*y(0)");
    assert_eq!(
        one("laplace(2*d(y, t) + y(t), t, s)"),
        "2*s*Y(s)+Y(s)-2*y(0)"
    );
}

#[test]
fn ilaplace_with_cubic_denominators_and_decimals() {
    // an irreducible cubic: poles found numerically
    let f = one("ilaplace(1/(s^3 + 2*s^2 + 3*s + 1), s, t)");
    assert!(
        f.contains("exp(-0.430159709002*t)") && f.contains("sin(1.30714127868*t)"),
        "{}",
        f
    );
    // check against the transfer function: f(0) = 0, f'(0) = 0, f''(0) = 1
    assert!(num("f = ilaplace(1/(s^3 + 2*s^2 + 3*s + 1), s, t); eval(subs(f, t, 0))").abs() < 1e-9);
    assert!(
        (num("f = ilaplace(1/(s^3 + 2*s^2 + 3*s + 1), s, t); eval(subs(d(f, t, 2), t, 0))") - 1.0)
            .abs()
            < 1e-9
    );
    // a step into a closed loop with a cubic: settles at the dc gain
    assert!(
        (num("y = ilaplace(10/(s*(s^3 + 3*s^2 + 3*s + 11)), s, t); eval(subs(y, t, 0))")).abs()
            < 1e-9
    );
    // decimal coefficients
    assert_eq!(
        one("ilaplace(1/(s^2 + eval(sqrt(2))*s + 1), s, t)"),
        "1.41421356237*exp(-0.707106781187*t)*sin(0.707106781187*t)"
    );
    // repeated poles still exact
    assert_eq!(
        one("ilaplace(1/((s + 1)^2*(s + 2)), s, t)"),
        "exp(-t)*t-exp(-t)+exp(-2*t)"
    );
}

#[test]
fn expm_with_a_value_and_real_forms() {
    // T has a value: e^(A T) at that time, not e^(A t) with a symbol T
    assert_eq!(one("T = 1/5; expm([0 1; 0 0], T)"), "[1, 1/5; 0, 1]");
    assert_eq!(
        one("T = 0.1; eval(expm([0 1; -4 -1], T))"),
        "[0.98071430816, 0.094529537787; -0.378118151148, 0.886184770373]"
    );
    // complex eigenvalues with an irrational imaginary part: cos and sin, no i
    let e = one("expm([0 1; -4 -1], t)");
    assert!(!e.contains('i') || !e.contains("*i"), "{}", e);
    assert!(e.contains("cos(sqrt(15)*t/2)"), "{}", e);
    // eigenvalues with no exact form
    let e = one("expm([0 1 0; 0 0 1; -1 -2 -3], t)");
    assert!(!e.starts_with("ERROR") && !e.contains("*i"), "{}", e);
}

#[test]
fn max_min_and_if_wait_for_numbers() {
    assert_eq!(one("f = max(x, 0); subs(f, x, -2)"), "0");
    assert_eq!(one("f = max(x, 0); subs(f, x, 3)"), "3");
    assert_eq!(
        one("g(x) := if(x < 1, x, 2 - x); g(t)"),
        "if(t < 1, t, 2-t)"
    );
    assert_eq!(one("g(x) := if(x < 1, x, 2 - x); g(1.5)"), "0.5");
    assert!(!one("plot(max(sin(x), 0), x, 0, 10)").starts_with("ERROR"));
    assert!(!one("plot(if(x < 1, x, 1), x, 0, 2)").starts_with("ERROR"));
    // in an ODE right-hand side: dy/dt = -1 while y > 0.5, then 0
    let p = one("P = odedata(if(y > 0.5, -1, 0), y, t, 1, 0, 1, 5); P(6, 2)");
    assert!((p.parse::<f64>().unwrap() - 0.5).abs() < 1e-6, "{}", p);
    let p = one("P = odedata(-max(y, 0.5), y, t, 1, 0, 1, 5); P(2, 2)");
    assert!(
        (p.parse::<f64>().unwrap() - (-0.2f64).exp()).abs() < 1e-6,
        "{}",
        p
    );
}

#[test]
fn eval_rounds_negative_imaginary_parts() {
    assert_eq!(one("eval(-1.2 - 3.8157568*i, 3)"), "-1.20-3.82*i");
    assert_eq!(one("eval(-1.2 + 3.8157568*i, 3)"), "-1.20+3.82*i");
}

#[test]
fn user_function_values_are_simplified() {
    assert_eq!(one("L(s) := 30/(s*(s + 1)*(s + 5)); L(i*sqrt(5))"), "-1");
}

#[test]
fn a_one_entry_matrix_can_be_indexed() {
    assert_eq!(one("v = [5]; v(1)"), "5");
    assert_eq!(one("v = [5]; v(1, 1)"), "5");
    assert!(one("v = [5]; v(2)").starts_with("ERROR"));
}

#[test]
fn equality_with_a_number_goes_entry_by_entry() {
    assert_eq!(one("[1 3 2 3] == 3"), "[0, 1, 0, 1]");
    assert_eq!(one("3 == [1 3]"), "[0, 1]");
    assert_eq!(one("[1 2] == [1 2]"), "true");
}

#[test]
fn float_noise_is_not_shown() {
    assert_eq!(one("0.1*1.0 + 0.2"), "0.3");
    assert_eq!(one("1.0 - 0.1424"), "0.8576");
    assert_eq!(one("seed(7)"), "");
    // genuine digits stay
    assert_eq!(one("eval(1/3)"), "0.3333333333333333");
}

#[test]
fn logarithms_to_a_base() {
    assert_eq!(one("log10(1000)"), "3");
    assert_eq!(one("log(8, 2)"), "3");
    assert_eq!(one("log2(1/4)"), "-2");
    assert!((num("eval(log10(2))") - 2f64.log10()).abs() < 1e-15);
}

#[test]
fn matrices_grow_from_empty() {
    assert_eq!(
        one("pts = []; pts = [pts; 1 2]; pts = [pts; 3 4]; pts"),
        "[1, 2; 3, 4]"
    );
    assert!(one("[1 2; 3]").starts_with("ERROR"));
}

#[test]
fn polynomial_roots_and_coefficients() {
    assert_eq!(
        one("polyroots(s^3 + 2*s^2 + 3*s + 1, s)"),
        "[-0.4301597090019468, -0.7849201454990267-1.3071412786820455*i, -0.7849201454990267+1.3071412786820455*i]"
    );
    assert_eq!(one("polyroots([1 -3 3 -1])"), "[1.0, 1.0, 1.0]");
    assert_eq!(one("polyroots([1 0 -2 0 1])"), "[-1.0, -1.0, 1.0, 1.0]");
    assert_eq!(
        one("polyroots(expand((x - 1)^3*(x + 2)^2*(x^2 + 1)), x)"),
        "[-2.0, -2.0, 1.0, 1.0, 1.0, -i, i]"
    );
    assert_eq!(one("polycoeffs(3*s^2 - 1/2, s)"), "[3, 0, -1/2]");
    assert_eq!(
        one("eig(eval([0 1 0 0; 0 0 1 0; 0 0 0 1; -1 0 2 0]))"),
        "[-1.0, -1.0, 1.0, 1.0]"
    );
}

#[test]
fn digital_filters_and_phases() {
    assert_eq!(
        one("dfilter([1 1]/2, 1, [1 2 3 4])"),
        "[1/2, 3/2, 5/2, 7/2]"
    );
    assert_eq!(one("dfilter(1, [1 -1/2], [1 0 0 0])"), "[1, 1/2, 1/4, 1/8]");
    assert_eq!(
        one("dfilter(1, [1 -0.5], eval([1 0 0 0]))"),
        "[1.0, 0.5, 0.25, 0.125]"
    );
    assert_eq!(one("unwrap([170 -170 -150], 360)"), "[170.0, 190.0, 210.0]");
    assert_eq!(one("argmax([3 9 2 9])"), "2");
    assert_eq!(one("argmin([3 9 2 9])"), "3");
}

#[test]
fn z_transform_shifts() {
    assert_eq!(
        one("ztrans(y(n + 1) - 0.5*y(n), n, z)"),
        "z*Y(z)-z*y(0)-0.5*Y(z)"
    );
    assert_eq!(one("ztrans(heaviside(n - 2), n, z)"), "1/(z*(z-1))");
    assert_eq!(one("ztrans(y(n - 1), n, z)"), "Y(z)/z");
}

#[test]
fn convolution_with_steps_and_pulses() {
    assert_eq!(
        one("conv(exp(-t/2), heaviside(t - 3), t)"),
        "2*heaviside(t-3)*(1-exp((3-t)/2))"
    );
    assert!(!one("conv(exp(-t), heaviside(t) - heaviside(t - 1), t)").starts_with("ERROR"));
}

#[test]
fn minimize_a_function_that_needs_numbers() {
    // the function runs a simulation, so it only has a value for numbers
    let code = "function J = cost(k)\n  P = odedata(-k*y, y, t, 1, 0, 1, 10);\n  J = (P(11, 2) - 0.5)^2;\nend\nminimize(cost(k), [k], [1])";
    let k = num(code);
    assert!((k - 2f64.ln()).abs() < 1e-4, "{}", k);
}

#[test]
fn step_and_impulse_responses() {
    assert_eq!(one("step(1/(s + 1), s, t)"), "1-exp(-t)");
    assert_eq!(
        one("impulse(1/(s^2 + 2*s + 5), s, t)"),
        "exp(-t)*sin(2*t)/2"
    );
    // a delay shifts the response
    assert_eq!(
        one("step(exp(-2*s)/(s + 1), s, t)"),
        "heaviside(t-2)*(1-exp(-(t-2)))"
    );
    // a cubic closed loop: settles at the dc gain 10/11
    assert!((num("y = step(10/(s^3 + 3*s^2 + 3*s + 11), s, t); eval(subs(y, t, 0))")).abs() < 1e-9);
}

#[test]
fn state_space_to_transfer_function() {
    assert_eq!(
        one("tf([0 1; -2 -3], [0; 1], [1 0], 0, s)"),
        "1/(s^2+3*s+2)"
    );
    assert_eq!(one("pade(T, s, 1)"), "(1-T*s/2)/(T*s/2+1)");
}

#[test]
fn stability_margins() {
    // L = 10/(s (s+1) (s+5)): phase crossover at sqrt(5), gain margin 3
    assert_eq!(one("m = margin(10/(s*(s + 1)*(s + 5)), s); m.gm"), "3.0");
    assert_eq!(
        one("m = margin(10/(s*(s + 1)*(s + 5)), s); m.wpc"),
        "2.236067977"
    );
    assert_eq!(
        one("m = margin(10/(s*(s + 1)*(s + 5)), s); m.pm"),
        "25.38982282"
    );
    // on the edge of stability
    assert_eq!(one("m = margin(30/(s*(s + 1)*(s + 5)), s); m.gm"), "1.0");
    // never crosses -180: infinite gain margin
    assert_eq!(one("m = margin(1/(s + 1), s); m.gm"), "Inf");
    // a delay lowers the phase margin
    let pm = num("m = margin(3*exp(-0.5*s)/(s + 1), s); m.pm");
    assert!((pm - 28.4427468).abs() < 1e-5, "{}", pm);
}

#[test]
fn pole_placement_and_lqr() {
    assert_eq!(one("place([0 1; 0 0], [0; 1], [-2 -3])"), "[6, 5]");
    assert_eq!(one("place([0 1; 0 0], [0; 1], [-1+i, -1-i])"), "[2, 2]");
    assert_eq!(
        one("K = place([0 1; 0 0], [0; 1], [-2 -3]); eig([0 1; 0 0] - [0; 1]*K)"),
        "[-2, -3]"
    );
    assert!(one("place([1 0; 0 2], [1; 0], [-1 -2])").contains("not controllable"));
    // double integrator with Q = I, R = 1: K = [1, sqrt(3)]
    assert_eq!(
        one("lqr([0 1; 0 0], [0; 1], eye(2), 1)"),
        "[1.0, 1.732050808]"
    );
}

#[test]
fn discretization() {
    assert_eq!(
        one("c2d(1/(s + 1), s, z, 1/2)"),
        "(sqrt(e)-1)/(sqrt(e)*z-1)"
    );
    assert_eq!(
        one("c2d(1/(s + 1), s, z, 1/2, \"tustin\")"),
        "(z+1)/(5*z-3)"
    );
}

#[test]
fn control_plots() {
    use galileo_rs::expr::{Expr, Obj};
    let mut s = Session::new();
    let fig = |s: &mut Session, code: &str| -> galileo_rs::plot::Figure {
        match s.run(code).pop().unwrap().unwrap() {
            Output::Value(Expr::Obj(o)) => match &*o {
                Obj::Figure(f) => f.clone(),
                _ => panic!("{} is not a 2D plot", code),
            },
            other => panic!("{} gave {:?}", code, other),
        }
    };
    let b = fig(&mut s, "bode(10/(s*(s + 1)*(s + 5)), s)");
    assert!(b.log_x && b.below.len() == 1 && b.below[0].log_x);
    // the gain at w = 0.01 is about 46 dB, the phase starts at -90 and ends at -270 degrees
    let (x0, m0) = b.series[0].points[0];
    assert!(
        (x0 - (-2.0)).abs() < 1e-9 && (m0 - 46.0).abs() < 0.1,
        "{} {}",
        x0,
        m0
    );
    let ph = &b.below[0].series[0].points;
    assert!((ph[0].1 + 90.0).abs() < 1.0 && (ph[ph.len() - 1].1 + 270.0).abs() < 1.0);
    assert!(b.svg().contains("1000"));
    let n = fig(&mut s, "nyquist(10/((s + 1)*(s + 2)*(s + 3)), s)");
    assert_eq!(n.series.len(), 3);
    assert_eq!(n.series[2].points, vec![(-1.0, 0.0)]);
    let r = fig(&mut s, "rlocus(1/(s*(s + 1)*(s + 5)), s)");
    // three branches, then the poles
    assert_eq!(r.series.iter().filter(|x| !x.markers).count(), 3);
    let l = fig(&mut s, "lineplot([3 1 2], [9 1 4])");
    assert!(!l.series[0].markers && l.series[0].points == vec![(1.0, 1.0), (2.0, 4.0), (3.0, 9.0)]);
    let g = fig(&mut s, "logy(plot(exp(x), x, 0, 10))");
    assert!(g.log_y && (g.series[0].points[0].1).abs() < 1e-9);
    let w = fig(&mut s, "window(logx(plot(x, x, 1, 100)), 1, 100, 0, 100)");
    assert_eq!(w.window, Some((0.0, 2.0, 0.0, 100.0)));
    // sketch: a drawing with equal scales and no axes; a log axis is refused
    let k = fig(
        &mut s,
        "sketch(show(polyline([0 4 0 0], [0 0 3 0]), text([2 1], \"a\")))",
    );
    assert!(
        k.equal_aspect
            && !k.axes
            && k.notes.len() == 1
            && !k.svg().contains("<line class=\"grid\"")
    );
    assert!(
        s.run("sketch(logx(plot(x, x, 1, 100)))")
            .pop()
            .unwrap()
            .is_err()
    );
    assert!(s.run("sketch(3)").pop().unwrap().is_err());
}

#[test]
fn delay_equations_by_the_method_of_steps() {
    // y' = -y(t - 1), y = 1 before 0: y = 1 - t, then -(u - u^2/2), ... y(3) = -1/6
    assert!((num("odesolve([-y(t - 1)], [y], t, [1], 0, 3)") + 1.0 / 6.0).abs() < 1e-9);
    // a history that is a function of t: y = 1 - t before 0 gives y(1) = -1/2
    assert!((num("odesolve([-y(t - 1)], [y], t, [1 - t], 0, 1)") + 0.5).abs() < 1e-9);
    // the delay may be a variable with a value; y(t) is the current value
    assert!((num("Td = 1; odesolve([-y(t - Td)], [y], t, [1], 0, 2)") + 0.5).abs() < 1e-9);
    assert!((num("odesolve([-y(t)], [y], t, [1], 0, 1)") - (-1.0f64).exp()).abs() < 1e-9);
    // a whole table, and a system where one unknown reads another's past
    assert_eq!(
        one("r = odedata([-y(t - 1)], [y], t, [1], 0, 2, 2); eval(r(3, 2), 6)"),
        "-0.500000"
    );
    assert!((num("r = odesolve([-a(t - 1), a], [a b], t, [1 0], 0, 1); r(2)") - 0.5).abs() < 1e-9);
    // delayed negative feedback: stable while gain*delay < pi/2, oscillating growth beyond
    assert!(num("odesolve([-y(t - 1)], [y], t, [1], 0, 40)").abs() < 1e-3);
    assert!(num("odesolve([-2*y(t - 1)], [y], t, [1], 0, 40)").abs() > 10.0);
    // mistakes are explained
    assert!(one("odesolve([y(t + 1)], [y], t, [1], 0, 1)").contains("reads the future"));
    assert!(
        one("odesolve([-y(t - 1)], [y], t, [1], 0, 1, \"stiff\")")
            .contains("doesn't take delayed terms")
    );
    assert!(one("odesolve([-y(t - 1, 2)], [y], t, [1], 0, 1)").contains("one argument"));
}
