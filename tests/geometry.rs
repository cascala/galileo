//! End-to-end checks for differential geometry, plots and the kernel protocol.

use galileo_rs::display::{Shown, shown};
use galileo_rs::eval::Session;
use galileo_rs::kernel;

/// Run a program and return the text of every non-quiet result
fn run(code: &str) -> String {
    let mut s = Session::tidy();
    let mut out = vec![];
    for (r, quiet) in s.run_quiet(code) {
        match r {
            Ok(o) if !quiet => match shown(&o) {
                Shown::Rich(b) => out.push(b[0].1.clone()),
                Shown::Text(t) => out.push(t),
                Shown::Nothing => {}
            },
            Ok(_) => {}
            Err(e) => out.push(format!("ERROR {}", e)),
        }
    }
    out.join("\n")
}

#[test]
fn schwarzschild() {
    let out = run(
        "S = metric.schwarzschild;\nchristoffel(S)[1,0,0]\nriccitensor(S)\nkretschmann(S)",
    );
    assert!(out.contains("r_s*(r-r_s)/(2*r^3)"), "{}", out);
    assert!(out.contains("[0, 0, 0, 0;\n 0, 0, 0, 0;\n 0, 0, 0, 0;\n 0, 0, 0, 0]"), "{}", out);
    assert!(out.contains("12*r_s^2/r^6"), "{}", out);
}

#[test]
fn sphere_and_torus() {
    assert_eq!(run("gausscurvature(metric.sphere2)"), "1/r^2");
    let out = run("T = inducedmetric([(R+a*cos(u))*cos(v) (R+a*cos(u))*sin(v) a*sin(u)], [u v])");
    assert!(out.contains("(R+a*cos(u))^2*dv^2"), "{}", out);
}

#[test]
fn undefined_functions() {
    assert_eq!(run("deriv(a(t)^2, t)"), "2*a(t)*d(a, t)");
    let out = run("F = metric([t x], [-1 0; 0 a(t)^2]);\nricciscalar(F)");
    assert!(out.contains("d(a, t, 2)"), "{}", out);
    assert!(run("foo(1)").starts_with("ERROR"));
}

#[test]
fn kerr_is_vacuum() {
    let out = run(concat!(
        "S = r^2 + a^2*cos(theta)^2;\nD = r^2 - 2*M*r + a^2;\n",
        "K = metric([t r theta phi], [-(1-2*M*r/S) 0 0 -2*M*a*r*sin(theta)^2/S; 0 S/D 0 0; 0 0 S 0; ",
        "-2*M*a*r*sin(theta)^2/S 0 0 (r^2+a^2+2*M*a^2*r*sin(theta)^2/S)*sin(theta)^2]);\n",
        "riccitensor(K)"
    ));
    assert!(out.ends_with("[0, 0, 0, 0;\n 0, 0, 0, 0;\n 0, 0, 0, 0;\n 0, 0, 0, 0]"), "{}", out);
}

/// Tensors print as Galileo values (a matrix, or a list of matrices) that read back as
/// the same components; the listing of the non-zero components is a note
#[test]
fn tensors_are_values() {
    let g = "g = metric([r phi], [1 0; 0 r^2]);\n";
    assert_eq!(run(&format!("{}christoffel(g)", g)), "{[0,  0;\n  0, -r],\n [  0, 1/r;\n  1/r,   0]}");
    assert_eq!(run(&format!("{}C = christoffel(g);\nC[1,0,1]", g)), "1/r");
    assert_eq!(run(&format!("{}C = {{[0,  0; 0, -r], [  0, 1/r; 1/r,   0]}};\nC[1][0,1]", g)), "1/r");
    assert_eq!(
        run("riccitensor(metric.sphere2)"),
        "[1,            0;\n 0, sin(theta)^2]"
    );
    assert_eq!(run("R = riemann(metric.sphere2);\nR[1,0,0,1]"), "-1");
}

/// A metric prints as the call that builds it, from its line element, and reads back
#[test]
fn metrics_read_back() {
    assert_eq!(run("metric([r phi], dr^2 + r^2*dphi^2)"), "metric([r, phi], dr^2 + r^2*dphi^2)");
    assert_eq!(run("metric([r phi], [1 0; 0 r^2])"), "metric([r, phi], dr^2 + r^2*dphi^2)");
    assert_eq!(run("metric.schwarzschild"), "metric.schwarzschild");
    assert_eq!(run("h = metric([t x], -dt^2 + 2*q*dt*dx + dx^2);\nh[0,1]"), "q");
    assert_eq!(run("h = metric([t x], -dt^2 + 2*q*dt*dx + dx^2)"), "metric([t, x], -dt^2 + 2*q*dt*dx + dx^2)");
    assert!(run("metric([t x], dt^2 + dx)").starts_with("ERROR"));
    assert_eq!(run("r = 5; dr = 2;\nmetric([r phi], dr^2 + r^2*dphi^2)"), "metric([r, phi], dr^2 + r^2*dphi^2)");
    assert_eq!(run("ds2(metric.polar)"), "dr^2+r^2*dphi^2");
    assert_eq!(run("coords(metric.sphere2)"), "[theta, phi]");
    assert_eq!(run("g = metric.polar;\nmetric(coords(g), ds2(g)) == metric([r phi], dr^2 + r^2*dphi^2)"), "true");
}

#[test]
fn geodesics_and_nonzero() {
    assert_eq!(
        run("geodesics(metric.polar)"),
        "[d(r, s, 2) == r*d(phi, s)^2, d(phi, s, 2) == -2*d(phi, s)*d(r, s)/r]"
    );
    assert_eq!(run("geodesics(metric.polar, tau)[1]"), "d(phi, tau, 2) == -2*d(phi, tau)*d(r, tau)/r");
    assert_eq!(
        run("nonzero(christoffel(metric.polar))"),
        "[  r, phi, phi,  -r;\n phi,   r, phi, 1/r;\n phi, phi,   r, 1/r]"
    );
    assert_eq!(
        run("nonzero(riemann(metric.sphere2), independent)"),
        "[theta,   phi, theta, phi, sin(theta)^2;\n   phi, theta, theta, phi,           -1]"
    );
    assert_eq!(run("nonzero(riemann(metric.polar))"), "[]");
    assert_eq!(run("nonzero(metric.polar)"), "[  r,   r,   1;\n phi, phi, r^2]");
}

#[test]
fn ode_and_plots() {
    let x = run("odesolve([y], [y], t, [1], 0, 1)")
        .parse::<f64>()
        .unwrap();
    assert!((x - std::f64::consts::E).abs() < 1e-6);
    let mut s = Session::tidy();
    let rs = s.run_quiet("plot(sin(x), x, 0, 2*pi)");
    let Ok(o) = &rs[0].0 else { panic!() };
    let Shown::Rich(b) = shown(o) else {
        panic!("no figure")
    };
    let kinds: Vec<&str> = b.iter().map(|(k, _)| *k).collect();
    assert_eq!(
        kinds,
        [
            "text/plain",
            "image/svg+xml",
            "application/vnd.plotly.v1+json"
        ]
    );
}

#[test]
fn kernel_protocol() {
    let mut s = Session::tidy();
    let r = kernel::execute(&mut s, "x = 3;\nx^2");
    assert_eq!(r, r#"{"outputs":[{"text":"9"}],"error":null}"#);
    let r = kernel::execute(&mut s, "1 +");
    assert!(r.contains(r#""ename":"SyntaxError""#), "{}", r);
    let r = kernel::complete(&s, "christ", 6);
    assert!(
        r.contains(r#""christoffel""#) && r.contains(r#""start":0,"end":6"#),
        "{}",
        r
    );
    assert!(kernel::inspect("riccitensor(", 12).contains(r#""found":true"#));
}
