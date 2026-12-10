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
    let out =
        run("S = metric.schwarzschild;\nchristoffel(S)[1,0,0]\nriccitensor(S)\nkretschmann(S)");
    assert!(out.contains("r_s*(r-r_s)/(2*r^3)"), "{}", out);
    assert!(
        out.contains("tensor(metric.schwarzschild, \"dd\", [0, 0, 0, 0;"),
        "{}",
        out
    );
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
        "nonzero(riccitensor(K))"
    ));
    assert_eq!(out, "[]");
}

/// Tensors print as Galileo values (a matrix, or a list of matrices) that read back as
/// the same components; the listing of the non-zero components is a note
#[test]
fn tensors_are_values() {
    let g = "g = metric([r phi], [1 0; 0 r^2]);\n";
    assert_eq!(
        run(&format!("{}christoffel(g)", g)),
        "{[0,  0;\n  0, -r],\n [  0, 1/r;\n  1/r,   0]}"
    );
    assert_eq!(run(&format!("{}C = christoffel(g);\nC[1,0,1]", g)), "1/r");
    assert_eq!(
        run(&format!(
            "{}C = {{[0,  0; 0, -r], [  0, 1/r; 1/r,   0]}};\nC[1][0,1]",
            g
        )),
        "1/r"
    );
    assert_eq!(
        run("riccitensor(metric.sphere2)"),
        "tensor(metric.sphere2, \"dd\", [1,            0;\n                              0, sin(theta)^2])"
    );
    assert_eq!(run("R = riemann(metric.sphere2);\nR[1,0,0,1]"), "-1");
}

/// A metric prints as the call that builds it, from its line element, and reads back
#[test]
fn metrics_read_back() {
    assert_eq!(
        run("metric([r phi], dr^2 + r^2*dphi^2)"),
        "metric([r, phi], dr^2 + r^2*dphi^2)"
    );
    assert_eq!(
        run("metric([r phi], [1 0; 0 r^2])"),
        "metric([r, phi], dr^2 + r^2*dphi^2)"
    );
    assert_eq!(run("metric.schwarzschild"), "metric.schwarzschild");
    assert_eq!(
        run("h = metric([t x], -dt^2 + 2*q*dt*dx + dx^2);\nh[0,1]"),
        "q"
    );
    assert_eq!(
        run("h = metric([t x], -dt^2 + 2*q*dt*dx + dx^2)"),
        "metric([t, x], -dt^2 + 2*q*dt*dx + dx^2)"
    );
    assert!(run("metric([t x], dt^2 + dx)").starts_with("ERROR"));
    assert_eq!(
        run("r = 5; dr = 2;\nmetric([r phi], dr^2 + r^2*dphi^2)"),
        "metric([r, phi], dr^2 + r^2*dphi^2)"
    );
    assert_eq!(run("ds2(metric.polar)"), "dr^2+r^2*dphi^2");
    assert_eq!(run("coords(metric.sphere2)"), "[theta, phi]");
    assert_eq!(
        run("g = metric.polar;\nmetric(coords(g), ds2(g)) == metric([r phi], dr^2 + r^2*dphi^2)"),
        "true"
    );
}

#[test]
fn geodesics_and_nonzero() {
    assert_eq!(
        run("geodesics(metric.polar)"),
        "[d(r, s, 2) == r*d(phi, s)^2, d(phi, s, 2) == -2*d(phi, s)*d(r, s)/r]"
    );
    assert_eq!(
        run("geodesics(metric.polar, tau)[1]"),
        "d(phi, tau, 2) == -2*d(phi, tau)*d(r, tau)/r"
    );
    assert_eq!(
        run("nonzero(christoffel(metric.polar))"),
        "[  r, phi, phi,  -r;\n phi,   r, phi, 1/r;\n phi, phi,   r, 1/r]"
    );
    assert_eq!(
        run("nonzero(riemann(metric.sphere2), independent)"),
        "[theta,   phi, theta, phi, sin(theta)^2;\n   phi, theta, theta, phi,           -1]"
    );
    assert_eq!(run("nonzero(riemann(metric.polar))"), "[]");
    assert_eq!(
        run("nonzero(metric.polar)"),
        "[  r,   r,   1;\n phi, phi, r^2]"
    );
}

/// Tensors carry their metric and index positions; the classic identities hold
#[test]
fn tensor_algebra() {
    let p = "g = metric.polar;\nv = tensor(g, \"u\", [1, 1/r]);\n";
    assert_eq!(
        run(&format!("{}v", p)),
        "tensor(metric.polar, \"u\", [1, 1/r])"
    );
    assert_eq!(
        run(&format!("{}lower(v, 0)", p)),
        "tensor(metric.polar, \"d\", [1, r])"
    );
    assert_eq!(
        run(&format!("{}contract(outer(v, lower(v, 0)), 0, 1)", p)),
        "2"
    );
    assert_eq!(
        run(&format!("{}2*v - v", p)),
        "tensor(metric.polar, \"u\", [1, 1/r])"
    );
    assert_eq!(
        run(&format!("{}nonzero(raise(lower(v, 0), 0) - v)", p)),
        "[]"
    );
    // what it prints reads back as the same tensor
    assert_eq!(
        run("T = tensor(metric.polar, \"udd\", {[0, 0; 0, -r], [0, 1/r; 1/r, 0]});\nT[1,0,1]"),
        "1/r"
    );
    assert_eq!(
        run("r = 3;\ntensor(metric.polar, \"u\", [r, 0])"),
        "tensor(metric.polar, \"u\", [r, 0])"
    );
    // the Ricci tensor is a contraction of the Riemann tensor, the Einstein tensor a combination
    let s = "S = metric.sphere2;\n";
    assert_eq!(
        run(&format!(
            "{}nonzero(contract(riemann(S), 0, 2) - riccitensor(S))",
            s
        )),
        "[]"
    );
    assert_eq!(
        run(&format!(
            "{}nonzero(riccitensor(S) - ricciscalar(S)/2*tensor(S) - einsteintensor(S))",
            s
        )),
        "[]"
    );
    assert_eq!(
        run(&format!("{}contract(raise(riccitensor(S), 0), 0, 1)", s)),
        "2/r^2"
    );
    let f = "F = tensor(metric.polar, \"dd\", [0 r; -r 0]);\n";
    assert_eq!(run(&format!("{}nonzero(symmetrize(F, 0, 1))", f)), "[]");
    assert_eq!(
        run(&format!("{}nonzero(antisymmetrize(F, 0, 1) - F)", f)),
        "[]"
    );
    // errors that say what to do
    assert!(run(&format!("{}v*v", p)).contains("outer"));
    assert!(run(&format!("{}contract(F, 0, 1)", f)).contains("raise"));
    assert!(run("covd(christoffel(metric.polar))").contains("not a tensor"));
    // the other meanings of the shared names are untouched
    assert_eq!(run("order(sym(4))"), "24");
    assert_eq!(run("div([x*y, y], [x y])"), "y+1");
}

#[test]
fn covariant_derivative() {
    let p = "g = metric.polar;\nv = tensor(g, \"u\", [1, 1/r]);\n";
    assert_eq!(
        run(&format!("{}covd(v)", p)),
        "tensor(metric.polar, \"ud\", [0,  -1;\n                            0, 1/r])"
    );
    assert_eq!(run(&format!("{}div(v)", p)), "1/r");
    // the metric is covariantly constant, and the Einstein tensor has no divergence (Bianchi)
    assert_eq!(run("nonzero(covd(tensor(metric.schwarzschild)))"), "[]");
    assert_eq!(
        run("K = metric([t x], -dt^2 + a(t)^2*dx^2);\nnonzero(div(raise(einsteintensor(K), 0)))"),
        "[]"
    );
    assert_eq!(
        run("S = metric.sphere3;\nnonzero(div(raise(einsteintensor(S), 0)))"),
        "[]"
    );
    assert_eq!(
        run("laplacian(f(r), metric.spherical)"),
        "2*d(f, r)/r+d(f, r, 2)"
    );
    assert_eq!(run("laplacian(x^2 + y^2 + z^2, metric.euclidean)"), "6");
    assert_eq!(
        run("grad(x^2 + y^2, metric.euclidean)"),
        "tensor(metric.euclidean, \"u\", [2*x, 2*y, 0])"
    );
    // expansion of comoving observers in an expanding universe
    assert_eq!(
        run("K = metric([t x], -dt^2 + a(t)^2*dx^2);\ndiv(tensor(K, \"u\", [1 0]))"),
        "d(a, t)/a(t)"
    );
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

/// More ready-made metrics, and a metric in new coordinates
#[test]
fn more_metrics_and_new_coordinates() {
    assert_eq!(run("nonzero(riccitensor(metric.kerr))"), "[]");
    assert_eq!(run("ricciscalar(metric.rn)"), "0");
    assert_eq!(run("ricciscalar(metric.desitter)"), "12*H^2");
    assert_eq!(run("ricciscalar(metric.ads)"), "-12/L^2");
    assert_eq!(run("nonzero(riemann(metric.rindler))"), "[]");
    assert_eq!(run("metric.frw"), "metric.frw");
    assert_eq!(
        run("recoord(metric([x y], dx^2 + dy^2), [r phi], [r*cos(phi), r*sin(phi)])"),
        "metric([r, phi], dr^2 + r^2*dphi^2)"
    );
    assert_eq!(
        run("recoord(metric.polar, [x y], [sqrt(x^2+y^2), atan2(y, x)])"),
        "metric([x, y], dx^2 + dy^2)"
    );
    // Schwarzschild in ingoing Eddington-Finkelstein coordinates: no dr^2 term, still a vacuum
    let ef = "E = recoord(metric.schwarzschild, [v r theta phi], [v - r - r_s*log(r/r_s - 1), r, theta, phi]);\n";
    assert_eq!(
        run(&format!("{}E[1,1]\nE[0,1]\nnonzero(riccitensor(E))", ef)),
        "0\n1\n[]"
    );
    assert!(run("recoord(metric.polar, [x y], [x, x])").starts_with("ERROR"));
}

/// Lie derivatives, Killing vectors and what they conserve
#[test]
fn symmetries() {
    let s = "g = metric.sphere2;\nv = tensor(g, \"u\", [0 1]);\nw = tensor(g, \"u\", [sin(phi), cot(theta)*cos(phi)]);\n";
    assert_eq!(
        run(&format!("{}nonzero(lie(v, g))\nnonzero(lie(w, g))", s)),
        "[]\n[]"
    );
    assert_eq!(run(&format!("{}lie(v, sin(theta)*phi)", s)), "sin(theta)");
    // the Lie derivative of a vector is the commutator, antisymmetric in the two fields
    assert_eq!(run(&format!("{}nonzero(lie(v, w) + lie(w, v))", s)), "[]");
    assert_eq!(
        run("killingeqs(metric.polar)"),
        "[2*d(v_r(r, phi), r) == 0, r^2*d(v_phi(r, phi), r)+d(v_r(r, phi), phi) == 0, 2*r*(r*d(v_phi(r, phi), phi)+v_r(r, phi)) == 0]"
    );
    assert_eq!(
        run("conserved(metric.schwarzschild)"),
        "[d(t, s)*(r_s-r)/r, r^2*sin(theta)^2*d(phi, s)]"
    );
    assert_eq!(
        run("p = metric.polar;\nconserved(p, tensor(p, \"u\", [0 1]), tau)"),
        "r^2*d(phi, tau)"
    );
    assert!(
        run("p = metric.polar;\nconserved(p, tensor(p, \"u\", [1 0]))").contains("not a symmetry")
    );
    assert_eq!(
        run("simplify(cos(x)*tan(x) - sin(x))\nd(d(h(x, y), x), y) - d(d(h(x, y), y), x)"),
        "0\n0"
    );
}

/// Matter and the field equations
#[test]
fn field_equations() {
    let f = "g = metric.frw;\nT = fluid(g, q(t), p(t));\n";
    // the two Friedmann equations
    assert_eq!(
        run(&format!("{}fieldeqs(g, T)", f)),
        "[-3*(k+d(a, t)^2)/a(t)^2 == -8*pi*q(t), -(k+2*a(t)*d(a, t, 2)+d(a, t)^2)/a(t)^2 == 8*pi*p(t)]"
    );
    // energy conservation: the divergence of T
    assert_eq!(
        run(&format!("{}simplify(div(raise(raise(T, 0), 1)))", f)),
        "tensor(metric.frw, \"u\", [3*d(a, t)*(p(t)+q(t))/a(t)+d(q, t), 0, 0, 0])"
    );
    assert_eq!(
        run("fieldeqs(metric.schwarzschild)\nfieldeqs(metric.kerr)"),
        "[]\n[]"
    );
    assert_eq!(
        run("fieldeqs(metric.desitter, 0, 3*H^2)\nfieldeqs(metric.ads, 0, -3/L^2)"),
        "[]\n[]"
    );
    // a charged black hole: the field of a point charge sources the Reissner-Nordstrom metric
    let rn = "R = metric.rn;\nF = ext(tensor(R, \"d\", [-Q/r, 0, 0, 0]));\n";
    assert_eq!(
        run(&format!("{}fieldeqs(R, emtensor(F))", rn)),
        "[-r_Q^2/r^4 == -4*pi*Q^2/r^4]"
    );
    assert_eq!(
        run(&format!(
            "{}nonzero(ext(F))\ncontract(raise(emtensor(F), 0), 0, 1)",
            rn
        )),
        "[]\n0"
    );
    let m = "M = metric.minkowski;\nF = ext(tensor(M, \"d\", [-E*x, 0, 0, 0]));\n";
    assert_eq!(run(&format!("{}emtensor(F)[0,0]", m)), "E^2/2");
    assert!(
        run("fluid(metric.minkowski, 1, 0, tensor(metric.minkowski, \"u\", [2 0 0 0]))")
            .contains("unit vector")
    );
    // equations that differ only by a parameter are separate equations, not repeats
    let godel = "g = metric([t x y z], -(dt + exp(x)*dy)^2 + dx^2 + exp(2*x)*dy^2/2 + dz^2);\n";
    assert_eq!(
        run(&format!(
            "{}solve(fieldeqs(g, fluid(g, rho, 0, tensor(g, \"u\", [1 0 0 0])), Lambda), [rho, Lambda])",
            godel
        )),
        "[1/(8*pi), -1/2]"
    );
    let einstein = "g = metric([t c th ph], -dt^2 + A^2*(dc^2 + sin(c)^2*dth^2 + sin(c)^2*sin(th)^2*dph^2));\n";
    assert_eq!(
        run(&format!(
            "{}solve(fieldeqs(g, fluid(g, rho, 0), Lambda), [rho, Lambda])",
            einstein
        )),
        "[1/(4*pi*A^2), 1/A^2]"
    );
    let kasner = "g = metric([t x y z], -dt^2 + t^(2*p1)*dx^2 + t^(2*p2)*dy^2 + t^(2*p3)*dz^2);\n";
    assert_eq!(run(&format!("{}size(fieldeqs(g))", kasner)), "[1, 4]");
}

/// Surfaces in space and hypersurfaces
#[test]
fn surfaces() {
    let sphere = "[R*sin(u)*cos(v) R*sin(u)*sin(v) R*cos(u)], [u v]";
    assert_eq!(
        run(&format!("secondform({})", sphere)),
        "[-R,           0;\n  0, -R*sin(u)^2]"
    );
    assert_eq!(
        run(&format!("meancurvature({})\nprincipal({})", sphere, sphere)),
        "-1/R\n[-1/R, -1/R]"
    );
    let helicoid = "[u*cos(v) u*sin(v) v], [u v]";
    assert_eq!(
        run(&format!(
            "meancurvature({})\nprincipal({})",
            helicoid, helicoid
        )),
        "0\n[-1/(u^2+1), 1/(u^2+1)]"
    );
    // the product of the principal curvatures is the Gaussian curvature of the induced metric
    assert_eq!(
        run(&format!(
            "k = principal({});\nsimplify(k(1)*k(2) - gausscurvature(inducedmetric({})))",
            helicoid, helicoid
        )),
        "0"
    );
    assert_eq!(
        run("nonzero(extrinsic(metric.spherical, r))"),
        "[theta, theta,              r;\n   phi,   phi, r*sin(theta)^2]"
    );
    // a slice of constant time in an expanding universe: K_ab = -a a' times the flat metric of the slice
    assert_eq!(run("extrinsic(metric.frw, t)[2,2]"), "-r^2*a(t)*d(a, t)");
}

/// Differential forms, frames and invariants
#[test]
fn forms_and_frames() {
    let e =
        "E = metric.euclidean;\na = tensor(E, \"d\", [1 0 0]);\nb = tensor(E, \"d\", [0 1 0]);\n";
    assert_eq!(
        run(&format!("{}nonzero(wedge(a, b))", e)),
        "[x, y,  1;\n y, x, -1]"
    );
    assert_eq!(
        run(&format!("{}hodge(wedge(a, b))", e)),
        "tensor(metric.euclidean, \"d\", [0, 0, 1])"
    );
    assert_eq!(
        run(&format!(
            "{}nonzero(wedge(a, b) + wedge(b, a))\nnonzero(wedge(a, a))",
            e
        )),
        "[]\n[]"
    );
    assert_eq!(run("hodge(hodge(1, metric.sphere2))"), "1");
    assert_eq!(
        run("ext(x*y, metric.euclidean)"),
        "tensor(metric.euclidean, \"d\", [y, x, 0])"
    );
    // d d = 0
    let s =
        "S = metric.schwarzschild;\nA = tensor(S, \"d\", [f(r, theta), h(t, r), t*phi, r^2]);\n";
    assert_eq!(run(&format!("{}nonzero(ext(ext(A)))", s)), "[]");
    // the double dual of a 2-form in spacetime is minus itself
    assert_eq!(
        run(&format!("{}nonzero(hodge(hodge(ext(A))) + ext(A))", s)),
        "[]"
    );
    assert!(run("hodge(riccitensor(metric.frw))").contains("changes sign"));
    assert_eq!(
        run("tetrad(metric.schwarzschild)"),
        "[sqrt(r-r_s)/sqrt(r),                   0, 0,            0;\n                   0, sqrt(r)/sqrt(r-r_s), 0,            0;\n                   0,                   0, r,            0;\n                   0,                   0, 0, r*sin(theta)]"
    );
    // the frame gives the metric back
    assert_eq!(
        run(
            "g = metric.kerr;\ne = tetrad(g);\nG = simplify(e.' * [-1 0 0 0; 0 1 0 0; 0 0 1 0; 0 0 0 1] * e);\nsimplify(G(1, 4) - g[0,3])\nsimplify(G(4, 4) - g[3,3])"
        ),
        "0\n0"
    );
    assert_eq!(
        run("w = spinconnection(metric.sphere2);\nw[1]"),
        "[         0, -cos(theta);\n cos(theta),           0]"
    );
    assert_eq!(
        run("invariants(metric.schwarzschild)"),
        "{ricciscalar: 0, ricci2: 0, kretschmann: 12*r_s^2/r^6, weyl2: 12*r_s^2/r^6}"
    );
    assert_eq!(
        run(
            "petrov(metric.schwarzschild)\npetrov(metric.rn)\npetrov(metric.frw)\npetrov(metric.minkowski)"
        ),
        "\"D\"\n\"D\"\n\"O\"\n\"O\""
    );
    assert_eq!(
        run("petrov(metric([u v x y], H(u, x, y)*du^2 + 2*du*dv + dx^2 + dy^2))"),
        "\"N\""
    );
    assert_eq!(
        run("petrov(metric([t x y z], -dt^2 + t^(2*p)*dx^2 + t^(2*q)*dy^2 + t^(2*s)*dz^2))"),
        "\"I\""
    );
    assert_eq!(run("petrov(metric.kerr)"), "\"D\"");
    // no coordinate is along time here: the type does not need one
    assert_eq!(
        run(
            "petrov(recoord(metric.schwarzschild, [v r theta phi], [v - r - r_s*log(r/r_s - 1), r, theta, phi]))"
        ),
        "\"D\""
    );
    // user functions keep their names
    assert_eq!(run("ext(x) := x + 1;\next(2)"), "3");
}

/// Unknown functions may have longer names when they are applied to variables
#[test]
fn longer_function_names() {
    assert_eq!(run("d(rho(t)*t, t)"), "t*d(rho, t)+rho(t)");
    assert_eq!(run("d(d(Phi(x, y), x), y) - d(d(Phi(x, y), y), x)"), "0");
    assert_eq!(
        run("dsolve(d(pos(t), t) == -k*pos(t), pos, t)"),
        "exp(-k*t)*C1"
    );
    assert_eq!(
        run("g = metric.frw;\nfieldeqs(g, fluid(g, rho(t), pres(t)))"),
        "[-3*(k+d(a, t)^2)/a(t)^2 == -8*pi*rho(t), -(k+2*a(t)*d(a, t, 2)+d(a, t)^2)/a(t)^2 == 8*pi*pres(t)]"
    );
    assert_eq!(run("foo(1)"), "ERROR unknown function foo");
    assert_eq!(run("x = 3;\nrho(x)"), "ERROR unknown function rho");
    assert_eq!(
        run("sinx(x)"),
        "ERROR unknown function sinx (did you mean sin?)"
    );
    assert_eq!(
        run("sqr(x)"),
        "ERROR unknown function sqr (did you mean sqrt?)"
    );
    assert_eq!(run("rho(t) := t^2;\nrho(3)"), "9");
}

#[test]
fn cotton_tensor() {
    // the Heisenberg (Nil) geometry is not conformally flat; values checked against a separate
    // computation, C_abc = nabla_c P_ab - nabla_b P_ac
    let nil = "N = metric([x y z], dx^2 + (1 + x^2)*dy^2 - 2*x*dy*dz + dz^2);\n";
    assert_eq!(
        run(&format!("{}C = cottontensor(N);\nC[0, 1, 2]", nil)),
        "-1/2"
    );
    assert_eq!(
        run(&format!("{}C = cottontensor(N);\nC[1, 0, 1]", nil)),
        "-3*x/2"
    );
    assert_eq!(
        run(&format!("{}C = cottontensor(N);\nC[2, 0, 1]", nil)),
        "1"
    );
    // antisymmetric in the last two indices, trace-free
    assert_eq!(
        run(&format!(
            "{}C = cottontensor(N);\nnonzero(antisymmetrize(C, 1, 2) - C)",
            nil
        )),
        "[]"
    );
    assert_eq!(
        run(&format!(
            "{}nonzero(contract(raise(cottontensor(N), 0), 0, 1))",
            nil
        )),
        "[]"
    );
    // conformally flat in 3 dimensions: the round 3-sphere and a warped product
    assert_eq!(run("nonzero(cottontensor(metric.sphere3))"), "[]");
    assert_eq!(
        run("nonzero(cottontensor(metric([r t z], dr^2 + r^2*dt^2 + r^4*dz^2)))"),
        "[]"
    );
    // a Ricci-flat metric has a zero Schouten tensor, so a zero Cotton tensor
    assert_eq!(run("nonzero(cottontensor(metric.schwarzschild))"), "[]");
    assert!(run("cottontensor(metric.polar)").contains("at least 3 dimensions"));
}

/// Schwarzschild's derivation: dsolve takes the field equations as they come out
#[test]
fn schwarzschild_from_the_field_equations() {
    let g = "g = metric([t r theta phi], -f(r)*dt^2 + dr^2/h(r) + r^2*dtheta^2 + r^2*sin(theta)^2*dphi^2);\ne = fieldeqs(g);\n";
    assert_eq!(run(&format!("{}dsolve(e[0], h, r)", g)), "(C1+r)/r");
    let g2 = "g = metric([t r theta phi], -f(r)*dt^2 + dr^2/(1 - s/r) + r^2*dtheta^2 + r^2*sin(theta)^2*dphi^2);\n";
    assert_eq!(
        run(&format!("{}dsolve(fieldeqs(g)[0], f, r)", g2)),
        "C1*(r-s)/r"
    );
}
