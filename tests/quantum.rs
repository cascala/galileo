//! Special functions of physics (Airy, elliptic, hypergeometric, Lambert W,
//! spherical harmonics) and the quantum toolkit (kets, spin, gates, partial
//! traces, angular momentum coupling, hydrogen).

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
    last
}

fn num(code: &str, want: f64) {
    let v = one(code);
    let x: f64 = v.parse().unwrap_or_else(|_| panic!("{} = {}", code, v));
    assert!(
        (x - want).abs() <= 1e-13 * want.abs().max(1.0),
        "{} = {}, want {}",
        code,
        v,
        want
    );
}

#[test]
fn airy() {
    assert_eq!(one("airyai(0)"), "1/(3^(2/3)*gamma(2/3))");
    assert_eq!(one("airybiprime(0)"), "3^(1/6)/gamma(1/3)");
    assert_eq!(one("d(airyai(x), x)"), "airyaiprime(x)");
    assert_eq!(one("d(airybiprime(x), x)"), "x*airybi(x)");
    assert_eq!(one("limit(airyai(x), x, inf)"), "0");
    num("eval(airyai(1))", 0.135_292_416_312_881_4);
    num("eval(airybi(-3))", -0.198_289_626_374_926_5);
    num("eval(airyai(-10))", 0.040_241_238_486_443_19);
    num("eval(airyai(5))", 1.083_444_281_360_744e-4);
    // the equation itself: Ai'' = x Ai
    num("eval(subs(d(airyai(x), x, 2) - x*airyai(x), x, 2))", 0.0);
}

#[test]
fn elliptic() {
    assert_eq!(one("elliptick(0)"), "pi/2");
    assert_eq!(one("elliptick(1/2)"), "gamma(1/4)^2/(4*sqrt(pi))");
    assert_eq!(one("ellipticf(pi/2, m)"), "elliptick(m)");
    assert_eq!(one("elliptice(x, 0)"), "x");
    assert_eq!(one("ellipticpi(0, m)"), "elliptick(m)");
    assert_eq!(one("d(ellipticf(x, m), x)"), "1/sqrt(1-m*sin(x)^2)");
    assert_eq!(
        one("d(elliptice(m), m)"),
        "(elliptice(m)-elliptick(m))/(2*m)"
    );
    assert!(one("elliptick(1)").starts_with("ERROR"));
    num("eval(elliptick(1/2))", 1.854_074_677_301_372);
    num(
        "eval(elliptice(1/2) - (pi^(3/2)/gamma(1/4)^2 + gamma(1/4)^2/(8*sqrt(pi))))",
        0.0,
    );
    num("eval(ellipticf(1, 1/2))", 1.083_216_772_845_168_8);
    num("eval(ellipticpi(3/10, 1/2))", 2.250_376_821_943_946_7);
}

#[test]
fn jacobi() {
    assert_eq!(one("sn(u, 0)"), "sin(u)");
    assert_eq!(one("cn(u, 1)"), "1/cosh(u)");
    assert_eq!(one("sn(-u, m)"), "-sn(u, m)");
    assert_eq!(one("d(sn(u, m), u)"), "cn(u, m)*dn(u, m)");
    num("eval(sn(7/10, 2/5))", 0.628_324_488_751_165_3);
    // sn inverts F
    num("eval(sn(ellipticf(11/10, 3/5), 3/5) - sin(11/10))", 0.0);
}

#[test]
fn hypergeometric() {
    assert_eq!(
        one("hyp2f1(-2, b, c, z)"),
        "b*z^2*(b+1)/(c*(c+1))-2*b*z/c+1"
    );
    assert_eq!(one("hyp2f1(a, b, b, z)"), "(1-z)^(-a)");
    assert_eq!(one("hyp2f1(1, 1, 3, 1)"), "2");
    assert_eq!(one("hyp1f1(a, a, z)"), "exp(z)");
    assert_eq!(one("hyp0f1(b, 0)"), "1");
    assert_eq!(one("d(hyp1f1(a, b, z), z)"), "a*hyp1f1(a+1, b+1, z)/b");
    assert!(one("hyp2f1(1, 1, -2, z)").starts_with("ERROR"));
    // 2F1(1, 1; 2; z) = -log(1 - z)/z
    num("eval(hyp2f1(1, 1, 2, -4) + log(5)/(-4))", 0.0);
    num("eval(hyp1f1(1/2, 3/2, -40))", 0.140_124_780_409_948_2);
}

#[test]
fn lambert() {
    assert_eq!(one("lambertw(2*exp(2))"), "2");
    assert_eq!(one("lambertw(e)"), "1");
    assert_eq!(one("lambertw(-exp(-1))"), "-1");
    assert_eq!(one("d(lambertw(x), x)"), "lambertw(x)/(x*(lambertw(x)+1))");
    assert!(one("lambertw(-1)").starts_with("ERROR"));
    num("eval(lambertw(1))", 0.567_143_290_409_783_8);
    num("eval(lambertw(-1, -1/10))", -3.577_152_063_957_297);
}

#[test]
fn harmonics() {
    assert_eq!(one("ylm(0, 0, theta, phi)"), "1/(2*sqrt(pi))");
    assert_eq!(
        one("ylm(1, 1, theta, phi)"),
        "-sqrt(6)*exp(i*phi)*sin(theta)/(4*sqrt(pi))"
    );
    assert_eq!(one("legendre(2, 1, x)"), "-3*x*sqrt(1-x^2)");
    assert_eq!(one("laguerre(1, a, x)"), "a-x+1");
    assert_eq!(one("hydrogen(1, 0, 0)"), "exp(-r)/sqrt(pi)");
    assert_eq!(
        one("hydrogen(2, 1, 0)"),
        "sqrt(2)*exp(-r/2)*r*cos(theta)/(8*sqrt(pi))"
    );
    // normalized on the sphere
    num(
        "eval(nintegrate(nintegrate(abs(ylm(2, 1, t, p))^2*sin(t), t, 0, pi), p, 0, 2*pi))",
        1.0,
    );
}

#[test]
fn kets_and_operators() {
    assert_eq!(one("ket(\"01\")"), "[0;\n 1;\n 0;\n 0]");
    assert_eq!(one("bra(1, 3)"), "[0, 1, 0]");
    assert_eq!(one("braket(ket(\"+\"), ket(\"0\"))"), "sqrt(2)/2");
    assert_eq!(one("expect(pauli(\"z\"), ket(\"+\"))"), "0");
    assert_eq!(one("normalize([1; i])"), "[  sqrt(2)/2;\n sqrt(2)*i/2]");
    assert_eq!(
        one("comm(pauli(\"x\"), pauli(\"y\")) - 2*i*pauli(\"z\")"),
        "[0, 0;\n 0, 0]"
    );
    assert_eq!(
        one("ptrace(normalize(ket(\"00\") + ket(\"11\")), 2)"),
        "[1/2,   0;\n   0, 1/2]"
    );
    assert_eq!(
        one("ptrace(kron(ket(\"0\"), ket(\"+\")), 1)"),
        "[1/2, 1/2;\n 1/2, 1/2]"
    );
    assert_eq!(
        one("gate(\"cnot\") * kron(gate(\"h\"), eye(2)) * ket(\"00\")"),
        "[sqrt(2)/2;\n         0;\n         0;\n sqrt(2)/2]"
    );
    assert_eq!(
        one("kron([1; 0], [0; 1], [1; 0])"),
        "[0;\n 0;\n 1;\n 0;\n 0;\n 0;\n 0;\n 0]"
    );
    assert_eq!(
        one("a = destroy(3); a' * a"),
        "[0, 0, 0;\n 0, 1, 0;\n 0, 0, 2]"
    );
}

#[test]
fn spin_and_coupling() {
    assert_eq!(one("S = spin(1/2); S.z"), "[1/2,    0;\n   0, -1/2]");
    assert_eq!(
        one("S = spin(1); comm(S.x, S.y) - i*S.z"),
        "[0, 0, 0;\n 0, 0, 0;\n 0, 0, 0]"
    );
    assert_eq!(
        one("S = spin(3/2); S.x^2 + S.y^2 + S.z^2"),
        one("15/4*eye(4)")
    );
    assert_eq!(one("cg(1/2, 1/2, 1/2, -1/2, 1, 0)"), "sqrt(2)/2");
    assert_eq!(one("cg(1/2, -1/2, 1/2, 1/2, 0, 0)"), "-sqrt(2)/2");
    assert_eq!(one("cg(1, 1, 1, -1, 2, 0)"), "sqrt(6)/6");
    assert_eq!(one("cg(1, 1, 1, 1, 2, 0)"), "0");
    assert_eq!(one("threej(1, 1, 2, 0, 0, 0)"), "sqrt(30)/15");
    assert_eq!(one("sixj(1, 1, 1, 1, 1, 1)"), "1/6");
}

#[test]
fn time_evolution() {
    // e^(-i sigma_x t) with complex entries, written with cos and sin
    assert_eq!(
        one("expm(-i*pauli(\"x\"), t)"),
        "[   cos(t), -i*sin(t);\n -i*sin(t),    cos(t)]"
    );
}
