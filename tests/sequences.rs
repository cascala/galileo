//! Sequences of exact numbers: recurrences from discover, and ogf(s, x).

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

/// value (or error) and notes of the last statement
fn run(code: &str) -> (String, String) {
    let mut s = Session::tidy();
    let mut last = (String::new(), String::new());
    for (r, _, notes) in s.run_notes(code) {
        let v = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
        last = (v, format!("{:?}", notes));
    }
    last
}

fn value(code: &str) -> String {
    run(code).0
}

fn is(code: &str, want: &str) {
    assert_eq!(value(code), want, "{}", code);
}

/// a(n) = sum (-4)^k C(n,k)^2 C(n-k,k)^2 for n = 0..55, as s (list) and T (rows [n a])
const ALTERNATING: &str = "a(n) := sum((-4)^k*binomial(n,k)^2*binomial(n-k,k)^2, k, 0, n)
s = zeros(1, 56);
T = zeros(56, 2);
for n = 0:55
 s(n+1) = a(n);
 T(n+1, 1) = n;
 T(n+1, 2) = a(n);
end
";

#[test]
fn recurrences() {
    let d = |rows: &str, v: &str| value(&format!("best(discover({}, {}))", rows, v));
    assert_eq!(
        d("[0 1; 1 2; 2 6; 3 20; 4 70; 5 252; 6 924; 7 3432]", "[n c]"),
        "factorial(2*n)/factorial(n)^2"
    );
    assert_eq!(
        d("[1 1; 2 -2; 3 4; 4 -8; 5 16; 6 -32]", "[n c]"),
        "-(-2)^n/2"
    );
    // a simple formula still wins over a recurrence
    assert_eq!(d("[1 1; 2 4; 3 9; 4 16; 5 25; 6 36]", "[n c]"), "n^2");
    is(
        "discover([0 0; 1 1; 2 1; 3 2; 4 3; 5 5; 6 8; 7 13], [n F])[0]",
        "F(n+2) == F(n)+F(n+1)",
    );
    // order 3 has no short solution: the recurrence itself
    is(
        "best(discover([0 0; 1 0; 2 1; 3 1; 4 2; 5 4; 6 7; 7 13; 8 24; 9 44], [n t]))",
        "t(n+3) == t(n)+t(n+1)+t(n+2)",
    );
}

#[test]
fn no_recurrence_is_said() {
    let (_, notes) = run("discover([0 3; 1 1; 2 -40; 3 15; 4 9; 5 -26; 6 535; 7 -8], [n a])");
    assert!(notes.contains("no linear recurrence"), "{}", notes);
    assert!(notes.contains("treat the data as unexplained"), "{}", notes);
    is(
        "discover([1 2; 2 3; 3 5; 4 7; 5 11; 6 13; 7 17; 8 19; 9 23; 10 29], [n p]); 1",
        "1",
    );
}

#[test]
fn check_a_recurrence() {
    let ok = run("check(a(n+2) == a(n+1) + a(n), [0 0; 1 1; 2 1; 3 2; 4 3; 5 5], [n a])").1;
    assert!(ok.contains("holds exactly in all 4 places"), "{}", ok);
    let no = run("check(a(n+2) == a(n+1) + a(n), [0 0; 1 1; 2 1; 3 2; 4 3; 5 6], [n a])").1;
    assert!(
        no.contains("NOT a recurrence") && no.contains("n = 5"),
        "{}",
        no
    );
}

#[test]
fn rsolve_names_and_fractions() {
    // a is defined, but here it is the unknown
    is("a(n) := n^2; rsolve(a(n+1) == 2*a(n), a, n, [3])", "3*2^n");
    is(
        "rsolve((n+1)*a(n+1) == (4*n+2)*a(n), a, n, [1])",
        "factorial(2*n)/factorial(n)^2",
    );
    is(
        "rsolve(a(n+1) == (n+1/3)/(n+1)*a(n), a, n, [1])",
        "gamma(n+1/3)/(factorial(n)*gamma(1/3))",
    );
}

#[test]
fn one_variable() {
    is("ogf([0 1 1 2 3 5 8 13], x)", "x/(-x^2-x+1)");
    is("ogf([1 4 9 16 25 36 49 64 81], x)", "(x+1)/(1-x)^3");
    is("ogf([1/2 1/4 1/8 1/16 1/32 1/64], x)", "1/(2-x)");
    is("ogf([1 3 3 1 0 0 0 0 0], x)", "x^3+3*x^2+3*x+1");
    is(
        "ogf([1 1 2 5 14 42 132 429 1430 4862], x)",
        "(1-sqrt(1-4*x))/(2*x)",
    );
    is("ogf([1 2 6 20 70 252 924 3432], x)", "1/sqrt(1-4*x)");
    is("ogf([1 1 1/2 1/6 1/24 1/120 1/720 1/5040], x)", "exp(x)");
    is(
        "ogf([1 4 36 400 4900 63504 853776 11778624 165636900], x)",
        "2*elliptick(16*x)/pi",
    );
    is("ogf([0 0 0 0 0 0], x)", "0");
    // the primes satisfy nothing of the kind
    assert!(
        value("ogf([2 3 5 7 11 13 17 19 23 29 31 37 41 43 47], x)")
            .contains("no generating function")
    );
    // powers of F + 1 vanish within these few terms: no equation for F
    assert!(value("ogf([-1 0 0 2 1 3], x)").contains("no generating function"));
    assert!(value("ogf([1 0.5 0.25 0.125 0.0625 0.03125], x)").contains("exact numbers"));
}

/// the harmonic numbers: -log(1-x)/(1-x) solves the equation found
#[test]
fn harmonic_numbers() {
    is(
        "H = ogf([0 1 3/2 11/6 25/12 137/60 49/20 363/140 761/280 7129/2520 7381/2520 83711/27720], x)",
        "y+3*d(y, x)*(x-1)+d(y, x, 2)*(x-1)^2 == 0",
    );
    is(
        "h = -log(1-x)/(1-x); simplify(h + 3*d(h, x)*(x-1) + d(h, x, 2)*(x-1)^2)",
        "0",
    );
}

#[test]
fn several_variables() {
    is(
        "ogf([1 0 0 0 0 0; 1 1 0 0 0 0; 1 2 1 0 0 0; 1 3 3 1 0 0; 1 4 6 4 1 0; 1 5 10 10 5 1], [x y])",
        "1/(1-x*y-x)",
    );
    let f = "f(i, j, k) := factorial(i+j+k)/(factorial(i)*factorial(j)*factorial(k))
M(i) := [f(i,0,0) f(i,0,1) f(i,0,2) f(i,0,3); f(i,1,0) f(i,1,1) f(i,1,2) f(i,1,3); f(i,2,0) f(i,2,1) f(i,2,2) f(i,2,3); f(i,3,0) f(i,3,1) f(i,3,2) f(i,3,3)]
";
    is(
        &format!("{}ogf({{M(0), M(1), M(2), M(3)}}, [x y z])", f),
        "1/(1-x-y-z)",
    );
    // Narayana numbers: a square root in two variables; y = 1 gives Catalan
    let n = "N = zeros(9, 9);
for n = 1:9
 for k = 1:n
  N(n, k) = binomial(n, k)*binomial(n, k-1)/n;
 end
end
F = ogf(N, [x y]);
";
    is(
        &format!(
            "{}abs(eval(subs(subs(F, x, 1/100), y, 1/2)) - 1.0152808) < 1e-6",
            n
        ),
        "true",
    );
    assert!(value("ogf([1 2; 3 4], x)").contains("two variables"));
}

/// The alternating sum: a recurrence of order 4, a differential equation of order 4,
/// and the closed form as a product of two complete elliptic integrals
#[test]
fn alternating_binomial_sum() {
    let v = value(&format!("{}r = best(discover(T, [n a]))", ALTERNATING));
    let (_, notes) = run(&format!("{}discover(T, [n a])", ALTERNATING));
    assert!(v.contains("a(n+4)") && !v.contains("a(n+5)"), "{}", v);
    assert!(notes.contains("holds for all 56 terms"), "{}", notes);
    let ode = value(&format!("{}ogf(s, x)", ALTERNATING));
    assert!(
        ode.contains("d(y, x, 4)*(25*x^2+6*x+1)*(65*x^3+132*x^2+249*x+2)*(169*x^2-10*x+1)"),
        "{}",
        ode
    );
    is(
        &format!(
            "{}D = (1-2*x+65*x^2)^2 + 1024*x^3;
w = ((1-x)^2 + 64*x^2 + sqrt(D))/(2*(1-x)^2);
p = sqrt((1 - 64*x^2/(w*(1-x)^2))/w);
q = 8*x/(1-x)*sqrt(w-1)/w;
F = 4/(pi^2*(1-x)*sqrt(w))*elliptick((1-p-q)/2)*elliptick((1-p+q)/2);
t = 1/50;
S = 0;
for n = 0:55
 S = S + s(n+1)*t^n;
end
abs(eval(subs(F, x, t)) - eval(S)) < 1e-12",
            ALTERNATING
        ),
        "true",
    );
}

// the path of 27 under n/2, 3n+1 halves except at its odd terms; a relation
// p(n) a(n+1) == p(n) a(n)/2 with p zero at those places fits every term given
// and predicts nothing there, so neither discover nor ogf may offer it
#[test]
fn no_recurrence_from_exceptions() {
    let mut path = vec![27u64];
    while *path.last().unwrap() != 1 {
        let n = *path.last().unwrap();
        path.push(if n % 2 == 0 { n / 2 } else { 3 * n + 1 });
    }
    let first: Vec<String> = path[..100]
        .iter()
        .enumerate()
        .map(|(i, v)| format!("{} {}", i, v))
        .collect();
    let (_, notes) = run(&format!("discover([{}], [n a])", first.join("; ")));
    assert!(notes.contains("no linear recurrence"), "{}", notes);
    let all: Vec<String> = path.iter().map(|v| v.to_string()).collect();
    let (out, _) = run(&format!("ogf([{}], x)", all.join(" ")));
    assert!(out.contains("no generating function found"), "{}", out);
    // check does not count a place whose leading coefficient is 0
    let said = run("check(n*a(n+1) == n*a(n)/2, [0 5; 1 8; 2 4; 3 2], [n a])").1;
    assert!(
        said.contains("in the 2 places") && said.contains("n = 1"),
        "{}",
        said
    );
}
