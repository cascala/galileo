//! Fix spec P1-5, P1-6, P2-7: series values to many digits, numeric sums of many
//! terms, rewrite(expr, target), expansions at infinity; and the spec's guard suite.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;
use std::time::Instant;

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

/// the result and the time it took, in seconds
fn timed(code: &str) -> (String, f64) {
    let t = Instant::now();
    let r = one(code);
    (r, t.elapsed().as_secs_f64())
}

#[test]
fn eval_digits_of_constants_and_series() {
    // 5.1
    assert_eq!(
        one("eval(pi, 50)"),
        "3.1415926535897932384626433832795028841971693993751"
    );
    // 5.3: Apéry's constant
    let (r, t) = timed("eval(sum(1/n^3, n, 1, inf), 30)");
    assert_eq!(r, "1.20205690315959428539973816151");
    assert!(t < 1.0, "{} s", t);
}

#[test]
fn series_without_closed_form() {
    // 5.2: (pi*coth(pi) - 1)/2, from the series alone
    for (code, want) in [
        ("eval(sum(1/(n^2+1), n, 1, inf), 15)", "1.07667404746858"),
        (
            "eval(sum(1/(n^2+1), n, 1, inf), 50)",
            "1.0766740474685811741340507947500004904456562664038",
        ),
        (
            "eval(sum(n/(n^3+2), n, 1, inf), 40)",
            "0.9175522309614478003176604112744338517309",
        ),
        (
            "eval(sum((-1)^n/(n^2+1), n, 0, inf), 40)",
            "0.6360145274910665814751182918360187779204",
        ),
        (
            "eval(sum((-1)^(n+1)/n, n, 1, inf), 30)",
            "0.693147180559945309417232121458",
        ),
        (
            "eval(sum(2^n/factorial(n), n, 0, inf), 40)",
            "7.389056098930650227230427460575007813180",
        ),
        ("eval(sum(1/(n^2+1), n, 1, inf))", "1.0766740474685812"),
        (
            "calc = \"eval\"; sum(1/(n^2+1), n, 1, inf)",
            "1.0766740474685812",
        ),
        (
            "calc = \"eval\"; sum(n/(n^3+2), n, 1, inf)",
            "0.9175522309614478",
        ),
    ] {
        let (r, t) = timed(code);
        assert_eq!(r, want, "{}", code);
        assert!(t < 1.0, "{}: {} s", code, t);
    }
    // 300 digits, checked against (pi*coth(pi) - 1)/2
    let r = one("eval(sum(1/(n^2+1), n, 1, inf), 300)");
    assert!(r.ends_with("34765721563903"), "{}", r);
    // a series that diverges, or that the methods cannot settle, says so
    assert!(one("eval(sum(1/n, n, 1, inf), 20)").contains("diverges"));
    assert!(one("eval(sum(1/n^(3/2), n, 1, inf), 20)").starts_with("ERROR"));
    // without eval: the error says how to get the value
    assert!(one("sum(1/(2^n+1), n, 0, inf)").contains("eval(sum(1/(2^n+1), n, 0, inf), 30)"));
}

#[test]
fn many_terms() {
    for (code, want) in [
        // a convergent series from a to b: the series from a minus the series past b
        (
            "eval(sum(1/(n^2+1), n, 1, 1000000), 20)",
            "1.0766730474690811743",
        ),
        (
            "eval(sum(1/n^2, n, 1000, 2000), 25)",
            "0.0005006251458333010416902901",
        ),
        // a divergent one: term by term
        ("eval(sum(1/n, n, 1, 1000000), 12)", "14.3927267229"),
        (
            "calc = \"eval\"; sum(1/(n^2+1), n, 1, 100000)",
            "1.0766640475185814",
        ),
        (
            "calc = \"eval\"; sum(1/n, n, 1, 10000000)",
            "16.69531136585985",
        ),
    ] {
        let (r, t) = timed(code);
        assert_eq!(r, want, "{}", code);
        assert!(t < 5.0, "{}: {} s", code, t);
    }
    // exact sums of many fractions: added in a tree, reduced once
    let (r, t) = timed("x = sum(1/(n^2+1), n, 1, 5000); eval(x, 20)");
    assert_eq!(r, "1.0764740674699137075");
    assert!(t < 2.0, "{} s", t);
    assert_eq!(
        one("sum(1/n, n, 1, 100)"),
        "14466636279520351160221518043104131447711/2788815009188499086581352357412492142272"
    );
    assert!(one("sum(1/(n^2+1), n, 1, 100000)").contains("more than 300000 digits"));
    assert!(one("sum(1/n, n, 1, 200000)").contains("at most 100000 terms with exact arithmetic"));
}

#[test]
fn rewrite_targets() {
    for (code, want) in [
        // 6.1, 6.2
        ("rewrite(tan(x), [sin, cos])", "sin(x)/cos(x)"),
        ("rewrite(exp(i*x), [sin, cos])", "cos(x)+i*sin(x)"),
        (
            "rewrite(exp(2 + 3*i*x), [sin])",
            "exp(2)*(cos(3*x)+i*sin(3*x))",
        ),
        ("rewrite(sin(x), [exp])", "-i*(exp(i*x)-exp(-i*x))/2"),
        ("rewrite(atan(x), [log])", "i*(log(1-i*x)-log(1+i*x))/2"),
        (
            "rewrite(binomial(n, k), [gamma])",
            "gamma(n+1)/(gamma(k+1)*gamma(n-k+1))",
        ),
        ("rewrite(gamma(x), [factorial])", "factorial(x-1)"),
        ("rewrite(tanh(x), [sinh])", "sinh(x)/cosh(x)"),
        ("rewrite(exp(x), [sinh, cosh])", "sinh(x)+cosh(x)"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    // the rewritten form is the same function: compare at a complex point
    for (f, t) in [
        ("tan(x)", "sin"),
        ("exp(i*x)", "sin"),
        ("sin(x)", "exp"),
        ("cos(x)", "exp"),
        ("tan(x)", "exp"),
        ("tanh(x)", "exp"),
        ("asin(x)", "log"),
        ("acos(x)", "log"),
        ("atan(x)", "log"),
        ("asinh(x)", "log"),
        ("acosh(x)", "log"),
        ("atanh(x)", "log"),
    ] {
        let code =
            format!("d = subs(rewrite({f}, [{t}]) - {f}, x, 3/10 + i/5); abs(eval(d)) < 1e-12");
        assert_eq!(one(&code), "true", "{}", code);
    }
    assert!(one("rewrite(tan(x), [sqrt])").contains("no rules for sqrt"));
    assert!(one("rewrite(tan(x), [sin, exp])").contains("different targets"));
    assert!(one("rewrite(tan(x), sin)").contains("rewrite(e, [sin])"));
}

#[test]
fn user_rules() {
    let r = "r = rule(f(a + b), f(a)*f(b), [a, b]); ";
    for (code, want) in [
        // a rule is a value that reads back
        (
            "rule(f(a + b), f(a)*f(b), [a, b])",
            "rule(f(a+b), f(a)*f(b), [a, b])",
        ),
        ("rewrite(f(x + 2*y), [r])", "f(x)*f(2*y)"),
        // a last letter takes the terms that are left, and the rule applies again
        ("rewrite(f(x + y + z), [r])", "f(x)*f(y)*f(z)"),
        // 6.3: simplify honours the rule
        ("simplify(f(x + y)/f(x), [r])", "f(y)"),
        // without the rule, simplify alone
        ("simplify(f(x + y)/f(x))", "f(x+y)/f(x)"),
    ] {
        assert_eq!(one(&format!("{r}{code}")), want, "{}", code);
    }
    // the letters are the rule's own, whatever the session holds
    assert_eq!(
        one("a = 5; s = rule(log(a*b), log(a) + log(b), [a, b]); a = 7; rewrite(log(3*x), [s])"),
        "log(3)+log(x)"
    );
    // a letter with an assumption matches only what satisfies it
    assert_eq!(
        one("assume(p > 0); q = rule(sqrt(p^2), p, [p]); q"),
        "rule(sqrt(p^2), p, [p])"
    );
    assert_eq!(
        one("assume(p > 0); q = rule(sqrt(p^2), p, [p]); rewrite(sqrt(t^2), [q])"),
        "sqrt(t^2)"
    );
    assert_eq!(
        one(
            "assume(p > 0); assume(t > 0); q = rule(sqrt(p^2), p, [p]); rewrite(sqrt(t^2) + sqrt(u^2), [q])"
        ),
        "t+sqrt(u^2)"
    );
    // the list is required, and a rule that feeds itself stops
    assert!(one(&format!("{r}simplify(f(x + y), r)")).contains("simplify(e, [r])"));
    assert!(one(&format!("{r}rewrite(f(x + y), r)")).contains("rewrite(e, [r])"));
    assert!(one("g2 = rule(g(a), g(g(a)), [a]); rewrite(g(x), [g2])").contains("ERROR"));
    assert!(one("rule(f(a), f(b), [a, b])").contains("not in the pattern"));
}

/// the spec's guard suite: these must keep passing
#[test]
fn guard_suite() {
    for (code, want) in [
        ("integrate(1/(1+x^4), x, -inf, inf)", "sqrt(2)*pi/2"),
        ("integrate(exp(-x^2), x, -inf, inf)", "sqrt(pi)"),
        ("sum(1/n^2, n, 1, inf)", "pi^2/6"),
        ("sum(1/n^4, n, 1, inf)", "pi^4/90"),
        ("sum(n^2/2^n, n, 1, inf)", "6"),
        ("sum(binomial(n,k), k, 0, n)", "2^n"),
        ("limit((sin(x)-x)/x^3, x, 0)", "-1/6"),
        ("limit((1+1/n)^n, n, inf)", "e"),
        ("taylor(log(1+x), x, 0, 5)", "x^5/5-x^4/4+x^3/3-x^2/2+x"),
        ("det([1 2 3; 4 5 6; 7 8 10])", "-3"),
        ("solve(x^3-6*x^2+11*x-6==0, x)", "[1, 2, 3]"),
        ("gamma(1/2)", "sqrt(pi)"),
        (
            "dsolve(d(y,x,2)+3*d(y,x)+2*y==0, y, x, 0, [1,0])",
            "2*exp(-x)-exp(-2*x)",
        ),
        ("residue(1/(1+z^4), z, exp(i*pi/4))", "(-1/4-i/4)/sqrt(2)"),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    assert_eq!(
        one("ifactor(2^67 - 1)")
            .split_whitespace()
            .collect::<String>(),
        "[193707721,1;761838257287,1]"
    );
    assert_eq!(
        one("jordan([2 1 0; 0 2 1; 0 0 2])")
            .split_whitespace()
            .collect::<String>(),
        "[2,1,0;0,2,1;0,0,2]"
    );
    assert_eq!(
        one("comm(pauli(1), pauli(2))")
            .split_whitespace()
            .collect::<String>(),
        "[2*i,0;0,-2*i]"
    );
    assert_eq!(
        one("S = spin(1); S.x^2+S.y^2+S.z^2")
            .split_whitespace()
            .collect::<String>(),
        "[2,0,0;0,2,0;0,0,2]"
    );
}

#[test]
fn expansions_at_infinity() {
    for (code, want) in [
        // 7.1: Stirling's series
        (
            "taylor(gamma(x), x, inf, 3)",
            "sqrt(2)*sqrt(pi)*exp(-x)*x^(x-1/2)*(1+1/(12*x)+1/(288*x^2)-139/(51840*x^3))",
        ),
        (
            "series(factorial(n), n, inf, 2)",
            "sqrt(2)*sqrt(pi)*exp(-n)*n^(n+1/2)*(1+1/(12*n)+1/(288*n^2))",
        ),
        (
            "taylor(log(gamma(x)), x, inf, 5)",
            "log(x)*(x-1/2)-x+log(2*pi)/2+1/(12*x)-1/(360*x^3)+1/(1260*x^5)",
        ),
        (
            "taylor(binomial(2*n, n), n, inf, 2)",
            "2^(2*n)*(1-1/(8*n)+1/(128*n^2))/(sqrt(pi)*sqrt(n))",
        ),
        (
            "taylor(gamma(x+1/2)/gamma(x), x, inf, 3)",
            "sqrt(x)*(1-1/(8*x)+1/(128*x^2)+5/(1024*x^3))",
        ),
        // 7.2
        (
            "taylor(harmonic(n), n, inf, 4)",
            "log(n)+eulergamma+1/(2*n)-1/(12*n^2)+1/(120*n^4)",
        ),
        (
            "taylor(digamma(n+1), n, inf, 4)",
            "log(n)+1/(2*n)-1/(12*n^2)+1/(120*n^4)",
        ),
        (
            "taylor(polygamma(1, x), x, inf, 5)",
            "1/x+1/(2*x^2)+1/(6*x^3)-1/(30*x^5)",
        ),
        ("taylor(1/(1+x), x, inf, 3)", "1/x-1/x^2+1/x^3"),
        ("taylor(sqrt(x^2+1), x, inf, 4)", "x+1/(2*x)-1/(8*x^3)"),
        ("taylor(x^2/(x-1), x, inf, 3)", "x+1+1/x+1/x^2+1/x^3"),
        ("taylor(exp(1/x), x, inf, 3)", "1+1/x+1/(2*x^2)+1/(6*x^3)"),
        (
            "taylor(log(x+1), x, inf, 3)",
            "log(x)+1/x-1/(2*x^2)+1/(3*x^3)",
        ),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    // the truncated series is close for large x: Stirling to 3 terms at x = 10
    assert_eq!(
        one("s = taylor(gamma(x), x, inf, 3); abs(eval(subs(s, x, 10)/gamma(10)) - 1) < 2e-8"),
        "true"
    );
    assert!(one("taylor(sin(x), x, inf, 3)").contains("no expansion"));
}
