//! Spot checks, second round: factor must split every cofactor down to
//! irreducibles in several variables, limits of products of powers and
//! exponentials at infinity, and the version command.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn run(code: &str) -> String {
    let mut s = Session::tidy();
    let mut last = String::new();
    for (r, _, _) in s.run_notes(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

/// the top-level factors of a printed product, with their multiplicities
fn split_product(s: &str) -> Vec<(String, u32)> {
    let mut out = vec![];
    let mut depth = 0;
    let mut cur = String::new();
    let mut pieces = vec![];
    let s = s.trim().trim_start_matches('-');
    for ch in s.chars() {
        match ch {
            '(' => depth += 1,
            ')' => depth -= 1,
            _ => {}
        }
        if ch == '*' && depth == 0 {
            pieces.push(std::mem::take(&mut cur));
        } else {
            cur.push(ch);
        }
    }
    pieces.push(cur);
    for p in pieces {
        let p = p.trim().to_string();
        // a trailing ^k outside the parentheses
        let (base, m) = match p.rfind(")^") {
            Some(i) if p.starts_with('(') => (p[..=i].to_string(), p[i + 2..].parse().unwrap()),
            _ => match p.split_once('^') {
                Some((b, k)) if !b.contains('(') && b.chars().all(|c| c.is_alphabetic()) => {
                    (b.to_string(), k.parse().unwrap())
                }
                _ => (p.clone(), 1),
            },
        };
        out.push((base, m));
    }
    out
}

fn strip(s: &str) -> String {
    let s = s.trim();
    if s.starts_with('(') && s.ends_with(')') {
        s[1..s.len() - 1].to_string()
    } else {
        s.to_string()
    }
}

#[test]
fn factor_vandermonde() {
    let t = std::time::Instant::now();
    let v4 = run("factor(det([1 a a^2 a^3; 1 b b^2 b^3; 1 c c^2 c^3; 1 d d^2 d^3]))");
    let f4 = split_product(&v4);
    assert_eq!(f4.len(), 6, "{}", v4);
    for (g, m) in &f4 {
        assert_eq!(*m, 1);
        assert_eq!(strip(g).len(), 3, "{}", v4); // each is a difference like a-b
    }
    let v5 = run(
        "factor(det([1 a a^2 a^3 a^4; 1 b b^2 b^3 b^4; 1 c c^2 c^3 c^4; 1 d d^2 d^3 d^4; 1 e e^2 e^3 e^4]))",
    );
    let f5 = split_product(&v5);
    assert_eq!(f5.len(), 10, "{}", v5);
    assert!(
        t.elapsed().as_secs_f64() < 5.0,
        "too slow: {:?}",
        t.elapsed()
    );
    // the product is still the determinant
    assert_eq!(
        run(&format!(
            "expand({} - det([1 a a^2 a^3; 1 b b^2 b^3; 1 c c^2 c^3; 1 d d^2 d^3]))",
            v4
        )),
        "0"
    );
}

#[test]
fn factor_reaches_a_fixed_point() {
    let cases = [
        (
            "factor(expand((a-c)*(a-d)*(b-c)*(b-d)*(c-d)))",
            "(a-c)*(a-d)*(b-c)*(b-d)*(c-d)",
        ),
        (
            "factor(expand((a-b)*(a-c)*(a-d)*(b-c)*(b-d)))",
            "(a-b)*(a-c)*(a-d)*(b-c)*(b-d)",
        ),
        (
            "factor(b^2*c-b^2*d-b*c^2+b*d^2+c^2*d-c*d^2)",
            "(b-c)*(b-d)*(c-d)",
        ),
        (
            "factor(expand((a-c)^2*(a*b+c+1)*(b^2-c*d+3)^3))",
            "(a-c)^2*(b^2-c*d+3)^3*(a*b+c+1)",
        ),
    ];
    for (code, want) in cases {
        assert_eq!(run(code), want, "{}", code);
    }
}

/// random products of irreducible linear and quadratic factors in four
/// variables: factor(expand(p)) gives as many factors as went in, each comes
/// back unchanged from factor, and their product is p
#[test]
fn factor_property_random_products() {
    let vars = ["a", "b", "c", "d"];
    let mut seed: u64 = 12345;
    let mut rnd = |n: u64| {
        seed = seed
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        (seed >> 33) % n
    };
    let t = std::time::Instant::now();
    for _ in 0..100 {
        let count = 3 + rnd(6) as usize;
        let mut fs = vec![];
        for _ in 0..count {
            let i = rnd(4) as usize;
            let mut j = rnd(4) as usize;
            if j == i {
                j = (i + 1) % 4;
            }
            let k = 1 + rnd(3) as i64;
            let m = 1 + rnd(4) as i64;
            let l = (j + 1 + rnd(2) as usize) % 4;
            let f = match rnd(6) {
                4 => format!(
                    "{}*{}*{} + {}*{} - {}",
                    k,
                    vars[i],
                    vars[j],
                    m,
                    vars[l],
                    k + m
                ),
                5 => format!(
                    "{}*{}^2 + {}*{}*{} + {}",
                    k,
                    vars[i],
                    m,
                    vars[j],
                    vars[l],
                    1 + rnd(3)
                ),
                0 => format!("{}*{} - {}*{} + {}", k, vars[i], m, vars[j], rnd(5)),
                1 => format!("{} + {} + {}", vars[i], vars[j], vars[(j + 1) % 4]),
                2 => format!("{}*{} + {}", vars[i], vars[j], m),
                _ => format!("{}^2 + {}*{} - {}", vars[i], k, vars[j], m),
            };
            fs.push(format!("({})", f));
        }
        let p = fs.join("*");
        let got = run(&format!("factor(expand({}))", p));
        assert!(!got.starts_with("ERROR"), "{} -> {}", p, got);
        let pieces = split_product(&got);
        let total: u32 = pieces
            .iter()
            .filter(|(g, _)| g.parse::<i64>().is_err())
            .map(|(_, m)| *m)
            .sum();
        assert_eq!(total as usize, count, "{} -> {}", p, got);
        for (g, _) in &pieces {
            if g.parse::<i64>().is_ok() {
                continue;
            }
            let again = run(&format!("factor({})", g));
            assert_eq!(strip(&again), strip(g), "factor({}) in {}", g, p);
        }
        assert_eq!(run(&format!("expand({} - ({}))", got, p)), "0", "{}", p);
    }
    assert!(
        t.elapsed().as_secs_f64() < 60.0,
        "too slow: {:?}",
        t.elapsed()
    );
}

#[test]
fn limits_of_merged_exponentials() {
    let cases = [
        ("limit((1+1/x)^(x^2)*exp(-x), x, inf)", "1/sqrt(e)"),
        ("limit((1+2/x)^(x^2)*exp(-2*x), x, inf)", "1/exp(2)"),
        ("limit(x^(1/x), x, inf)", "1"),
        ("limit((cos(1/x))^(x^2), x, inf)", "1/sqrt(e)"),
        ("limit(exp(x^2*log(1+1/x) - x), x, inf)", "1/sqrt(e)"),
        ("limit(x^2*log(1+1/x) - x, x, inf)", "-1/2"),
        ("limit((1+1/x)^x, x, inf)", "e"),
        ("limit(3*(1+1/x)^(x^2)*exp(-x), x, inf)", "3/sqrt(e)"),
        // earlier fix that must keep passing
        ("limit((sin(tan(x)) - tan(sin(x)))/x^7, x, 0)", "-1/30"),
    ];
    for (code, want) in cases {
        assert_eq!(run(code), want, "{}", code);
    }
}

#[test]
fn version_command() {
    let v = env!("CARGO_PKG_VERSION");
    for code in ["version", "version()", "s = version; s"] {
        let got = run(code);
        assert!(
            got.trim_start_matches('"').starts_with(v),
            "{} -> {}",
            code,
            got
        );
    }
    assert!(run("version(1)").starts_with("ERROR"));
    // a variable of that name still wins
    assert_eq!(run("version = 3; version + 1"), "4");
}

#[test]
fn half_integer_bessel_is_elementary() {
    let cases = [
        (
            "simplify(besselj(1/2, x))",
            "sqrt(2)*sin(x)/(sqrt(pi)*sqrt(x))",
        ),
        ("besselj(-1/2, x)", "sqrt(2)*cos(x)/(sqrt(pi)*sqrt(x))"),
        ("bessely(1/2, x)", "-sqrt(2)*cos(x)/(sqrt(pi)*sqrt(x))"),
        ("besseli(1/2, x)", "sqrt(2)*sinh(x)/(sqrt(pi)*sqrt(x))"),
        (
            "besselj(3/2, x)",
            "sqrt(2)*(sin(x)-x*cos(x))/(sqrt(pi)*x^(3/2))",
        ),
        (
            "dsolve(x^2*d(y,x,2) + x*d(y,x) + (x^2 - 1/4)*y == 0, y, x)",
            "C1*sin(x)/sqrt(x)+C2*cos(x)/sqrt(x)",
        ),
    ];
    for (code, want) in cases {
        assert_eq!(run(code), want, "{}", code);
    }
    // the elementary forms agree with the numeric Bessel functions
    for (f, nu) in [
        ("besselj", "5/2"),
        ("bessely", "-3/2"),
        ("besseli", "-5/2"),
        ("bessely", "7/2"),
    ] {
        let exact = run(&format!("eval({}({}, 17/10))", f, nu));
        let float = run(&format!("eval({}({}, 1.7))", f, nu));
        let (a, b): (f64, f64) = (exact.parse().unwrap(), float.parse().unwrap());
        assert!(
            (a - b).abs() < 1e-12 * a.abs().max(1.0),
            "{} {}: {} vs {}",
            f,
            nu,
            a,
            b
        );
    }
}

#[test]
fn nested_square_roots() {
    let cases = [
        ("simplify(sqrt(5+2*sqrt(6)))", "sqrt(2)+sqrt(3)"),
        ("sqrt(5-2*sqrt(6))", "sqrt(3)-sqrt(2)"),
        ("sqrt(7-4*sqrt(3))", "2-sqrt(3)"),
        ("sqrt(4+2*sqrt(3))", "sqrt(3)+1"),
        // no rational denesting: left alone
        ("sqrt(1+sqrt(2))", "sqrt(sqrt(2)+1)"),
        (
            "solve(x^4 - 10*x^2 + 1 == 0, x)",
            "[-(sqrt(2)+sqrt(3)), sqrt(2)-sqrt(3), sqrt(3)-sqrt(2), sqrt(2)+sqrt(3)]",
        ),
    ];
    for (code, want) in cases {
        assert_eq!(run(code), want, "{}", code);
    }
}

#[test]
fn limits_with_factorial_and_gamma_at_infinity() {
    let cases = [
        (
            "limit(factorial(n)/(n^n*exp(-n)*sqrt(n)), n, inf)",
            "sqrt(2)*sqrt(pi)",
        ),
        (
            "limit(gamma(n+1)/(n^n*exp(-n)*sqrt(n)), n, inf)",
            "sqrt(2)*sqrt(pi)",
        ),
        ("limit(gamma(x+1)/(gamma(x+1/2)*sqrt(x)), x, inf)", "1"),
        ("limit(log(factorial(n))/(n*log(n)), n, inf)", "1"),
        ("limit(factorial(n)^(1/n)/n, n, inf)", "1/e"),
        (
            "limit(factorial(2*n)/(4^n*factorial(n)^2)*sqrt(n), n, inf)",
            "1/sqrt(pi)",
        ),
        ("limit(gamma(x+a)/(gamma(x)*x^a), x, inf)", "1"),
        (
            "limit(n*(factorial(n)/(sqrt(2*pi*n)*(n/e)^n) - 1), n, inf)",
            "1/12",
        ),
        ("limit(binomial(2*n, n)*sqrt(n)/4^n, n, inf)", "1/sqrt(pi)"),
        ("limit(binomial(n, 2)/n^2, n, inf)", "1/2"),
        ("limit(2^n/factorial(n), n, inf)", "0"),
        ("limit(factorial(n)/2^n, n, inf)", "inf"),
        ("limit(n^n/factorial(n), n, inf)", "inf"),
        ("limit(factorial(n)/factorial(n+1), n, inf)", "0"),
        // finite points stay with the other rules
        ("limit(gamma(x), x, 2)", "1"),
    ];
    for (code, want) in cases {
        let t = std::time::Instant::now();
        assert_eq!(run(code), want, "{}", code);
        assert!(
            t.elapsed().as_secs_f64() < 10.0,
            "{} took {:?}",
            code,
            t.elapsed()
        );
    }
}
