//! The Risch algorithm: elementary antiderivatives it finds, and integrands it
//! proves have none.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;
use galileo_rs::risch::{Verdict, risch};

fn expr(code: &str) -> galileo_rs::expr::Expr {
    let mut s = Session::tidy();
    let mut last = None;
    for r in s.run(code) {
        if let Ok(Output::Value(v)) = r {
            last = Some(v);
        }
    }
    last.expect(code)
}

fn verdict(code: &str) -> Verdict {
    risch(&expr(code), "x")
}

/// the antiderivative Galileo gives, as an expression
fn antiderivative(f: &str, x: &str, lets: &[(String, String)]) -> Option<galileo_rs::expr::Expr> {
    let mut s = Session::tidy();
    let mut code = String::new();
    for (a, b) in lets {
        code.push_str(&format!("{} = {};\n", a, b));
    }
    code.push_str(&format!("integrate({}, {})", f, x));
    let mut last = None;
    for r in s.run(&code) {
        last = Some(r);
    }
    match last? {
        Ok(Output::Value(v)) => Some(v),
        _ => None,
    }
}

fn has_special(e: &galileo_rs::expr::Expr) -> bool {
    use galileo_rs::expr::Expr::*;
    match e {
        Apply(n, a) => n != "rootsum" || a.iter().any(has_special),
        Add(v) | Mul(v) => v.iter().any(has_special),
        Pow(a, b) => has_special(a) || has_special(b),
        Func(_, a) => has_special(a),
        _ => false,
    }
}

/// Across the benchmark's antiderivatives (all solved by Galileo), the Risch
/// algorithm never claims "no elementary antiderivative" for an integrand whose
/// antiderivative is elementary.
#[test]
fn never_wrong_on_the_benchmark() {
    let mut counts = [0usize; 3];
    let mut bad = vec![];
    for file in ["problems.txt", "problems2.txt", "problems3.txt"] {
        let text = std::fs::read_to_string(format!(
            "{}/tests/bench/{}",
            env!("CARGO_MANIFEST_DIR"),
            file
        ))
        .unwrap();
        for line in text.lines() {
            if !line.starts_with("int ;") {
                continue;
            }
            let mut parts: Vec<&str> = line.split(" ; ").map(|s| s.trim()).collect();
            let mut lets = vec![];
            while parts.len() > 4 {
                let last = parts.pop().unwrap();
                if let Some(l) = last.strip_prefix("let=") {
                    for p in l.split(',') {
                        let (a, b) = p.split_once(':').unwrap();
                        lets.push((a.to_string(), b.to_string()));
                    }
                }
            }
            let (id, f, x) = (parts[1], parts[2], parts[3]);
            if !lets.is_empty() {
                continue;
            }
            match risch(&expr(f), x) {
                Verdict::Elementary(_) | Verdict::ElementaryNoForm => counts[0] += 1,
                Verdict::NonElementary => {
                    counts[1] += 1;
                    match antiderivative(f, x, &lets) {
                        Some(a) if !has_special(&a) => {
                            bad.push(format!("{} {} = {}", id, f, show(&a)))
                        }
                        _ => {}
                    }
                }
                Verdict::Unknown => counts[2] += 1,
            }
        }
    }
    println!(
        "elementary {}, non-elementary {}, unknown {}",
        counts[0], counts[1], counts[2]
    );
    assert!(bad.is_empty(), "claimed non-elementary: {:#?}", bad);
}

/// the result of the last line and the notes, with explain = "brief"
fn run(code: &str) -> (String, String) {
    let mut s = Session::tidy();
    let mut last = String::new();
    let mut notes = vec![];
    for (r, _, ns) in s.run_notes(code) {
        notes.extend(ns.into_iter().map(|n| n.plain));
        last = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    (last, notes.join("\n"))
}

#[test]
fn proves_there_is_no_elementary_antiderivative() {
    for f in [
        "exp(-x^2)",
        "exp(x^2)",
        "exp(x)/x",
        "exp(x)/x^2",
        "1/log(x)",
        "sin(x)/x",
        "cos(x)/x",
        "exp(x)*log(x)",
        "exp(exp(x))",
        "log(x)/(1 - x)",
        "log(1 + x)/x",
        "x/tan(x)",
        "x^x",
        "exp(x)*sin(x)/x",
        "exp(-x^2)*x^4",
        "sin(x)*log(x)",
        "exp(x)/x + exp(x)*log(x) + sin(x)/x - cos(x)/x^2",
    ] {
        assert_eq!(verdict(f), Verdict::NonElementary, "{}", f);
    }
}

#[test]
fn finds_elementary_antiderivatives() {
    for (f, want) in [
        ("x*exp(x)", "exp(x)*(x-1)"),
        ("x*log(x)", "x^2*(2*log(x)-1)/4"),
        ("log(x)^2", "x*(log(x)^2-2*log(x)+2)"),
        ("exp(x)*(1/x + log(x))", "exp(x)*log(x)"),
        ("(log(x) - 1)/log(x)^2", "x/log(x)"),
        ("exp(x^2)*(1 + 2*x^2)", "exp(x^2)*x"),
        ("x^x*(1 + log(x))", "x^x"),
        ("exp(x)/(exp(x) + 1)", "log(exp(x)+1)"),
        ("1/(exp(x) + 1)", "x-log(exp(x)+1)"),
        ("exp(2*x) + exp(x/2)", "exp(2*x)/2+2*exp(x/2)"),
        ("x^k", "x^(k+1)/(k+1)"),
        ("log(x^2 + 1)", "x*log(x^2+1)-2*x+2*atan(x)"),
    ] {
        assert!(matches!(verdict(f), Verdict::Elementary(_)), "{}", f);
        assert_eq!(run(&format!("integrate({}, x)", f)).0, want, "{}", f);
    }
    // trigonometric and hyperbolic integrands: known to be elementary, the answer
    // in their own terms comes from the rules
    for f in [
        "exp(2*x)*cos(3*x)*sin(x)",
        "(1 + sin(x))*exp(x)/(1 + cos(x))",
        "x*cos(x)",
        "tanh(x)",
    ] {
        assert_eq!(verdict(f), Verdict::ElementaryNoForm, "{}", f);
    }
}

#[test]
fn integrate_says_when_there_is_no_elementary_antiderivative() {
    let (r, _) = run("integrate(x^x, x)");
    assert!(
        r.contains("has no elementary antiderivative (the Risch algorithm proves it)"),
        "{}",
        r
    );
    let (r, notes) = run("integrate(exp(x)*log(x), x)");
    assert_eq!(r, "exp(x)*log(x)-expint(x)");
    assert!(notes.contains("special function, expint"), "{}", notes);
    let (r, notes) = run("integrate(exp(-x^2), x)");
    assert_eq!(r, "sqrt(pi)*erf(x)/2");
    assert!(
        notes.contains("No elementary antiderivative exists"),
        "{}",
        notes
    );
    // an elementary answer gets no such note
    let (r, notes) = run("integrate(x*exp(x), x)");
    assert_eq!(r, "exp(x)*(x-1)");
    assert!(!notes.contains("No elementary"), "{}", notes);
}
