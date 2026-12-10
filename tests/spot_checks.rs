//! Gaps found by spot checks: limits whose leading terms cancel to high
//! order (series fallback), and integers with a 17- to 20-digit factor that
//! plain factor and ifactor must split without extra effort.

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

#[test]
fn limits_by_series() {
    let cases = [
        ("limit((sin(tan(x)) - tan(sin(x)))/x^7, x, 0)", "-1/30"),
        ("limit((sin(tan(x)) - tan(sin(x)))/x^9, x, 0)", "-inf"),
        ("limit((sin(tan(x)) - tan(sin(x)))/x^8, x, 0, left)", "inf"),
        (
            "limit((sin(tan(x)) - tan(sin(x)))/x^8, x, 0, right)",
            "-inf",
        ),
        ("limit((sin(tan(x)) - tan(sin(x)))/x^6, x, 0)", "0"),
        ("limit((sinh(asin(x)) - asin(sinh(x)))/x^7, x, 0)", "-1/45"),
        (
            "limit((exp(x) - 1 - x - x^2/2 - x^3/6 - x^4/24)/x^5, x, 0)",
            "1/120",
        ),
        ("limit(x^2*(cos(1/x) - 1), x, inf)", "-1/2"),
    ];
    for (code, want) in cases {
        assert_eq!(run(code), want, "{}", code);
    }
    // an odd pole from both sides still has no limit
    assert!(run("limit((sin(tan(x)) - tan(sin(x)))/x^8, x, 0)").contains("does not exist"));
}

#[test]
fn inverse_trig_series() {
    assert_eq!(
        run("laurent(sinh(asin(x)) - asin(sinh(x)), x, 0, 9)"),
        "-x^7/45-x^9/27"
    );
    assert_eq!(
        run("laurent(acos(x) + asinh(x) + atanh(x), x, 0, 5)"),
        "pi/2+x+x^5/5"
    );
}

#[test]
fn factor_finds_a_17_digit_factor() {
    let want = "[ 59649589127497217, 1; 5704689200685129054721, 1]";
    assert_eq!(run("ifactor(2^128 + 1)"), want);
    assert_eq!(run("factor(2^128 + 1)"), want);
    // the same number given as a value, with no form to read
    assert_eq!(
        run("n = 340282366920938463463374607431768211457; ifactor(n)"),
        want
    );
    // a semiprime with no algebraic form: two 18-digit primes
    let p = "100000000000000003";
    let q = "100000000000000013";
    let n = run(&format!("{} * {}", p, q));
    assert_eq!(
        run(&format!("ifactor({})", n)),
        format!("[{}, 1; {}, 1]", p, q)
    );
}
