//! The ECC lab commands: curves and points, counting, challenges, the discrete
//! logarithm methods, the scoreboard, and their brief and teach explanations.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

/// The last value (errors as "ERROR ...") and its notes (plain text)
fn run(code: &str) -> (String, String) {
    let mut s = Session::new();
    let mut last = String::new();
    let mut notes = String::new();
    for (r, _, n) in s.run_notes(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v).split_whitespace().collect::<Vec<_>>().join(" "),
            Ok(o) => o.render(),
            Err(e) => format!("ERROR {}", e),
        };
        notes = n
            .into_iter()
            .map(|n| n.plain)
            .collect::<Vec<_>>()
            .join("\n");
    }
    (last, notes)
}

fn last(code: &str) -> String {
    run(code).0
}

/// the numbers in a printed row such as [1.01, 0.51]
fn numbers(text: &str) -> Vec<f64> {
    text.split(|c: char| !(c.is_ascii_digit() || c == '.' || c == '-' || c == 'e'))
        .filter_map(|t| t.parse().ok())
        .collect()
}

const E: &str = "E = ec(2, 3, 97); P = [3 91]; ";
const T: &str = "explain = \"teach\"; ";

#[test]
fn curves_and_points() {
    assert_eq!(last("ec(2, 3, 97)"), "{a: 2, b: 3, p: 97}");
    assert_eq!(last("ec(-1, 100, 97)"), "{a: 96, b: 3, p: 97}");
    assert_eq!(last("E = ec(2, 3, 97); E.p"), "97");
    assert_eq!(last(&format!("{E}ecpoint(E, 3)")), "[3, 91]");
    assert_eq!(last(&format!("{E}econ(E, P)")), "true");
    assert_eq!(last(&format!("{E}econ(E, [3 90])")), "false");
    assert_eq!(last(&format!("{E}econ(E, [])")), "true");
    assert_eq!(last(&format!("{E}ecneg(E, P)")), "[3, 6]");
    assert_eq!(last(&format!("{E}size(ecpoints(E))")), "[99, 2]");
    assert_eq!(
        last("ecpoints(ec(-1, 0, 5))"),
        "[0, 0; 1, 0; 2, 1; 2, 4; 3, 3; 3, 2; 4, 0]"
    );
}

#[test]
fn the_group_law() {
    assert_eq!(last("ecadd(ec(-1, 0, 5), [2 1], [2 1])"), "[0, 0]");
    assert_eq!(last("ecmul(ec(-1, 0, 5), 8, [2 1])"), "[]");
    assert_eq!(last(&format!("{E}ecadd(E, P, P)")), "[80, 87]");
    assert_eq!(last(&format!("{E}ecmul(E, 2, P)")), "[80, 87]");
    assert_eq!(last(&format!("{E}ecmul(E, 4, P)")), "[3, 6]");
    assert_eq!(last(&format!("{E}ecmul(E, 5, P)")), "[]");
    assert_eq!(last(&format!("{E}ecmul(E, 0, P)")), "[]");
    assert_eq!(last(&format!("{E}ecmul(E, -1, P)")), "[3, 6]");
    assert_eq!(last(&format!("{E}ecadd(E, P, ecneg(E, P))")), "[]");
    assert_eq!(last(&format!("{E}ecadd(E, P, [])")), "[3, 91]");
    assert_eq!(
        last(&format!("{E}ecadd(E, ecmul(E, 2, P), ecmul(E, 3, P))")),
        "[]"
    );
    // a large multiplier on a large curve agrees with adding in two parts
    assert_eq!(
        last(
            "F = ec(-3, 7, nextprime(2^61)); G = ecpoint(F, 5); A = ecmul(F, 10^18 + 9, G); B = ecadd(F, ecmul(F, 10^18, G), ecmul(F, 9, G)); econ(F, A) && A(1) == B(1) && A(2) == B(2)"
        ),
        "true"
    );
}

#[test]
fn counting_and_orders() {
    assert_eq!(last("eccount(ec(2, 3, 97))"), "100");
    assert_eq!(last("eccount(ec(5, 7, 1009))"), "966");
    assert_eq!(last("eccount(ec(123, 456, 10007))"), "10152");
    assert_eq!(last("eccount(ec(1, 1, 65537))"), "65582");
    assert_eq!(last(&format!("{E}ecorder(E, P)")), "5");
    assert_eq!(last(&format!("{E}ecorder(E, [])")), "1");
    // the order of every point divides the number of points
    assert_eq!(
        last("F = ec(5, 7, 1009); G = ecpoint(F, 2); mod(eccount(F), ecorder(F, G))"),
        "0"
    );
}

#[test]
fn errors_say_what_is_wrong() {
    assert!(last("ec(0, 0, 7)").contains("singular"));
    assert!(last("ec(1, 1, 15)").contains("prime"));
    assert!(last("ec(1, 1)").contains("usage: ec(a, b, p)"));
    assert!(last(&format!("{E}ecadd(E, [1 1], P)")).contains("not on the curve"));
    assert!(last(&format!("{E}ecadd(E, 5, P)")).contains("a point is a row"));
    assert!(last("ecadd(3, [1 2], [1 2])").contains("expected a curve"));
    assert!(last("ecpoints(ec(1, 1, 65537))").contains("too large"));
    assert!(last("ecproblem(5)").contains("outside"));
    assert!(last("eclabrun(\"foo\", ecproblem(10, 1))").contains("unknown method"));
    assert!(last("eclabrun(\"rho\", 5)").contains("expected a challenge"));
    assert!(last("ecscoreboard(\"qs\")").contains("a method is one of"));
}

#[test]
fn challenges_are_seeded() {
    let a = last("ecproblem(20, 1)");
    assert_eq!(a, last("ecproblem(20, 1)"));
    assert_ne!(a, last("ecproblem(20, 2)"));
    for part in ["E: {a: ", "G: [", "n: ", "N: ", "bits: 20", "k: ", "Q: ["] {
        assert!(a.contains(part), "{} in {}", part, a);
    }
    let c = "c = ecproblem(20, 1); ";
    assert_eq!(last(&format!("{c}isprime(c.n) && c.n == c.N")), "true");
    assert_eq!(last(&format!("{c}c.E.p > 2^19 && c.E.p < 2^20")), "true");
    assert_eq!(
        last(&format!(
            "{c}R = ecmul(c.E, c.k, c.G); Q = c.Q; R(1) == Q(1) && R(2) == Q(2)"
        )),
        "true"
    );
    assert_eq!(last(&format!("{c}ecmul(c.E, c.n, c.G)")), "[]");
}

#[test]
fn every_method_finds_the_secret() {
    for bits in [10, 16, 24] {
        for m in ["naive", "bsgs", "rho", "ph"] {
            if m == "naive" && bits > 16 {
                continue;
            }
            let code = format!(
                "c = ecproblem({bits}, 3); r = eclabrun(\"{m}\", c); r.solved && r.k == c.k && r.work > 0"
            );
            assert_eq!(last(&code), "true", "{}", code);
        }
    }
    // a method that would pass the limit gives up at once
    assert_eq!(
        last("r = eclabrun(\"naive\", ecproblem(40, 1)); [r.k, r.work]"),
        "[-1, 0]"
    );
    assert_eq!(
        last("r = eclabrun(\"bsgs\", ecproblem(40, 1), 1000); r.solved"),
        "false"
    );
    assert_eq!(
        last("r = eclabrun(\"rho\", ecproblem(30, 1)); r.bits"),
        "30"
    );
}

#[test]
fn a_smooth_order_is_weak() {
    let w = "w = ecweakproblem(32, 1); ";
    // every prime factor of the number of points is below sqrt(p)
    let f = numbers(&last(&format!("{w}ifactor(w.N)")));
    let p = numbers(&last(&format!("{w}w.E.p")))[0];
    assert!(
        f.len() >= 2 && f.iter().step_by(2).all(|q| q * q < p),
        "{:?} {}",
        f,
        p
    );
    assert_eq!(
        last(&format!(
            "{w}a = eclabrun(\"ph\", w); b = eclabrun(\"bsgs\", w); a.solved && b.solved && a.k == w.k && 4*a.work < b.work"
        )),
        "true"
    );
}

#[test]
fn the_scoreboard_fits_the_theory() {
    // stepping costs k itself, anywhere below n: many trials steady the median
    let e = numbers(&last(
        "s = ecscoreboard(\"naive\", [8 10 12 14 16], 25); s.exponent",
    ));
    assert!(e.len() == 1 && (e[0] - 1.0).abs() < 0.15, "{:?}", e);
    let (e, note) = run("s = ecscoreboard([\"naive\" \"bsgs\" \"rho\"], 12:4:28, 7); s.exponent");
    let _ = note;
    let e = numbers(&e);
    assert_eq!(e.len(), 3, "{:?}", e);
    assert!(
        (e[1] - 0.5).abs() < 0.1 && (e[2] - 0.5).abs() < 0.1,
        "{:?}",
        e
    );
    let (_, note) = run("ecscoreboard({\"bsgs\", \"rho\"}, [8 12], 2)");
    assert!(
        note.contains("8 bits: bsgs") && note.contains("Fitted growth"),
        "{}",
        note
    );
    assert_eq!(
        last("s = ecscoreboard(\"bsgs\", [8 12 16], 2); size(s.work)"),
        "[3, 2]"
    );
    assert_eq!(
        last("s = ecscoreboard(\"naive\", [8 40], 1); w = s.work; w(2, 2)"),
        "-1"
    );
}

#[test]
fn plots_draw() {
    for code in [
        "ecplot(ec(2, 3, 97))",
        "ecscoreplot(ecscoreboard([\"bsgs\" \"rho\"], [8 12 16], 2))",
    ] {
        let (v, note) = run(code);
        assert!(!v.starts_with("ERROR") && !v.is_empty(), "{}: {}", code, v);
        assert!(!note.is_empty(), "{}", code);
    }
    assert!(last("ecscoreplot(5)").contains("expected the result of ecscoreboard"));
}

#[test]
fn brief_notes_say_what_was_found() {
    let n = |code: &str| run(code).1;
    assert!(n("ec(2, 3, 97)").contains("y^2 = x^3 + 2*x + 3 mod 97"));
    assert!(n("F = ec(2, 3, 97); eccount(F)").contains("Hasse"));
    assert!(n(&format!("{E}ecadd(E, P, P)")).contains("tangent"));
    assert!(n(&format!("{E}ecmul(E, 4, P)")).contains("point additions"));
    assert!(n(&format!("{E}ecorder(E, P)")).contains("5*P = []"));
    assert!(n("ecproblem(16, 1)").contains("Find k with Q = k*G"));
    assert!(n("ecweakproblem(16, 1)").contains("prime factors below sqrt(p)"));
    assert!(n("c = ecproblem(16, 1); eclabrun(\"rho\", c)").contains("rho found k = "));
    assert!(n("c = ecproblem(40, 1); eclabrun(\"naive\", c)").contains("gave up"));
    // a command without a note of its own explains itself by its help
    assert!(n(&format!("{E}ecneg(E, P)")).contains("ecneg"));
}

#[test]
fn teach_notes_walk_through_the_numbers() {
    let n = |code: &str| run(&format!("{T}{code}")).1;
    let t = n("ec(2, 3, 97)");
    assert!(
        t.contains("not singular") && t.contains("between 79 and 117"),
        "{}",
        t
    );
    // the chord through [3, 91] and [80, 87]: slope (87 - 91)/(80 - 3) = 93/77 mod 97
    let t = n(&format!("{E}ecadd(E, P, [80 87])"));
    assert!(
        t.contains("slope s = (y2 - y1)/(x2 - x1)") && t.contains("93/77 mod 97"),
        "{}",
        t
    );
    assert!(t.contains("So P + Q = [80, 10]"), "{}", t);
    let t = n(&format!("{E}ecadd(E, P, P)"));
    assert!(
        t.contains("tangent at P") && t.contains("So P + Q = [80, 87]"),
        "{}",
        t
    );
    assert!(n(&format!("{E}ecadd(E, P, [3 6])")).contains("vertical"));
    assert!(n(&format!("{E}ecadd(E, P, [])")).contains("zero of the group"));
    assert!(n(&format!("{E}ecmul(E, 5, P)")).contains("101 in binary"));
    assert!(n("F = ec(2, 3, 97); eccount(F)").contains("Counted one x at a time"));
    assert!(n("F = ec(5, 7, 1009); eccount(F)").contains("Baby steps and giant steps"));
    assert!(n(&format!("{E}ecorder(E, P)")).contains("100 = 2^2 * 5^2"));
    assert!(n("ecproblem(16, 1)").contains("Going forward is cheap"));
    assert!(n("ecweakproblem(16, 1)").contains("one small problem per prime factor"));
    let c = "c = ecproblem(16, 1); ";
    assert!(
        n(&format!("{c}eclabrun(\"naive\", c)")).contains("every extra bit of n doubles the work")
    );
    assert!(n(&format!("{c}eclabrun(\"bsgs\", c)")).contains("baby steps"));
    assert!(n(&format!("{c}eclabrun(\"rho\", c)")).contains("Two walkers"));
    assert!(n(&format!("{c}eclabrun(\"ph\", c)")).contains("Chinese remainder theorem"));
    assert!(n("ecscoreboard(\"bsgs\", [8 12], 2)").contains("128 bits of security"));
}

#[test]
fn help_covers_every_command() {
    for name in [
        "ec",
        "econ",
        "ecpoint",
        "ecpoints",
        "ecplot",
        "ecadd",
        "ecneg",
        "ecmul",
        "eccount",
        "ecorder",
        "ecproblem",
        "ecweakproblem",
        "eclabrun",
        "ecscoreboard",
        "ecscoreplot",
    ] {
        let h = galileo_rs::help::help(Some(name));
        assert!(h.contains(name) && h.len() > 80, "{}: {}", name, h);
    }
    assert!(
        galileo_rs::help::help(None)
            .contains("ECC lab: ec, ecadd, eccount, ecproblem, eclabrun, ecscoreboard")
    );
}
