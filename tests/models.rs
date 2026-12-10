//! Statistical models from formulas: fit (least squares, factors, logistic,
//! nonlinear) and anova, checked against hand-worked answers.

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
    last.replace('\n', "")
}

fn num(code: &str) -> f64 {
    let r = one(code);
    r.parse().unwrap_or_else(|_| panic!("{} gave {}", code, r))
}

#[test]
fn least_squares() {
    for (code, want) in [
        ("x = [1 2 3 4]; y = [3 5 7 9]; fit(y ~ x)", "2*x+1"),
        (
            "x = [1 2 3 4 5]; y = [1 4 9 16 26]; fit(y ~ x + x^2)",
            "8*x^2/7-23*x/35+3/5",
        ),
        (
            "d = {x: [1 2 3 4 5], y: [21/10 39/10 31/5 39/5 101/10]}; fit(y ~ x, d)",
            "199*x/100+1/20",
        ),
        (
            "d = {x: [1 2 3 4 5 6], y: [2 3 5 4 6 7]}; fit(y ~ x - 1, d)",
            "111*x/91",
        ),
        (
            "d = {x1: [1 2 3 4 5 6], x2: [2 1 4 3 6 5], y: [3 4 8 8 12 12]}; fit(y ~ x1 + x2, d)",
            "59*x1/48+43*x2/48+19/48",
        ),
        // a text column is a factor: one 0/1 column per level after the first
        (
            "d = {g: [\"a\" \"a\" \"b\" \"b\" \"c\" \"c\"], y: [1 2 4 5 7 9]}; fit(y ~ g, d)",
            "{intercept: 3/2, g_b: 3, g_c: 13/2}",
        ),
        (
            "d = {x: [1 2 3 4 5 6], g: [\"a\" \"b\" \"a\" \"b\" \"a\" \"b\"], y: [2 5 6 9 10 14]}; fit(y ~ x + g, d)",
            "{intercept: -3/8, x: 17/8, g_b: 29/24}",
        ),
    ] {
        assert_eq!(one(code), want, "{}", code);
    }
    assert!(one("y ~ x").starts_with("ERROR y ~ x is a model formula"));
    assert!(one("fit(x, y)").starts_with("ERROR fit and anova take a model formula"));
    assert!(one("d = {x: [1 2 3], y: [1 2]}; fit(y ~ x, d)").starts_with("ERROR the columns"));
}

#[test]
fn logistic_and_nonlinear() {
    // logistic: the data are symmetric about x = 4.5, so P = 1/2 there; the
    // maximum-likelihood slope is 0.594084 (Newton's method on the likelihood)
    let f = "d = {x: [1 2 3 4 5 6 7 8], y: [0 0 1 0 1 0 1 1]}; f = fit(y ~ x, d, \"logistic\");";
    let p = num(&format!("{} eval(subs(f, x, 4.5))", f));
    assert!((p - 0.5).abs() < 1e-9, "{}", p);
    let slope = num(&format!(
        "{} eval(log(subs(f, x, 5)/(1 - subs(f, x, 5))) - log(subs(f, x, 4)/(1 - subs(f, x, 4))))",
        f
    ));
    assert!((slope - 0.594084360198578).abs() < 1e-9, "{}", slope);
    assert!(one(&format!("{} f", f)).starts_with("1/(exp(2.67"));
    // nonlinear: y = a e^(b x), from the default start and from a record
    let a = num(
        "d = {x: [0 1 2 3 4], y: [1 2.7 7.4 20.1 54.6]}; f = fit(y ~ a*exp(b*x), d); eval(subs(f, x, 0))",
    );
    assert!((a - 1.0016).abs() < 1e-3, "{}", a);
    let b = num(
        "d = {x: [0 1 2 3 4], y: [1 2.7 7.4 20.1 54.6]}; f = fit(y ~ a*exp(b*x), d, {a: 1, b: 0.5}); eval(log(subs(f, x, 1)/subs(f, x, 0)))",
    );
    assert!((b - 0.99962).abs() < 1e-4, "{}", b);
}

#[test]
fn analysis_of_variance() {
    assert_eq!(
        one(
            "d = {g: [\"a\" \"a\" \"b\" \"b\" \"c\" \"c\"], y: [1 2 4 5 7 9]}; r = anova(y ~ g, d); [r.ss, r.ms]"
        ),
        "[127/3, 3, 127/6, 1]"
    );
    let p = num(
        "d = {g: [\"a\" \"a\" \"b\" \"b\" \"c\" \"c\"], y: [1 2 4 5 7 9]}; r = anova(y ~ g, d); P = r.p; P(1)",
    );
    assert!((p - 0.017024).abs() < 1e-5, "{}", p);
    assert_eq!(
        one(
            "d = {x: [1 2 3 4 5 6], g: [\"a\" \"b\" \"a\" \"b\" \"a\" \"b\"], y: [2 5 6 9 10 14]}; r = anova(y ~ x + g, d); r.ss"
        ),
        "[3042/35, 841/420, 5/12]"
    );
    assert_eq!(
        one(
            "d = {g: [\"a\" \"a\" \"b\" \"b\" \"c\" \"c\"], y: [1 2 4 5 7.5 9]}; r = anova(y ~ g, d); r.ss"
        ),
        "[45.75, 2.125]"
    );
}

#[test]
fn kaplan_meier() {
    // the 6-MP leukemia data (Gehan): the textbook survival estimates and log-rank chi-square
    let mp = "[6 6 6 7 10 13 16 22 23 6 9 10 11 17 19 20 25 32 32 34 35]";
    let ev = "[1 1 1 1 1 1 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0]";
    assert_eq!(
        one(&format!("survival({}, {})", mp, ev)),
        "{t: [6, 7, 10, 13, 16, 22, 23], s: [6/7, 96/119, 64/85, 176/255, 32/51, 64/119, 160/357], n: [21, 17, 15, 12, 11, 7, 6], d: [3, 1, 1, 1, 1, 1, 1]}"
    );
    let placebo = "1 1 2 2 3 4 4 5 5 8 8 8 8 11 11 12 12 15 17 22 23";
    let chi = num(&format!(
        "t = [{} {}]; e = [{} ones(1, 21)]; g = [ones(1, 21) 2*ones(1, 21)]; r = survival(t, e, g); r.chi2",
        &mp[1..mp.len() - 1],
        placebo,
        &ev[1..ev.len() - 1]
    ));
    assert!((chi - 16.7929).abs() < 1e-3, "{}", chi);
    assert!(one("survival([1 2 3 4], [1 0 1 1], [1 1 2 2])").starts_with("{g1: {t: [1], s: [1/2]"));
    assert!(one("survival([1 2 3], [1 2 1])").starts_with("ERROR survival: each event"));
}
