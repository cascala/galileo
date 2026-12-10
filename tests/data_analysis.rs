//! Working with real data files: what the data analysis lessons rely on.
//! Each test pins a behaviour a beginner meets in the first hour with a table:
//! entries read and changed in constant time, missing values that are counted
//! and left out on purpose, comparisons that give masks, columns of words,
//! fits that fit what they say, and numbers shown as numbers in eval mode.

use galileo_rs::eval::Session;
use galileo_rs::print::show;
use galileo_rs::{Output, vfs};
use std::time::Instant;

/// the last result of running `code` (errors as "ERROR ...")
fn last(s: &mut Session, code: &str) -> String {
    let mut out = String::new();
    for r in s.run(code) {
        out = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => o.render(),
            Err(e) => format!("ERROR {}", e),
        };
    }
    out.replace('\n', "")
}

fn one(code: &str) -> String {
    last(&mut Session::new(), code)
}

/// the explanations of the last statement of `code`
fn notes(code: &str) -> String {
    let mut s = Session::new();
    let r = s.run_notes(code);
    r.last()
        .map(|(_, _, n)| {
            n.iter()
                .map(|n| n.plain.clone())
                .collect::<Vec<_>>()
                .join(" ")
        })
        .unwrap_or_default()
}

fn with_file(name: &str, text: &str) -> Session {
    vfs::use_memory();
    vfs::put(name, text.as_bytes().to_vec());
    Session::new()
}

// ---- speed: one entry of a long vector costs the same as of a short one ----

#[test]
fn reading_and_changing_entries_in_a_loop_is_linear() {
    let t = Instant::now();
    let r = one(
        "n = 20000; v = linspace(0, 1, n); w = zeros(1, n); s = 0; for k = 1:n\n s = s + v(k);\n w(k) = 2*v(k);\nend\n[s, w(n)]",
    );
    assert_eq!(r, "[10000.0, 2.0]");
    // copying the vector on each access made this take minutes
    assert!(
        t.elapsed().as_secs_f64() < 5.0,
        "loop over 20000 entries took {:?}",
        t.elapsed()
    );
    let t = Instant::now();
    let r = one(
        "n = 20000; p = {x: linspace(0, 1, n)}; L = {}; for k = 1:n\n L(k) = p.x(k);\nend\nL(n)",
    );
    assert_eq!(r, "1.0");
    assert!(
        t.elapsed().as_secs_f64() < 5.0,
        "record field and list loop took {:?}",
        t.elapsed()
    );
}

#[test]
fn changing_an_entry_leaves_copies_alone() {
    assert_eq!(one("A = [1, 2; 3, 4]; B = A; B(1, 1) = 100; A(1, 1)"), "1");
    assert_eq!(one("M = {1, 2}; N = M; N(1) = 5; M"), "{1, 2}");
    // growing at the end still works, for rows, columns and lists
    assert_eq!(one("r = [1, 2]; r(4) = 7"), "[1, 2, 0, 7]");
    assert_eq!(one("c = [1; 2]; c(3) = 9; c"), "[1; 2; 9]");
    assert_eq!(one("v = [1 2 3]; v(end) = 0; v"), "[1, 2, 0]");
}

// ---- missing values ----

#[test]
fn read_turns_missing_cells_into_nan_and_keeps_na_as_a_word_in_text() {
    let mut s = with_file(
        "/m.csv",
        "id,mass,cont\n1,3750,EU\n2,NA,NA\n3,,AS\n4,4100,NA\n",
    );
    assert_eq!(
        last(&mut s, "d = read(\"/m.csv\"); d.mass"),
        "[3750, NaN, NaN, 4100]"
    );
    // a column of words: NA can mean North America
    assert_eq!(last(&mut s, "d.cont"), "{\"EU\", \"NA\", \"AS\", \"NA\"}");
    assert_eq!(last(&mut s, "sum(isnan(d.mass))"), "2");
    let r = s.run_notes("read(\"/m.csv\")");
    let note: String = r[0].2.iter().map(|n| n.plain.clone()).collect();
    assert!(
        note.contains("mass 2"),
        "read's note counts the missing values: {note}"
    );
}

#[test]
fn nan_is_equal_to_nothing_and_in_no_order() {
    assert_eq!(one("NaN == NaN"), "false");
    assert_eq!(one("NaN ~= NaN"), "true");
    assert_eq!(one("NaN < 1"), "false");
    assert_eq!(one("NaN > 1"), "false");
    assert_eq!(one("isnan([2.5, NaN, 4])"), "[0, 1, 0]");
    assert_eq!(one("isnan(3)"), "false");
}

#[test]
fn forms_with_no_value_give_nan_not_zero() {
    assert_eq!(one("0/0"), "NaN");
    assert_eq!(one("0.0/0.0"), "NaN");
    assert_eq!(one("inf - inf"), "NaN");
    assert_eq!(one("inf/inf"), "NaN");
    assert_eq!(one("0*inf"), "NaN");
    // a ratio with a zero start: the missing entry shows, and the statistics see it
    assert_eq!(one("x = [0 1]; x ./ x"), "[NaN, 1]");
    assert_eq!(one("x = 0; x/x"), "NaN");
    assert!(one("a = [0 2 4]; b = [0 1 2]; mean(a ./ b)").contains("dropnan"));
    assert_eq!(one("a = [0 2 4]; b = [0 1 2]; mean(dropnan(a ./ b))"), "2");
    // dividing anything else by zero is still an error
    assert_eq!(one("1/0"), "ERROR division by zero");
}

#[test]
fn statistics_refuse_missing_values_and_name_the_fix() {
    let e = one("x = [2.5, NaN, 4]; mean(x)");
    assert!(
        e.starts_with("ERROR mean: x has 1 missing value (NaN)") && e.contains("mean(dropnan(x))"),
        "{e}"
    );
    assert!(one("x = [2.5, NaN, 4]; std(x)").contains("dropnan"));
    assert_eq!(one("x = [2.5, NaN, 4]; mean(dropnan(x))"), "3.25");
    // summary and tally leave them out, and say so
    assert_eq!(one("summary([1, NaN, 3])"), "[1.0, 1.5, 2.0, 2.5, 3.0]");
    assert!(notes("summary([1, NaN, 3])").contains("1 missing value (NaN) left out"));
    assert_eq!(one("sort([3, NaN, 1])"), "[1.0, 3.0, NaN]");
}

#[test]
fn dropnan_keeps_the_complete_rows_of_a_table() {
    assert_eq!(one("dropnan({1, NaN, 2})"), "{1, 2}");
    assert_eq!(one("dropnan([1; NaN; 2])"), "[1; 2]");
    assert_eq!(
        one("t = {a: [1, NaN, 3], b: [NaN, 2, 3], c: {\"x\", \"y\", \"z\"}}; dropnan(t)"),
        "{a: [3], b: [3], c: {\"z\"}}"
    );
}

#[test]
fn saved_missing_values_read_back_as_missing() {
    let mut s = with_file("/x.txt", "");
    assert_eq!(
        last(
            &mut s,
            "save({a: [1, NaN, 3]}, \"/r.csv\"); d = read(\"/r.csv\"); isnan(d.a)"
        ),
        "[0, 1, 0]"
    );
}

// ---- comparisons and columns of words ----

#[test]
fn comparisons_give_masks() {
    // a vector or a list against one value: entry by entry
    assert_eq!(one("[1 3 2 3] == 3"), "[0, 1, 0, 1]");
    assert_eq!(one("t = {\"b\", \"a\", \"a\"}; t == \"a\""), "[0, 1, 1]");
    assert_eq!(one("t = {\"b\", \"a\", \"a\"}; sum(t ~= \"a\")"), "1");
    // two vectors: == asks whether they are equal, .== compares entry with entry
    assert_eq!(one("[1 2 3] == [1 5 3]"), "false");
    assert_eq!(one("[1 2 3] .== [1 5 3]"), "[1, 0, 1]");
    assert_eq!(one("[1 2 3] .~= [1 5 3]"), "[0, 1, 0]");
    assert_eq!(one("{\"x\", \"y\"} .== {\"x\", \"z\"}"), "[1, 0]");
    assert!(
        one("[1 2] .== [1 2 3]").starts_with("ERROR entry-by-entry comparison needs the same size")
    );
}

#[test]
fn columns_of_words_sort_count_and_tally() {
    let t = "t = {\"b\", \"a\", \"c\", \"a\", \"b\", \"a\"}; ";
    assert_eq!(
        one(&format!("{t}sort(t)")),
        "{\"a\", \"a\", \"a\", \"b\", \"b\", \"c\"}"
    );
    assert_eq!(one(&format!("{t}unique(t)")), "{\"a\", \"b\", \"c\"}");
    assert_eq!(
        one(&format!("{t}tally(t)")),
        "{value: {\"a\", \"b\", \"c\"}, count: [3, 2, 1]}"
    );
    assert_eq!(one(&format!("{t}numel(t)")), "6");
    assert_eq!(one("unique([3 1 3 2 1])"), "[1, 2, 3]");
}

#[test]
fn lists_become_vectors_and_neighbours_subtract() {
    assert_eq!(one("vector({1, 2.5, 4})"), "[1, 2.5, 4]");
    assert!(one("vector({1, \"a\"})").starts_with("ERROR vector: entry 2"));
    assert_eq!(one("diffs([1 4 9 16])"), "[3, 5, 7]");
    assert_eq!(one("diffs([1; 4; 9])"), "[3; 5]");
    assert_eq!(one("diffs({2000, 2004, 2010})"), "[4, 6]");
}

// ---- fits ----

#[test]
fn a_start_value_makes_a_name_a_parameter_even_when_a_variable_has_it() {
    let d = "d = {x: [1 2 3 4 5], y: [2.7 7.4 20.1 54.6 148.4]}; a = 5; ";
    // the fitted a is near 1, not the variable's 5
    let fit = one(&format!("{d}fit(y ~ a*exp(b*x), d, {{a: 1, b: 1}})"));
    assert!(fit.starts_with("1.00"), "{fit}");
    // without a start value the variable fixes a, and the note says so
    let n = notes(&format!("{d}fit(y ~ a*exp(b*x), d)"));
    assert!(n.contains("Fixed by your variables: a = 5"), "{n}");
}

#[test]
fn columns_win_over_variables_of_the_same_name() {
    assert_eq!(
        one("y = 7; kg = 3; g = {kg: [1 2 3 4 5], y: [2 4 6 8 10]}; fit(y ~ kg, g)"),
        "2*kg"
    );
}

#[test]
fn a_record_of_columns_written_in_fit_is_the_data() {
    assert_eq!(one("fit(w ~ m, {m: [1 2 3 4], w: [3 5 7 9]})"), "2*m+1");
}

#[test]
fn eval_mode_fits_give_digits() {
    assert_eq!(
        one("calc = \"eval\"; fit(w ~ m, {m: [1 2 3 4], w: [3 5 8 9]})"),
        "2.1*m+1"
    );
    assert_eq!(one("fit(w ~ m, {m: [1 2 3 4], w: [3 5 8 9]})"), "21*m/10+1");
    let a = one("calc = \"eval\"; anova(w ~ m, {m: [1 2 3 4], w: [3 5 8 9]})");
    assert!(a.contains("ss: [22.05, 0.7]"), "{a}");
}

// ---- numbers shown as numbers ----

#[test]
fn print_and_notes_follow_eval_mode() {
    let mut s = Session::new();
    let printed: Vec<String> = s
        .run("calc = \"eval\"; print(7/30, 25*sqrt(2))")
        .into_iter()
        .filter_map(|r| r.ok())
        .skip(1)
        .map(|o| o.render())
        .collect();
    assert_eq!(printed.join(""), "0.23333333333333334 35.35533905932738");
    let n = notes("calc = \"eval\"; summary([1 2 3 4 10])");
    assert!(n.contains("standard deviation 3.53553"), "{n}");
}

#[test]
fn tiny_p_values_stay_numbers() {
    let p: f64 = one("ttest([10.1 10.2 10.15 10.12 10.18 10.11], 0)")
        .parse()
        .unwrap();
    assert!(p > 0.0 && p < 1e-10, "p = {p}");
}

#[test]
fn errors_show_long_values_cut_short() {
    let long = format!(
        "can't use [{}]",
        (1..=2000)
            .map(|k| k.to_string())
            .collect::<Vec<_>>()
            .join(", ")
    );
    let short = galileo_rs::eval::shorten_error(&long);
    assert!(short.len() < 200, "{short}");
    assert!(short.contains("(2000 entries)"), "{short}");
    assert_eq!(
        galileo_rs::eval::shorten_error("x is not defined"),
        "x is not defined"
    );
}

#[test]
fn sort_keeps_exact_roots_exact() {
    assert_eq!(one("sort(solve(x^2 == 2, x))"), "[-sqrt(2), sqrt(2)]");
    assert_eq!(
        one("sort([sqrt(3), 1, pi, -2/3])"),
        "[-2/3, 1, sqrt(3), pi]"
    );
    // the real roots of x^4 = x, low to high, as bounds of an integral
    assert_eq!(
        one(
            "s = solve(x^4 == x, x); r = sort(s(imag(s) == 0)); integrate(sqrt(x) - x^2, x, r(1), r(end))"
        ),
        "1/3"
    );
    assert!(one("sort(solve(x^3 == 2, x))").starts_with("ERROR sort needs real numbers"));
}
