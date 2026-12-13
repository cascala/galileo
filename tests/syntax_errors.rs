//! Syntax errors say where the slip is, show the line, and for common slips
//! what to write instead

use galileo_rs::eval::Session;

/// the error a program stops with
fn error(code: &str) -> String {
    let mut s = Session::new();
    s.run_notes(code)
        .into_iter()
        .find_map(|(r, _, _)| r.err())
        .unwrap_or_else(|| panic!("no error for {:?}", code))
}

#[test]
fn every_slip_in_a_cell_is_named_with_its_line() {
    let cell = "k=1:\nl=0;\nwhile k < 446000 \n l =l + k^2;\n k +=2;\nend;\nl";
    let e = error(cell);
    assert_eq!(
        e,
        "parse error: line 1: unexpected end of the line\n    k=1:\n        ^\n\
         The line ends in ':', which starts a range (first:last, as in 1:10) with no end. \
         To end a statement, use ';'.\n\n\
         line 5: unexpected '='\n     k +=2;\n        ^\n\
         Galileo has no +=; write k = k + 2"
    );
    // with both fixed, the loop runs
    let mut s = Session::new();
    let fixed = cell.replace("k=1:", "k=1;").replace("k +=2", "k = k + 2");
    let r = s.run_notes(&fixed);
    assert_eq!(
        r.last().unwrap().0.as_ref().unwrap().render(),
        "14786089333259000"
    );
}

#[test]
fn hints_for_common_slips() {
    let hint = |code: &str| error(code).lines().last().unwrap().to_string();
    assert_eq!(hint("k = 1; k -= 3"), "Galileo has no -=; write k = k - 3");
    assert_eq!(hint("k = 1; k++"), "Galileo has no ++; write k = k + 1");
    assert_eq!(hint("2x"), "A product needs *: write 2*x.");
    assert_eq!(
        hint("sin (x)"),
        "A call has no space before its '(': write sin(...)."
    );
    assert_eq!(hint("x**2"), "A power is written with ^, as in x^2.");
    assert_eq!(
        hint("'abc'"),
        "A string is written in double quotes: \"text\"."
    );
    assert_eq!(hint("x = 1 # one"), "A comment starts with //.");
    assert_eq!(hint("x = 1 % one"), "A comment starts with //.");
    assert_eq!(hint("1 & 0"), "'and' is written &&.");
    assert!(hint("x = 2 +").starts_with("The line ends in '+', which needs a value after it."));
    assert_eq!(
        hint("for k = 1:3\n x = k\nendfor"),
        "Every block closes with end, so write end instead of endfor."
    );
}

#[test]
fn the_caret_points_at_the_place() {
    assert_eq!(
        error("x = sin(2*y"),
        "parse error: this '(' has no matching ')'\n    x = sin(2*y\n           ^"
    );
    assert_eq!(
        error("a = 1\nwhile a < 3\n a = a + 1\n"),
        "parse error: line 2: this while loop has no end; close it with a line that says end\n    while a < 3\n    ^"
    );
    assert_eq!(
        error("y = 3 4"),
        "parse error: unexpected '4'\n    y = 3 4\n          ^\n\
         Two values side by side need an operator between them, such as * or +; \
         separate statements with ';' or a new line."
    );
}
