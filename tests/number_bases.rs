//! Whole numbers typed in base 16, 2 and 8, and base(n, b), which writes them back

use galileo_rs::eval::Session;

/// the last result of a program, or the last line of its error
fn run(code: &str) -> String {
    let mut s = Session::new();
    match s.run_notes(code).into_iter().next_back().unwrap().0 {
        Ok(v) => v.render(),
        Err(e) => e.to_string(),
    }
}

#[test]
fn a_number_in_another_base_is_an_exact_whole_number() {
    for (code, want) in [
        ("0xff + 0b100", "259"),
        ("0xFF - 0Xff", "0"),
        ("0o17", "15"),
        ("0b1111_0000", "240"),
        ("0xffffffffffffffffffffffffffffffff == 2^128 - 1", "true"),
        // e is a hexadecimal digit, not an exponent
        ("0x1e+3", "33"),
        ("-0x10^2", "-256"),
        ("2^0b11", "8"),
        ("1/0x10", "1/16"),
        ("0x10*x", "16*x"),
        ("sum(0x1:0xa)", "55"),
        ("[0x1 0b10; 0o3 4] == [1 2; 3 4]", "true"),
        ("[0x2 0x3].*0x2 == [4 6]", "true"),
        ("calc = \"eval\"; 0xff/2", "127.5"),
    ] {
        let got = run(code);
        let yes = want == "true" && (got == "1" || got == "true");
        assert!(got == want || yes, "{}: {}", code, got);
    }
}

#[test]
fn a_slip_in_such_a_number_is_named() {
    for (code, want) in [
        ("0xfg", "0xfg: g is not a hexadecimal digit"),
        ("0b102", "0b102: 2 is not a binary digit"),
        ("0o8", "0o8: 8 is not an octal digit"),
        (
            "0x",
            "0x: a hexadecimal number needs digits after its prefix",
        ),
        ("0x_1", "needs digits after its prefix"),
        ("0x1.8", "0x1 is a whole number: it takes no decimal point"),
        ("2x", "A product needs *: write 2*x."),
        ("0y", "A product needs *: write 0*y."),
        ("2x = 3", "A product needs *: write 2*x."),
    ] {
        let got = run(code);
        assert!(got.contains(want), "{}: {}", code, got);
    }
}

#[test]
fn base_writes_a_number_that_reads_back() {
    assert_eq!(run("base(259, 16)"), "\"0x103\"");
    assert_eq!(run("base(-5, 2)"), "\"-0b101\"");
    assert_eq!(run("base(15, 8)"), "\"0o17\"");
    assert_eq!(run("base(35, 36)"), "\"z\"");
    assert_eq!(run("base(0, 16)"), "\"0x0\"");
    assert_eq!(run("-0b101"), "-5");
    assert!(run("base(1/2, 2)").contains("whole number"));
    assert!(run("base(5, 1)").contains("from 2 to 36"));
    // the name stays free for a variable
    assert_eq!(run("base = 5; base^2"), "25");
}
