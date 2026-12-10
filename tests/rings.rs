//! Ring algebra with the wrap form R(expr): numbers, polynomials, quotients,
//! moving between rings and matrices over a composite modulus.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn run(s: &mut Session, code: &str) -> String {
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last
}

fn one(code: &str) -> String {
    run(&mut Session::tidy(), code)
}

fn check(cases: &[(&str, &str)]) {
    for (code, want) in cases {
        let got = one(code)
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ")
            .replace("[ ", "[")
            .replace("; ", ";")
            .replace(";", "; ");
        if let Some(part) = want.strip_prefix("ERROR") {
            assert!(got.starts_with("ERROR"), "{} gave {}", code, got);
            assert!(
                got.contains(part.trim()),
                "{} gave {}, expected it to mention {}",
                code,
                got,
                part.trim()
            );
        } else {
            assert_eq!(got, *want, "{}", code);
        }
    }
}

#[test]
fn wrap_numbers() {
    check(&[
        // division is the inverse: 12*89 = 1068 = 11*97 + 1
        ("R = zmod(97); R(29/12)", "zmod(97, 59)"),
        ("R = zmod(97); R(29/12)*12", "zmod(97, 29)"),
        // exponents stay whole numbers (Fermat)
        ("R = zmod(97); R(3^96)", "zmod(97, 1)"),
        ("R = zmod(97); R(3^97) == R(3)", "true"),
        // a huge exponent is never worked out as an integer first
        ("R = zmod(97); R(3^(10^30))", "zmod(97, 61)"),
        ("R = zmod(97); R(2^-1)", "zmod(97, 49)"),
        ("R = zmod(97); R(-5)", "zmod(97, 92)"),
        ("R = zmod(97); R(3^96 == 1)", "true"),
        // the tangent slope and doubling of a point on y^2 = x^3 + 2x + 3 mod 97
        (
            "R = zmod(97); x = 3; y = 6; a = 2; l = R((3*x^2 + a)/(2*y))",
            "zmod(97, 59)",
        ),
        (
            "R = zmod(97); x = 3; y = 6; a = 2; l = R((3*x^2 + a)/(2*y)); x3 = l^2 - 2*x",
            "zmod(97, 80)",
        ),
        (
            "R = zmod(97); x = 3; y = 6; a = 2; l = R((3*x^2 + a)/(2*y)); x3 = l^2 - 2*x; l*(x - x3) - y",
            "zmod(97, 10)",
        ),
        // a ring made on the spot
        ("zmod(5)(8)", "zmod(5, 3)"),
        // values from a list and a function inside the wrap
        ("R = zmod(7); v = [3 5]; R(v(1)/v(2))", "zmod(7, 2)"),
        ("R = zmod(7); f(t) := t^2 + 1; R(f(3)/2)", "zmod(7, 5)"),
        // gf(p^k): a is the generator inside the wrap, even when a holds a value
        ("F = gf(9); a = 5; F(a^2 + a + 2)", "gf(9, 0)"),
        ("F = gf(9); F(1/a)*F(a)", "gf(9, 1)"),
    ]);
}

#[test]
fn wrap_errors() {
    check(&[
        ("S = zmod(91); S(1/7)", "ERROR shares the factor 7 with 91"),
        // 7/7 is a division by a zero divisor, not 1
        ("S = zmod(91); S(7/7)", "ERROR shares the factor 7"),
        ("R = zmod(97); R(2^R(3))", "ERROR exponent"),
        ("R = zmod(97); R(0.5)", "ERROR decimal"),
        ("R = zmod(97); R(sin(x))", "ERROR can't bring"),
        ("R = zmod(97); R(pi)", "ERROR can't bring"),
        ("zmod(15, 2) + zmod(5, 1)", "ERROR"),
        ("zmod(7)(zmod(15, 8))", "ERROR 7 does not divide 15"),
        ("R = zmod(97); R(x^2 + 1)*zmod(5, 1)", "ERROR"),
    ]);
}

#[test]
fn polynomials() {
    check(&[
        ("R = zmod(97); R((x + 50)^2)", "zmod(97, x^2+3*x+75)"),
        ("R = zmod(97); R(5)*x + 1", "zmod(97, 5*x+1)"),
        ("R = zmod(97); (R(5)*x + 1)^2", "zmod(97, 25*x^2+10*x+1)"),
        (
            "R = zmod(97); R(x^2 + 5*x*y)^2",
            "zmod(97, x^4+10*x^3*y+25*x^2*y^2)",
        ),
        (
            "R = zmod(97); zmod(97, x^2 + 3*x + 75) == R((x + 50)^2)",
            "true",
        ),
        // coefficients that reduce to 0 drop out, and a constant is an element
        ("R = zmod(5); R(5*x + 2)", "zmod(5, 2)"),
        ("R = zmod(5); R(x + 1) - x", "zmod(5, 1)"),
        (
            "E = zmod(97)(y^2 - x^3 - 2*x - 3); subs(E, [x y], [3 6])",
            "zmod(97, 0)",
        ),
        (
            "E = zmod(97)(y^2 - x^3 - 2*x - 3); subs(E, x, 3)",
            "zmod(97, y^2+61)",
        ),
        ("f = zmod(97)((x + 50)^2); degree(f)", "2"),
        ("f = zmod(97)(x^2*y + y^3); degree(f, x)", "2"),
        ("f = zmod(97)((x + 50)^2); d(f, x)", "zmod(97, 2*x+3)"),
        ("f = zmod(97)((x + 50)^2); coeff(f, x, 1)", "zmod(97, 3)"),
        ("f = zmod(97)((x + 50)^2); lift(f)", "x^2+3*x+75"),
        ("f = zmod(97)((x + 50)^2); solve(f, x)", "zmod(97, [47])"),
        (
            "f = zmod(97)((x + 50)^2); solve(f == 1, x)",
            "zmod(97, [46, 48])",
        ),
        (
            "f = zmod(15)(x^2 - 1); solve(f, x)",
            "zmod(15, [1, 4, 11, 14])",
        ),
        ("f = gf(9)(x^2 + 1); solve(f, x)", "gf(9, [a+2, 2*a+1])"),
        (
            "R = zmod(97); gcd(R((x + 50)^2), R(x^2 - 1))",
            "zmod(97, 1)",
        ),
        (
            "R = zmod(97); gcd(R(x^2 - 1), R(x^3 - 1))",
            "zmod(97, x+96)",
        ),
        (
            "F = zmod(7); factor(F(x^4 + 1))",
            "zmod(7, x^2+3*x+1)*zmod(7, x^2+4*x+1)",
        ),
        ("F = zmod(2); factor(F(x^4 + 1))", "zmod(2, x+1)^4"),
        (
            "F = zmod(3); factor(F(x^3 - x))",
            "zmod(3, x)*zmod(3, x+1)*zmod(3, x+2)",
        ),
        ("F = zmod(7); factor(F(x^4 + 1)) == F(x^4 + 1)", "true"),
        (
            "R = zmod(97); [q, r] = polydiv(R(x^3 + 1), R(x + 2)); q*R(x + 2) + r",
            "zmod(97, x^3+1)",
        ),
        ("R = zmod(97); R((x^2 - 1)/(x - 1))", "zmod(97, x+1)"),
        (
            "R = zmod(97); R((x^2 + 1)/(x - 1))",
            "ERROR does not divide",
        ),
        ("R = zmod(15); factor(R(x^2 - 1))", "ERROR not a field"),
        (
            "R = zmod(15); gcd(R(x^2 - 1), R(x - 1))",
            "ERROR not a field",
        ),
        ("R = zmod(97); R(x)^-1", "ERROR"),
        // gf(p^k) coefficients are polynomials in a
        ("F = gf(9); F(x)^9 - F(x)", "gf(9, x^9+2*x)"),
        (
            "F = gf(9); F((a + 1)*x^2 + a) == gf(9, a + x^2*(a + 1))",
            "true",
        ),
        // Frobenius: (x + y)^p = x^p + y^p over gf(p)
        ("R = zmod(5); R((x + y)^5)", "zmod(5, x^5+y^5)"),
    ]);
}

#[test]
fn quotient_rings() {
    check(&[
        (
            "Q = quotientring(x^2 + 1, x, 15); Q((x + 1)^3)",
            "quotientring(x^2+1, x, 15, 2*x+13)",
        ),
        (
            "Q = quotientring(x^2 + 1, x, 15); Q(1/x)",
            "quotientring(x^2+1, x, 15, 14*x)",
        ),
        (
            "Q = quotientring(x^2 + 1, x, 15); Q(1/(x + 2))",
            "ERROR shares the factor 5 with 15",
        ),
        (
            "C = quotientring(zmod(91)(x^2 + 1), x); C(1/(x + 1))",
            "quotientring(x^2+1, x, 91, 45*x+46)",
        ),
        (
            "C = quotientring(zmod(91)(x^2 + 1), x); C(1/(x + 1))*C(x + 1)",
            "quotientring(x^2+1, x, 91, 1)",
        ),
        ("K = quotientring(x^2 + 1, x, zmod(7)); isfield(K)", "true"),
        (
            "K = quotientring(x^2 + 1, x, zmod(7)); K((x + 1)/(x - 1))",
            "quotientring(x^2+1, x, 7, 6*x)",
        ),
        ("isfield(quotientring(x^2 + 1, x, 15))", "false"),
        (
            "quotientring(2*x^2 + 1, x, 15)",
            "quotientring(x^2+8, x, 15)",
        ),
        (
            "quotientring(3*x^2 + 1, x, 15)",
            "ERROR leading coefficient",
        ),
        ("quotientring(x^2 + 1, x, gf(9))", "ERROR not supported"),
        (
            "K = numfield(x^2 - 2); K((x + 1)/(x - 1))",
            "numfield(x^2-2, 2*x+3)",
        ),
    ]);
}

#[test]
fn between_rings() {
    check(&[
        ("crt(zmod(3, 2), zmod(5, 3))", "zmod(15, 8)"),
        ("crt(zmod(3, 2), zmod(5, 3), zmod(7, 2))", "zmod(105, 23)"),
        ("crt(zmod(6, 1), zmod(4, 3))", "ERROR common factors"),
        ("x = crt(zmod(3, 2), zmod(5, 3)); zmod(3)(x)", "zmod(3, 2)"),
        ("x = crt(zmod(3, 2), zmod(5, 3)); zmod(5)(x)", "zmod(5, 3)"),
        ("hensel(x^2 + 1, zmod(5, 2), 4)", "zmod(625, 182)"),
        (
            "r = hensel(x^2 + 1, zmod(5, 2), 4); r^2 + 1",
            "zmod(625, 0)",
        ),
        (
            "r = hensel(x^2 + 1, zmod(5, 2), 4); zmod(5)(r)",
            "zmod(5, 2)",
        ),
        ("hensel(x^2 - 2, zmod(7, 3), 3)", "zmod(343, 108)"),
        (
            "hensel(zmod(7)(x^2 - 2), zmod(7, 3), 3)",
            "ERROR whole numbers",
        ),
        ("hensel(x^2 + 1, zmod(25, 7), 3)", "zmod(125, 57)"),
        ("hensel(x^2, zmod(5, 0), 3)", "ERROR not simple"),
        ("hensel(x^2 + 1, zmod(5, 1), 3)", "ERROR not a root"),
        ("hensel(x^2 + 1, zmod(15, 2), 3)", "ERROR prime power"),
    ]);
}

#[test]
fn matrices_composite() {
    check(&[
        (
            "A = zmod(91)([1 2; 3 4]); inv(A)",
            "zmod(91, [89, 1; 47, 45])",
        ),
        (
            "A = zmod(91)([1 2; 3 4]); A*inv(A)",
            "zmod(91, [1, 0; 0, 1])",
        ),
        ("A = zmod(91)([1 2; 3 4]); det(A)", "zmod(91, 89)"),
        (
            "A = zmod(91)([1 2; 3 4]); A \\ zmod(91)([1; 1])",
            "zmod(91, [90; 1])",
        ),
        // invertible over zmod(6) although no entry of the first column is a unit
        ("A = zmod(6)([2 3; 3 2]); A*inv(A)", "zmod(6, [1, 0; 0, 1])"),
        (
            "inv(zmod(91)([7 0; 0 1]))",
            "ERROR its determinant 7 shares the factor 7 with 91",
        ),
        ("R = zmod(97); R([1 2; 3 4]/2)", "zmod(97, [49, 1; 50, 2])"),
    ]);
}

#[test]
fn polynomial_matrices() {
    check(&[
        ("R = zmod(7); R([x 1; 2 x^2])", "zmod(7, [x, 1; 2, x^2])"),
        ("R = zmod(7); [R(x) 1; 2 R(x^2)]", "zmod(7, [x, 1; 2, x^2])"),
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); A == zmod(7, [x, 1; 2, x^2])",
            "true",
        ),
        ("R = zmod(7); det(R([x 1; 2 x^2]))", "zmod(7, x^3+5)"),
        ("R = zmod(7); trace(R([x 1; 2 x^2]))", "zmod(7, x^2+x)"),
        (
            "R = zmod(7); charpoly(R([x 1; 2 x^2]), t)",
            "zmod(7, t^2+6*t*x^2+6*t*x+x^3+5)",
        ),
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); A*A",
            "zmod(7, [x^2+2, x^2+x; 2*x^2+2*x, x^4+2])",
        ),
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); A^3 - A*A*A",
            "zmod(7, [0, 0; 0, 0])",
        ),
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); subs(A, x, 3)",
            "zmod(7, [3, 1; 2, 2])",
        ),
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); det(subs(A, x, 3)) == subs(det(A), x, 3)",
            "true",
        ),
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); d(A, x)",
            "zmod(7, [1, 0; 0, 2*x])",
        ),
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); A.'",
            "zmod(7, [x, 2; 1, x^2])",
        ),
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); A'",
            "zmod(7, [x, 2; 1, x^2])",
        ),
        (
            "R = zmod(7); U = R([1 x; 0 1]); inv(U)",
            "zmod(7, [1, 6*x; 0, 1])",
        ),
        (
            "R = zmod(7); U = R([1 x; 0 1]); U^-2",
            "zmod(7, [1, 5*x; 0, 1])",
        ),
        ("R = zmod(7); inv(R([x 1; 2 x^2]))", "ERROR not a unit"),
        // Cayley-Hamilton over the ring: a matrix satisfies its characteristic polynomial
        (
            "R = zmod(7); A = R([x 1; 2 x^2]); A*A - trace(A)*A + det(A)*R([1 0; 0 1])",
            "zmod(7, [0, 0; 0, 0])",
        ),
        (
            "R = zmod(7); C = R([x y 1; 1 x y; y 1 x]); det(C)",
            "zmod(7, x^3+4*x*y+y^3+1)",
        ),
        ("R = zmod(7); [R(x) zmod(5, 1)]", "ERROR can't mix"),
    ]);
}

#[test]
fn ring_questions() {
    check(&[
        ("isunit(zmod(12, 5))", "true"),
        ("isunit(zmod(12, 8))", "false"),
        ("isunit(gf(9, a))", "true"),
        (
            "zerodivisors(zmod(12))",
            "{zmod(12, 2), zmod(12, 3), zmod(12, 4), zmod(12, 6), zmod(12, 8), zmod(12, 9), zmod(12, 10)}",
        ),
        ("zerodivisors(zmod(7))", "{}"),
        ("order(units(zmod(12)))", "4"),
        ("isabelian(units(zmod(15)))", "true"),
        ("order(units(gf(9)))", "8"),
    ]);
}

/// Every printed ring value reads back as the same value
#[test]
fn readback() {
    for code in [
        "zmod(97)((x + 50)^2)",
        "zmod(97)(y^2 - x^3 - 2*x - 3)",
        "gf(9)((a + 1)*x^2 + a)",
        "gf(16)(a*x*y + x^3)",
        "zmod(91)([1 2; 3 4])",
        "quotientring(x^2 + 1, x, 15)((x + 1)^3)",
        "crt(zmod(3, 2), zmod(5, 3))",
        "factor(zmod(7)(x^4 + 1))",
        "zmod(97)(5)*x + 1",
        "zmod(7)([x 1; 2 x^2])",
    ] {
        let mut s = Session::tidy();
        let shown = run(&mut s, code);
        assert!(!shown.starts_with("ERROR"), "{} gave {}", code, shown);
        let back = run(&mut s, &format!("({}) == ({})", shown, code));
        assert_eq!(
            back, "true",
            "{} printed {}, which does not read back",
            code, shown
        );
    }
}

/// Polynomial arithmetic agrees with evaluating first
#[test]
fn homomorphism() {
    let mut s = Session::tidy();
    run(
        &mut s,
        "R = zmod(101); p = R(3*x^3 + 7*x*y - 2); q = R(x^2 - 5*y + 9)",
    );
    for (xv, yv) in [(0, 0), (1, 2), (17, 55), (100, 3)] {
        for op in ["+", "-", "*"] {
            let lhs = run(&mut s, &format!("subs(p {} q, [x y], [{} {}])", op, xv, yv));
            let rhs = run(
                &mut s,
                &format!(
                    "subs(p, [x y], [{} {}]) {} subs(q, [x y], [{} {}])",
                    xv, yv, op, xv, yv
                ),
            );
            assert_eq!(lhs, rhs, "p {} q at ({}, {})", op, xv, yv);
        }
    }
}

#[test]
fn notes_explain_the_inverse() {
    let mut s = Session::tidy();
    run(&mut s, "explain = \"teach\"; R = zmod(97)");
    let (r, notes) = {
        let st = galileo_rs::parser::parse("R(29/12)").unwrap();
        s.exec_notes(&st[0])
    };
    assert!(r.is_ok());
    let text: String = notes
        .iter()
        .map(|n| n.plain.clone())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(text.contains("inverse 89"), "{}", text);
    assert!(text.contains("12*89 = 1068 = 11*97 + 1"), "{}", text);
}
