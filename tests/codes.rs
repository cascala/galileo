//! Linear codes over gf(q): mindist, weightdist, dual, circulant.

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

const HAMMING: &str = "B = gf(2, [1 0 0 0 0 1 1; 0 1 0 0 1 0 1; 0 0 1 0 1 1 0; 0 0 0 1 1 1 1]);";
const GOLAY: &str = "c = circulant(gf(2, [1 1 0 1 1 1 0 0 0 1 0])); A = [gf(2, [0 ones(1, 11)]); [gf(2, ones(11, 1)) c]]; G = [gf(2, eye(12)) A];";

#[test]
fn hamming_code_and_its_dual() {
    assert_eq!(run(&format!("{HAMMING}\nmindist(B)")), "3");
    assert_eq!(
        run(&format!("{HAMMING}\nweightdist(B)")),
        "[1, 0, 0, 7, 7, 0, 0, 1]"
    );
    assert_eq!(
        run(&format!("{HAMMING}\nweightdist(dual(B))")),
        "[1, 0, 0, 0, 7, 0, 0, 0]"
    );
}

#[test]
fn extended_golay_code() {
    assert_eq!(run(&format!("{GOLAY}\nmindist(G)")), "8");
    assert_eq!(
        run(&format!("{GOLAY}\nweightdist(G)")),
        "[1, 0, 0, 0, 0, 0, 0, 0, 759, 0, 0, 0, 2576, 0, 0, 0, 759, 0, 0, 0, 0, 0, 0, 0, 1]"
    );
    // self-dual: the dual has the same weights
    assert_eq!(run(&format!("{GOLAY}\nmindist(dual(G))")), "8");
}

#[test]
fn dependent_rows_and_bigger_fields() {
    // a repeated row does not change the code
    assert_eq!(
        run("F = gf(4); mindist(F([1 1 1 0; 1 1 1 0; 0 1 a 1]))"),
        "3"
    );
    // the [5, 3, 3] Hamming code over gf(4)
    assert_eq!(
        run("F = gf(4); weightdist(F([1 0 0 1 1; 0 1 0 1 a; 0 0 1 1 a+1]))"),
        "[1, 0, 0, 30, 15, 18]"
    );
    assert_eq!(run("mindist(gf(9, [1 0 a 2; 0 1 1 a+1]))"), "3");
}

#[test]
fn circulant_shifts_right() {
    assert_eq!(run("circulant([1 2 3])"), "[1, 2, 3; 3, 1, 2; 2, 3, 1]");
}

#[test]
fn a_double_circulant_code_over_gf4() {
    let g = "F = gf(4); G = [F(eye(18)) circulant(F([1 a 1 0 a+1 1 0 a 1 1 a+1 0 1 a a 0 1 1]))];";
    assert_eq!(run(&format!("{g}\nmindist(G)")), "9");
}

#[test]
fn plain_matrices_are_refused() {
    assert!(run("mindist([1 0; 0 1])").starts_with("ERROR"));
}
