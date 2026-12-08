//! The ECC lab script (examples/ecclab.gg): the group law, point counting and
//! the discrete logarithm methods, run through load() like a user would.
use galileo_rs::Session;

/// The results a script or the prompt prints (statements ending in ; stay quiet)
fn values(s: &mut Session, src: &str) -> String {
    s.run_notes(src)
        .into_iter()
        .filter(|(_, q, _)| !q)
        .map(|(r, _, _)| {
            r.map(|o| o.render())
                .unwrap_or_else(|e| format!("Error: {}", e))
        })
        .filter(|t| !t.is_empty())
        .collect::<Vec<_>>()
        .join("\n")
}

fn lab() -> Session {
    let mut s = Session::tidy();
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/examples/ecclab.gg");
    let out = values(&mut s, &format!("load({})", path));
    assert!(!out.contains("Error"), "{}", out);
    s
}

#[test]
fn group_law_and_counting() {
    let mut s = lab();
    assert_eq!(values(&mut s, "ecadd(ec(-1, 0, 5), [2 1], [2 1])"), "[0, 0]");
    assert_eq!(values(&mut s, "eccount(ec(2, 3, 97))"), "100");
    assert_eq!(values(&mut s, "ecorder(ec(2, 3, 97), [3 91], 100)"), "5");
    assert_eq!(values(&mut s, "econ(ec(2, 3, 97), ecpoint(ec(2, 3, 97), 3))"), "true");
    // above p = 500 the count goes by baby steps and giant steps
    assert_eq!(values(&mut s, "eccount(ec(5, 7, 1009))"), "966");
    assert_eq!(values(&mut s, "eccount(ec(123, 456, 10007))"), "10152");
    assert!(values(&mut s, "ec(0, 0, 7)").contains("singular"));
}

#[test]
fn every_method_solves_a_small_challenge() {
    let mut s = lab();
    values(&mut s, "c = ecproblem(10, 1);");
    for m in ["naive", "bsgs", "rho", "ph"] {
        let got = values(
            &mut s,
            &format!("r = eclabrun(\"{}\", c); r.solved && r.k == c.k", m),
        );
        assert_eq!(got, "true", "{}", m);
    }
    assert!(values(&mut s, "eclabrun(\"foo\", c)").contains("the methods are"));
}
