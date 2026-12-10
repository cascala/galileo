//! Drawings: structplot (a truss with supports, loads and deformed shape) and
//! the plot pieces polyline, arrow and text.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::expr::{Expr, Obj};
use galileo_rs::plot::Figure;

fn run(code: &str) -> Result<Figure, String> {
    let mut s = Session::new();
    let mut last = Err("nothing".to_string());
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(Expr::Obj(o))) => match &*o {
                Obj::Figure(f) => Ok(f.clone()),
                _ => Err("not a figure".into()),
            },
            Ok(_) => Err("not a figure".into()),
            Err(e) => Err(e),
        };
    }
    last
}

const TRUSS: &str = "xy = [0 0; 4 0; 2 2]; bars = [1 2; 2 3; 3 1];";

#[test]
fn polyline_keeps_the_order() {
    let f = run("polyline([0 1 1 0 0], [0 0 1 1 0])").unwrap();
    assert_eq!(
        f.series[0].points,
        vec![(0.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0), (0.0, 0.0)]
    );
    let g = run("polyline([0 0; 2 1; 1 3])").unwrap();
    assert_eq!(g.series[0].points, vec![(0.0, 0.0), (2.0, 1.0), (1.0, 3.0)]);
    assert!(
        run("polyline([0 1], [0 1 2])")
            .unwrap_err()
            .contains("2 values of x but 3 of y")
    );
}

#[test]
fn arrows_and_text_join_a_plot() {
    let f = run(
        "show(plot(x^2, x, 0, 2), arrow([0.5 3], [1 1], \"here\"), text([1.5 1], \"y = x^2\"))",
    )
    .unwrap();
    assert_eq!(f.series.len(), 1);
    assert_eq!(f.notes.len(), 2);
    assert_eq!(f.notes[0].from, Some((0.5, 3.0)));
    assert_eq!(f.notes[0].label, "here");
    let svg = f.svg();
    assert!(svg.contains(">here</text>") && svg.contains(">y = x^2</text>"));
    assert!(svg.contains("<polygon"), "the arrow has a head");
    assert!(f.plotly().contains("\"annotations\""));
    assert!(
        run("arrow([0 0], [1 2 3])")
            .unwrap_err()
            .contains("a point [x y]")
    );
}

#[test]
fn a_truss_with_supports_and_loads() {
    let f = run(&format!(
        "{TRUSS} structplot(xy, bars, [1 2 4], [0 0 0 0 0 -10])"
    ))
    .unwrap();
    assert!(!f.axes && f.equal_aspect);
    // three node numbers and one load arrow labelled with its size
    let loads: Vec<_> = f.notes.iter().filter(|a| a.from.is_some()).collect();
    assert_eq!(loads.len(), 1);
    assert_eq!(loads[0].label, "10");
    assert_eq!(loads[0].at.0, 2.0);
    assert!(
        loads[0].from.unwrap().1 > 2.0,
        "the load comes from above the top node"
    );
    assert_eq!(f.notes.iter().filter(|a| a.from.is_none()).count(), 3);
    let svg = f.svg();
    assert!(
        !svg.contains("text-anchor=\"end\" fill=\"#374151\">0<"),
        "no axis ticks"
    );
}

#[test]
fn a_load_inside_the_truss_hangs_from_its_node() {
    let f = run("structplot([0 0; 3 0; 6 0; 3 3], [1 2; 2 3; 1 4; 4 3; 2 4], [1 2 6], [0 0 0 -100 0 0 0 0])").unwrap();
    let a = f.notes.iter().find(|a| a.from.is_some()).unwrap();
    assert_eq!(a.from, Some((3.0, 0.0)));
    assert!(a.at.1 < 0.0);
}

#[test]
fn the_deformed_shape_is_enlarged() {
    let f = run(&format!(
        "{TRUSS} structplot(xy, bars, [1 2 4], [], [0 0 0.001 0 0.0005 -0.002])"
    ))
    .unwrap();
    let d = f
        .series
        .iter()
        .find(|s| s.label.starts_with("deformed shape"))
        .unwrap();
    // the largest movement, 0.002, becomes about 8% of the size 4: times 200
    assert!(d.label.ends_with("× 200"), "{}", d.label);
    assert!(
        d.points
            .iter()
            .any(|p| (p.0 - 2.1).abs() < 1e-12 && (p.1 - 1.6).abs() < 1e-12)
    );
}

#[test]
fn structplot_explains_bad_input() {
    assert!(
        run(&format!("{TRUSS} structplot(xy, [1 4])"))
            .unwrap_err()
            .contains("node 4, but there are nodes 1 to 3")
    );
    assert!(
        run(&format!("{TRUSS} structplot(xy, bars, [7])"))
            .unwrap_err()
            .contains("degrees of freedom 1 to 6")
    );
    assert!(
        run(&format!("{TRUSS} structplot(xy, bars, [], [1 2])"))
            .unwrap_err()
            .contains("needs 6 entries")
    );
}
