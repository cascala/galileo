//! Drawings: a truss or frame with its supports, loads and deformed shape
//! (structplot), and pieces to add to any plot: lines through points in
//! order (polyline), arrows (arrow) and text (text).

use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::parser::Node;
use crate::plot::{Annot, Figure, INK, Series};
use crate::print::show;
use std::rc::Rc;

const NAMES: &[&str] = &["structplot", "polyline", "arrow", "text"];
const LOAD: &str = "#dc2626";
const SHAPE: &str = "#9333ea";

fn fig(f: Figure) -> Expr {
    Expr::Obj(Rc::new(Obj::Figure(f)))
}

fn num(x: &Expr, what: &str) -> R<f64> {
    let v = crate::numeric::value(x);
    if v.is_finite() {
        Ok(v)
    } else {
        Err(format!("{} must be numbers, got {}", what, show(x)))
    }
}

/// the rows of a matrix of numbers
fn rows(e: &Expr, what: &str) -> R<Vec<Vec<f64>>> {
    match e {
        Expr::Matrix(m) => m
            .iter()
            .map(|r| r.iter().map(|x| num(x, what)).collect())
            .collect(),
        o => Ok(vec![vec![num(o, what)?]]),
    }
}

/// the entries of a vector (row or column), [] for none
fn entries(e: &Expr, what: &str) -> R<Vec<f64>> {
    match e {
        Expr::Matrix(m) => m.iter().flatten().map(|x| num(x, what)).collect(),
        o => Ok(vec![num(o, what)?]),
    }
}

fn point(e: &Expr, what: &str) -> R<(f64, f64)> {
    match entries(e, what)?[..] {
        [x, y] => Ok((x, y)),
        _ => Err(format!("{} must be a point [x y], got {}", what, show(e))),
    }
}

fn line(pts: Vec<(f64, f64)>, color: &str, thin: bool) -> Series {
    Series {
        points: pts,
        color: Some(color.into()),
        thin,
        ..Default::default()
    }
}

/// a number as a short label: 100, 12.5, 0.25
fn short(v: f64) -> String {
    let s = format!("{:.3}", v);
    let s = s.trim_end_matches('0').trim_end_matches('.');
    if s == "-0" { "0".into() } else { s.into() }
}

/// 1, 2 or 5 times a power of ten, near v
fn nice(v: f64) -> f64 {
    let p = 10f64.powf(v.log10().floor());
    let m = v / p;
    p * if m < 1.5 {
        1.0
    } else if m < 3.5 {
        2.0
    } else if m < 7.5 {
        5.0
    } else {
        10.0
    }
}

/// A support at (x, y) of size h: a pin (both directions held), a roller on
/// the ground (only vertical held) or a roller on a wall (only horizontal held)
fn support(series: &mut Vec<Series>, (x, y): (f64, f64), hx: bool, hy: bool, h: f64) {
    let ground = |series: &mut Vec<Series>, a: (f64, f64), b: (f64, f64), out: (f64, f64)| {
        series.push(line(vec![a, b], INK, false));
        let n = 5;
        let mut hatch = vec![];
        for k in 0..=n {
            let t = k as f64 / n as f64;
            let p = (a.0 + (b.0 - a.0) * t, a.1 + (b.1 - a.1) * t);
            hatch.push(p);
            hatch.push((
                p.0 + out.0 * h * 0.35 - (b.0 - a.0) / n as f64 * 0.6,
                p.1 + out.1 * h * 0.35 - (b.1 - a.1) / n as f64 * 0.6,
            ));
            hatch.push((f64::NAN, f64::NAN));
        }
        series.push(line(hatch, INK, true));
    };
    if hy || !hx {
        // triangle under the node
        let tri = vec![(x, y), (x - 0.6 * h, y - h), (x + 0.6 * h, y - h), (x, y)];
        series.push(Series {
            fill: true,
            ..line(tri, INK, true)
        });
        let gy = if hx { y - h } else { y - 1.35 * h };
        if !hx {
            series.push(line(
                vec![(x - 0.6 * h, y - 1.17 * h), (x + 0.6 * h, y - 1.17 * h)],
                INK,
                true,
            ));
        }
        ground(series, (x - 0.9 * h, gy), (x + 0.9 * h, gy), (0.0, -1.0));
    } else {
        // only horizontal held: a roller against a wall on the left
        let tri = vec![(x, y), (x - h, y - 0.6 * h), (x - h, y + 0.6 * h), (x, y)];
        series.push(Series {
            fill: true,
            ..line(tri, INK, true)
        });
        series.push(line(
            vec![(x - 1.17 * h, y - 0.6 * h), (x - 1.17 * h, y + 0.6 * h)],
            INK,
            true,
        ));
        ground(
            series,
            (x - 1.35 * h, y + 0.9 * h),
            (x - 1.35 * h, y - 0.9 * h),
            (-1.0, 0.0),
        );
    }
}

impl Session {
    pub(crate) fn draw_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        if !NAMES.contains(&f) || self.funcs.contains_key(f) {
            return None;
        }
        Some(self.draw(f, args))
    }

    fn draw(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        match f {
            "polyline" => {
                let pts: Vec<(f64, f64)> = match args {
                    [p] => {
                        let r = rows(&self.eval(p)?, "polyline: the points")?;
                        if r.iter().any(|r| r.len() != 2) {
                            return Err("polyline(P): P has one row [x y] per point".into());
                        }
                        r.iter().map(|r| (r[0], r[1])).collect()
                    }
                    [xs, ys] => {
                        let (xs, ys) = (entries(&self.eval(xs)?, "polyline: xs")?, entries(&self.eval(ys)?, "polyline: ys")?);
                        if xs.len() != ys.len() {
                            return Err(format!("polyline(xs, ys): {} values of x but {} of y", xs.len(), ys.len()));
                        }
                        xs.into_iter().zip(ys).collect()
                    }
                    _ => return Err("usage: polyline(xs, ys) or polyline(P), P with one row [x y] per point: the points joined in the order given".into()),
                };
                self.note("polyline: the points joined by straight lines in the order given (lineplot sorts them by x first).");
                Ok(fig(Figure::new(
                    vec![Series {
                        points: pts,
                        ..Default::default()
                    }],
                    "",
                    "",
                    false,
                )))
            }
            "arrow" | "text" => {
                let usage = if f == "arrow" {
                    "usage: arrow([x0 y0], [x1 y1]) or arrow([x0 y0], [x1 y1], \"label\"): an arrow from the first point to the second, to add to a plot with show"
                } else {
                    "usage: text([x y], \"words\"): words centred at the point, to add to a plot with show"
                };
                let n = if f == "arrow" { 2 } else { 1 };
                if args.len() < n || args.len() > n + 1 || (f == "text" && args.len() != 2) {
                    return Err(usage.into());
                }
                let mut pts = vec![];
                for a in &args[..n] {
                    pts.push(point(&self.eval(a)?, &format!("{}: a point", f))?);
                }
                let label = match args.get(n) {
                    Some(a) => match self.eval(a)? {
                        Expr::Str(s) => s,
                        o => show(&o),
                    },
                    None => String::new(),
                };
                let note = if f == "arrow" {
                    Annot {
                        from: Some(pts[0]),
                        at: pts[1],
                        label,
                        color: None,
                    }
                } else {
                    Annot {
                        from: None,
                        at: pts[0],
                        label,
                        color: None,
                    }
                };
                let mut g = Figure::new(vec![], "", "", false);
                g.notes.push(note);
                Ok(fig(g))
            }
            "structplot" => self.structplot(args),
            _ => unreachable!(),
        }
    }

    fn structplot(&mut self, args: &[Node]) -> R<Expr> {
        const USAGE: &str = "usage: structplot(xy, bars), structplot(xy, bars, held), structplot(xy, bars, held, F) or structplot(xy, bars, held, F, u): xy has one row [x y] per node, bars one row [a b] per bar; held lists the held degrees of freedom (2n - 1 across and 2n up at node n), F the loads and u the displacements, one entry per degree of freedom ([] for none)";
        if args.len() < 2 || args.len() > 5 {
            return Err(USAGE.into());
        }
        let mut v = vec![];
        for a in args {
            v.push(self.eval(a)?);
        }
        let xy: Vec<(f64, f64)> = rows(&v[0], "structplot: xy")?
            .into_iter()
            .map(|r| {
                if r.len() == 2 {
                    Ok((r[0], r[1]))
                } else {
                    Err(format!(
                        "structplot: xy needs one row [x y] per node. {}",
                        USAGE
                    ))
                }
            })
            .collect::<R<_>>()?;
        let n = xy.len();
        let node = |k: f64, what: &str| -> R<usize> {
            if k.fract() == 0.0 && k >= 1.0 && (k as usize) <= n {
                Ok(k as usize - 1)
            } else {
                Err(format!(
                    "structplot: {} names node {}, but there are nodes 1 to {}",
                    what,
                    short(k),
                    n
                ))
            }
        };
        let mut bars = vec![];
        for r in rows(&v[1], "structplot: bars")? {
            let [a, b] = r[..] else {
                return Err(format!(
                    "structplot: bars needs one row [a b] per bar. {}",
                    USAGE
                ));
            };
            bars.push((node(a, "a bar")?, node(b, "a bar")?));
        }
        let dofs = |e: Option<&Expr>, what: &str| -> R<Vec<f64>> {
            match e {
                None => Ok(vec![0.0; 2 * n]),
                Some(Expr::Matrix(m)) if m.iter().all(|r| r.is_empty()) => Ok(vec![0.0; 2 * n]),
                Some(e) => {
                    let x = entries(e, what)?;
                    if x.len() == 2 * n {
                        Ok(x)
                    } else {
                        Err(format!(
                            "structplot: {} needs {} entries, two per node, got {}",
                            what,
                            2 * n,
                            x.len()
                        ))
                    }
                }
            }
        };
        let held: Vec<f64> = match v.get(2) {
            None => vec![],
            Some(Expr::Matrix(m)) if m.iter().all(|r| r.is_empty()) => vec![],
            Some(e) => entries(e, "structplot: held")?,
        };
        let mut hold = vec![(false, false); n];
        for d in held {
            if d.fract() != 0.0 || d < 1.0 || d > 2.0 * n as f64 {
                return Err(format!(
                    "structplot: held lists degrees of freedom 1 to {}, got {}",
                    2 * n,
                    short(d)
                ));
            }
            let k = d as usize - 1;
            if k % 2 == 0 {
                hold[k / 2].0 = true
            } else {
                hold[k / 2].1 = true
            }
        }
        let loads = dofs(v.get(3), "the loads F")?;
        let disp = if v.len() > 4 {
            Some(dofs(v.get(4), "the displacements u")?)
        } else {
            None
        };

        let (x0, x1) = xy.iter().fold((f64::INFINITY, f64::NEG_INFINITY), |a, p| {
            (a.0.min(p.0), a.1.max(p.0))
        });
        let (y0, y1) = xy.iter().fold((f64::INFINITY, f64::NEG_INFINITY), |a, p| {
            (a.0.min(p.1), a.1.max(p.1))
        });
        let size = (x1 - x0).max(y1 - y0).max(1e-9);
        let h = 0.045 * size;

        let mut series = vec![];
        let mut frame = vec![];
        for &(a, b) in &bars {
            frame.extend([xy[a], xy[b], (f64::NAN, f64::NAN)]);
        }
        series.push(line(frame, INK, false));
        if let Some(u) = &disp {
            let m = u.iter().fold(0.0f64, |a, x| a.max(x.abs()));
            if m > 0.0 {
                let k = nice(0.08 * size / m);
                let moved: Vec<(f64, f64)> = (0..n)
                    .map(|i| (xy[i].0 + k * u[2 * i], xy[i].1 + k * u[2 * i + 1]))
                    .collect();
                let mut d = vec![];
                for &(a, b) in &bars {
                    d.extend([moved[a], moved[b], (f64::NAN, f64::NAN)]);
                }
                series.push(Series {
                    label: format!("deformed shape, movements × {}", short(k)),
                    ..line(d, SHAPE, false)
                });
            }
        }
        for (i, &(hx, hy)) in hold.iter().enumerate() {
            if hx || hy {
                support(&mut series, xy[i], hx, hy, h);
            }
        }
        series.push(Series {
            points: xy.clone(),
            markers: true,
            color: Some(INK.into()),
            ..Default::default()
        });

        let mut g = Figure::new(series, "", "", true);
        g.axes = false;
        for (i, p) in xy.iter().enumerate() {
            g.notes.push(Annot {
                from: None,
                at: (p.0 + 0.5 * h, p.1 + 0.6 * h),
                label: format!("{}", i + 1),
                color: None,
            });
        }
        let fmax = loads.iter().fold(0.0f64, |a, x| a.max(x.abs()));
        for i in 0..n {
            let (fx, fy) = (loads[2 * i], loads[2 * i + 1]);
            let m = (fx * fx + fy * fy).sqrt();
            if m == 0.0 {
                continue;
            }
            let len = 0.12 * size * (0.4 + 0.6 * m / fmax);
            let gap = if hold[i].0 || hold[i].1 {
                0.0
            } else {
                0.15 * h
            };
            let (ux, uy) = (fx / m, fy / m);
            let tip = (xy[i].0 - ux * gap, xy[i].1 - uy * gap);
            let tail = (tip.0 - ux * len, tip.1 - uy * len);
            // an arrow that would cross the structure hangs from the node instead
            let inside = |p: (f64, f64)| {
                p.0 > x0 + 1e-9 * size
                    && p.0 < x1 - 1e-9 * size
                    && p.1 > y0 + 1e-9 * size
                    && p.1 < y1 - 1e-9 * size
            };
            let (from, at) = if inside(((tail.0 + tip.0) / 2.0, (tail.1 + tip.1) / 2.0)) {
                (xy[i], (xy[i].0 + ux * len, xy[i].1 + uy * len))
            } else {
                (tail, tip)
            };
            g.notes.push(Annot {
                from: Some(from),
                at,
                label: short(m),
                color: Some(LOAD.into()),
            });
        }
        self.note(format!(
            "structplot: {} nodes (numbered) and {} bars{}{}{}.",
            n,
            bars.len(),
            if hold.iter().any(|h| h.0 || h.1) {
                "; a pin where a node is held both ways, a roller where it is held one way"
            } else {
                ""
            },
            if fmax > 0.0 {
                "; the loads as arrows, labelled with their size"
            } else {
                ""
            },
            if disp.is_some() {
                "; the deformed shape with the movements enlarged so that they can be seen"
            } else {
                ""
            }
        ));
        Ok(fig(g))
    }
}
