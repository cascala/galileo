//! Tools for chaotic and other dynamical systems given as first-order equations
//! dy/dt = f(t, y): the states where a quantity crosses zero (Poincaré sections,
//! flip times, periods), the largest Lyapunov exponent, and a matrix of numbers
//! drawn as colored cells (maps over a grid of starting points).

use crate::calc::{deriv, evalf, simplify};
use crate::commands::{ident, names, obj};
use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::numeric::{Code, compile, free, run};
use crate::ode;
use crate::parser::Node;
use crate::plot::{Figure, Raster, Series};

const NAMES: &[&str] = &["crossings", "lyapunov", "heatmap"];

fn fmt(v: f64) -> String {
    let r = (v * 1e6).round() / 1e6;
    if r == r.trunc() && r.abs() < 1e15 {
        format!("{}", r as i64)
    } else {
        format!("{}", r)
    }
}

fn flat(e: Expr) -> Vec<Expr> {
    match e {
        Expr::Matrix(m) => m.into_iter().flatten().collect(),
        other => vec![other],
    }
}

/// A system dy/dt = rhs in the unknowns `vars` and the time `t`, compiled
struct System {
    vars: Vec<String>,
    t: String,
    rhs: Vec<Expr>,
    code: Vec<Code>,
}

impl System {
    fn names(&self) -> Vec<&str> {
        self.vars
            .iter()
            .map(|s| s.as_str())
            .chain(std::iter::once(self.t.as_str()))
            .collect()
    }
    fn f(&self, t: f64, y: &[f64]) -> Vec<f64> {
        let mut a = y.to_vec();
        a.push(t);
        self.code.iter().map(|g| run(g, &a)).collect()
    }
}

/// Blue to red through light grey, as RGB (the same scale as pdeplot's maps)
fn ramp_rgb(t: f64) -> [u8; 3] {
    let stops = [
        (59.0, 76.0, 192.0),
        (124.0, 159.0, 249.0),
        (221.0, 221.0, 221.0),
        (238.0, 132.0, 104.0),
        (180.0, 4.0, 38.0),
    ];
    let t = t.clamp(0.0, 1.0) * (stops.len() - 1) as f64;
    let i = (t.floor() as usize).min(stops.len() - 2);
    let u = t - i as f64;
    let (a, b) = (stops[i], stops[i + 1]);
    let c = |p: f64, q: f64| (p + (q - p) * u).round() as u8;
    [c(a.0, b.0), c(a.1, b.1), c(a.2, b.2)]
}

impl Session {
    pub(crate) fn dyn_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        if !NAMES.contains(&f) {
            return None;
        }
        Some(match f {
            "crossings" => self.crossings(args),
            "lyapunov" => self.lyapunov(args),
            _ => self.heatmap(args),
        })
    }

    /// rhs, unknowns and time from the first three arguments
    fn dyn_system(&mut self, cmd: &str, rhs: &Node, vars: &Node, t: &Node) -> R<System> {
        let vars = names(vars, "the unknowns")?;
        let t = ident(t, "the independent variable")?;
        let mut all = vars.clone();
        all.push(t.clone());
        let rhs = flat(self.eval_hidden(rhs, &all)?);
        if rhs.len() != vars.len() {
            return Err(format!(
                "{}: give one right-hand side per unknown ({} unknowns, {} right-hand sides)",
                cmd,
                vars.len(),
                rhs.len()
            ));
        }
        let nm: Vec<&str> = all.iter().map(|s| s.as_str()).collect();
        let mut stray = vec![];
        for r in &rhs {
            for s in free(r, &nm) {
                if !stray.contains(&s) {
                    stray.push(s);
                }
            }
        }
        if !stray.is_empty() {
            return Err(format!(
                "{}: give {} a value first, e.g. {} = 1",
                cmd,
                stray.join(", "),
                stray[0]
            ));
        }
        let code = rhs.iter().map(|r| compile(r, &nm)).collect();
        Ok(System { vars, t, rhs, code })
    }

    fn dyn_start(&mut self, cmd: &str, n: &Node, k: usize) -> R<Vec<f64>> {
        let y0 = self.numbers(n, "the start values")?;
        if y0.len() != k {
            return Err(format!(
                "{}: give one start value per unknown ({} unknowns, {} values)",
                cmd,
                k,
                y0.len()
            ));
        }
        Ok(y0)
    }

    fn dyn_steps(&mut self, cmd: &str, n: Option<&Node>, span: f64) -> R<usize> {
        match n {
            // accuracy comes from the step splitting in ode::advance; the grid only
            // sets how finely crossings are looked for (every 0.02 time units)
            None => Ok((50.0 * span).ceil().clamp(1000.0, 2e6) as usize),
            Some(n) => {
                let s = self.number(n, "the number of steps")?;
                if !(s.fract() == 0.0 && (10.0..=1e7).contains(&s)) {
                    return Err(format!(
                        "{}: the number of steps is a whole number from 10 to 10000000",
                        cmd
                    ));
                }
                Ok(s as usize)
            }
        }
    }

    /// crossings(rhs, unknowns, t, start, t0, t1, g (, n)): the states where g(t, y)
    /// crosses zero upward, as rows [t y1 y2 ...]; n stops after that many
    fn crossings(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: crossings(rhs, unknowns, t, start, t0, t1, g) gives the states where g, an expression in t and the unknowns, crosses zero from below, one row [t y1 y2 ...] each; a last argument n stops after n crossings";
        if !(7..=8).contains(&args.len()) {
            return Err(usage.into());
        }
        let sys = self.dyn_system("crossings", &args[0], &args[1], &args[2])?;
        let n = sys.vars.len();
        let y0 = self.dyn_start("crossings", &args[3], n)?;
        let t0 = self.number(&args[4], "t0")?;
        let t1 = self.number(&args[5], "t1")?;
        if !(t1 > t0) {
            return Err("crossings: t1 must be later than t0".into());
        }
        let nm = sys.names();
        let ge = self.eval_hidden(
            &args[6],
            &nm.iter().map(|s| s.to_string()).collect::<Vec<_>>(),
        )?;
        let ge = flat(ge)
            .into_iter()
            .next()
            .ok_or("crossings: give the crossing condition as one expression")?;
        let fr = free(&ge, &nm);
        if !fr.is_empty() {
            return Err(format!(
                "crossings: the crossing condition may use only {} and the unknowns; give {} a value first",
                sys.t,
                fr.join(", ")
            ));
        }
        let gc = compile(&ge, &nm);
        let gval = |t: f64, y: &[f64]| {
            let mut a = y.to_vec();
            a.push(t);
            run(&gc, &a)
        };
        let most = match args.get(7) {
            None => usize::MAX,
            Some(m) => {
                let k = self.number(m, "the number of crossings")?;
                if !(k.fract() == 0.0 && k >= 1.0) {
                    return Err(
                        "crossings: the number of crossings to find is a whole number, 1 or more"
                            .into(),
                    );
                }
                k as usize
            }
        };
        let steps = self.dyn_steps("crossings", None, t1 - t0)?;
        let h = (t1 - t0) / steps as f64;
        let f = |t: f64, y: &[f64]| sys.f(t, y);
        let mut rows: Vec<Vec<f64>> = vec![];
        let mut y = y0.clone();
        let mut g0 = gval(t0, &y);
        let mut stopped = None;
        for i in 0..steps {
            let t = t0 + i as f64 * h;
            let Some(next) = ode::advance(&f, t, &y, h) else {
                stopped = Some(t);
                break;
            };
            if !next.iter().all(|v| v.is_finite() && v.abs() < 1e12) {
                stopped = Some(t);
                break;
            }
            let g1 = gval(t + h, &next);
            if g0 < 0.0 && g1 >= 0.0 {
                // bisection on the length of one accurate step from (t, y)
                let (mut lo, mut hi) = (0.0, h);
                let mut at = next.clone();
                for _ in 0..60 {
                    let mid = (lo + hi) / 2.0;
                    let Some(ym) = ode::advance(&f, t, &y, mid) else {
                        break;
                    };
                    if gval(t + mid, &ym) < 0.0 {
                        lo = mid;
                    } else {
                        hi = mid;
                        at = ym;
                    }
                    if hi - lo < 1e-13 * (1.0 + t.abs()) {
                        break;
                    }
                }
                let mut row = vec![t + hi];
                row.extend(at);
                rows.push(row);
                if rows.len() >= most {
                    break;
                }
            }
            y = next;
            g0 = g1;
        }
        let cols = std::iter::once(sys.t.clone())
            .chain(sys.vars.iter().cloned())
            .collect::<Vec<_>>()
            .join(" ");
        self.note(format!(
            "{} crossing{} of {} = 0 from below, one row [{}] each, between t = {} and {}{}.{}",
            rows.len(),
            if rows.len() == 1 { "" } else { "s" },
            crate::parser::source(&args[6]),
            cols,
            fmt(t0),
            fmt(t1),
            if rows.len() >= most && most != usize::MAX { " (stopped at the number asked for)" } else { "" },
            match stopped {
                Some(t) => format!(" The solution could not be continued past t = {} (it blows up or has a singularity there).", fmt(t)),
                None => String::new(),
            }
        ));
        Ok(Expr::Matrix(
            rows.into_iter()
                .map(|r| r.into_iter().map(Expr::float).collect())
                .collect(),
        ))
    }

    /// lyapunov(rhs, unknowns, t, start, t0, t1 (, steps)): the largest Lyapunov exponent
    fn lyapunov(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: lyapunov(rhs, unknowns, t, start, t0, t1) gives the largest Lyapunov exponent of dy/dt = rhs along the solution from start; a last argument sets the number of steps";
        if !(6..=7).contains(&args.len()) {
            return Err(usage.into());
        }
        let sys = self.dyn_system("lyapunov", &args[0], &args[1], &args[2])?;
        let n = sys.vars.len();
        let y0 = self.dyn_start("lyapunov", &args[3], n)?;
        let t0 = self.number(&args[4], "t0")?;
        let t1 = self.number(&args[5], "t1")?;
        if !(t1 > t0) {
            return Err("lyapunov: t1 must be later than t0".into());
        }
        let steps = self.dyn_steps("lyapunov", args.get(6), t1 - t0)?;
        let nm = sys.names();
        // the exact Jacobian d rhs_i / d y_j moves a small displacement along
        let jac: Vec<Vec<Code>> = sys
            .rhs
            .iter()
            .map(|r| {
                sys.vars
                    .iter()
                    .map(|v| compile(&simplify(&deriv(r, v)), &nm))
                    .collect()
            })
            .collect();
        let f = |t: f64, z: &[f64]| -> Vec<f64> {
            let (y, d) = z.split_at(n);
            let mut a = y.to_vec();
            a.push(t);
            let mut out: Vec<f64> = sys.code.iter().map(|g| run(g, &a)).collect();
            for row in &jac {
                out.push(row.iter().zip(d).map(|(g, dj)| run(g, &a) * dj).sum());
            }
            out
        };
        let h = (t1 - t0) / steps as f64;
        let mut z = y0.clone();
        z.extend(std::iter::repeat_n(1.0 / (n as f64).sqrt(), n));
        let (mut sum, mut half_sum, mut t_end) = (0.0, None, t1);
        for i in 0..steps {
            let t = t0 + i as f64 * h;
            let Some(next) = ode::advance(&f, t, &z, h) else {
                t_end = t;
                break;
            };
            if !next.iter().all(|v| v.is_finite()) {
                t_end = t;
                break;
            }
            z = next;
            let norm = z[n..].iter().map(|v| v * v).sum::<f64>().sqrt();
            if !(norm > 0.0) {
                return Err("lyapunov: the displacement vanished; try another start".into());
            }
            sum += norm.ln();
            for v in &mut z[n..] {
                *v /= norm;
            }
            if i + 1 == steps / 2 {
                half_sum = Some((sum, t + h));
            }
        }
        if !(t_end > t0) {
            return Err(
                "lyapunov: the solution could not be followed at all from this start".into(),
            );
        }
        let lam = sum / (t_end - t0);
        let mut note = format!(
            "The largest Lyapunov exponent along this solution, from t = {} to {}: about {} per unit of {}. ",
            fmt(t0),
            fmt(t_end),
            fmt(lam),
            sys.t
        );
        if lam > 0.0 {
            note += &format!(
                "Two nearby starts drift apart like e^({} {}): a small error doubles about every {} and grows a millionfold in about {}. A clearly positive exponent that stays put when the run gets longer is the mark of chaos; for regular motion the estimate keeps falling toward 0 as the run gets longer.",
                fmt(lam),
                sys.t,
                fmt(std::f64::consts::LN_2 / lam),
                fmt(6.0 * std::f64::consts::LN_10 / lam)
            );
        } else {
            note += "Zero or negative: nearby starts do not drift apart (regular motion, or motion settling down), at least over this time.";
        }
        if let Some((s, th)) = half_sum {
            if th > t0 && t_end >= t1 {
                note += &format!(
                    " Over the first half of the time the estimate was {}; if the two differ much, run longer.",
                    fmt(s / (th - t0))
                );
            }
        }
        if t_end < t1 {
            note += &format!(
                " The solution stopped at t = {} (it blows up or has a singularity there).",
                fmt(t_end)
            );
        }
        self.note(note);
        Ok(Expr::float(lam))
    }

    /// heatmap(M (, x0, x1, y0, y1)): the numbers of a matrix as colored cells
    fn heatmap(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: heatmap(M) or heatmap(M, x0, x1, y0, y1): the matrix M as colored cells, row 1 at the bottom (y0) and the last row at the top (y1), column 1 at x0 and the last column at x1";
        if args.len() != 1 && args.len() != 5 {
            return Err(usage.into());
        }
        let m = self.eval(&args[0])?;
        let Expr::Matrix(rows) = &m else {
            return Err("heatmap: give a matrix of numbers".into());
        };
        let h = rows.len();
        let w = rows.first().map(|r| r.len()).unwrap_or(0);
        if h == 0 || w == 0 || rows.iter().any(|r| r.len() != w) {
            return Err("heatmap: give a matrix of numbers".into());
        }
        let vals: Vec<Vec<f64>> = rows
            .iter()
            .map(|r| {
                r.iter()
                    .map(|x| {
                        x.num()
                            .or_else(|| evalf(x).num())
                            .map(|v| v.to_f64())
                            .unwrap_or(f64::NAN)
                    })
                    .collect()
            })
            .collect();
        let (x0, x1, y0, y1) = if args.len() == 5 {
            let (a, b) = self.range("heatmap", &args[1], &args[2])?;
            let (c, d) = self.range("heatmap", &args[3], &args[4])?;
            (a, b, c, d)
        } else {
            (1.0, w as f64, 1.0, h as f64)
        };
        let fin: Vec<f64> = vals
            .iter()
            .flatten()
            .copied()
            .filter(|v| v.is_finite())
            .collect();
        if fin.is_empty() {
            return Err("heatmap: the matrix has no finite numbers".into());
        }
        let lo = fin.iter().copied().fold(f64::INFINITY, f64::min);
        let hi = fin.iter().copied().fold(f64::NEG_INFINITY, f64::max);
        let span = if hi > lo { hi - lo } else { 1.0 };
        // a block of k x k pixels per cell, so the cells keep sharp edges when the
        // picture is scaled; top row of the picture = last row of the matrix
        let k = (480 / w.max(h)).clamp(1, 40);
        let mut px = Vec::with_capacity(w * h * k * k * 3);
        for r in (0..h).rev() {
            let mut line = Vec::with_capacity(w * k * 3);
            for c in 0..w {
                let v = vals[r][c];
                let rgb = if v.is_finite() {
                    ramp_rgb((v - lo) / span)
                } else {
                    [120, 120, 120]
                };
                for _ in 0..k {
                    line.extend_from_slice(&rgb);
                }
            }
            for _ in 0..k {
                px.extend_from_slice(&line);
            }
        }
        // half a cell beyond the outer centers
        let dx = if w > 1 {
            (x1 - x0) / (w - 1) as f64 / 2.0
        } else {
            0.5
        };
        let dy = if h > 1 {
            (y1 - y0) / (h - 1) as f64 / 2.0
        } else {
            0.5
        };
        let series = vec![Series {
            label: format!("from {} (blue) to {} (red)", fmt(lo), fmt(hi)),
            points: vec![],
            color: Some("#b40426".into()),
            ..Default::default()
        }];
        let mut fig = Figure::new(series, "x", "y", false);
        fig.image = Some(Raster {
            w: w * k,
            h: h * k,
            rgb: px,
            x0: x0 - dx,
            x1: x1 + dx,
            y0: y0 - dy,
            y1: y1 + dy,
        });
        fig.window = Some((x0 - dx, x1 + dx, y0 - dy, y1 + dy));
        let missing = vals.iter().flatten().filter(|v| !v.is_finite()).count();
        self.note(format!(
            "A {} × {} matrix as colors, blue for {} up to red for {}{}.",
            h,
            w,
            fmt(lo),
            fmt(hi),
            if missing > 0 {
                format!(
                    "; {} cell{} without a number {} grey",
                    missing,
                    if missing == 1 { "" } else { "s" },
                    if missing == 1 { "is" } else { "are" }
                )
            } else {
                String::new()
            }
        ));
        Ok(obj(Obj::Figure(fig)))
    }
}
