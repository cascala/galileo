//! Built-in commands beyond algebra: plotting, differential geometry and ODEs.

use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::geometry::{self, Metric};
use crate::numeric::{self, compile, run};
use crate::ode;
use crate::parser::Node;
use crate::plot::{self, Curve, Figure, Figure3D, Series, Surface};
use crate::print::show;
use std::rc::Rc;

pub(crate) fn obj(o: Obj) -> Expr {
    Expr::Obj(Rc::new(o))
}

/// x[i, j, ...] on a figure, metric or set of components
pub fn index_obj(o: &Obj, ix: &[usize]) -> R<Expr> {
    match o {
        Obj::Components(c) => c.get(ix),
        Obj::Metric(m) => match ix {
            [i, j] => {
                m.g.get(*i)
                    .and_then(|r| r.get(*j))
                    .cloned()
                    .ok_or_else(|| "index out of bounds".into())
            }
            _ => Err("a metric needs two indices, e.g. g[0,0]".into()),
        },
        Obj::Report(r) => match ix {
            [i] => r.formulas.get(*i).cloned().ok_or_else(|| {
                if r.formulas.is_empty() {
                    "this result has no formulas".to_string()
                } else {
                    format!("pick a formula from 0 to {}", r.formulas.len() - 1)
                }
            }),
            _ => Err("use one index to pick a formula, e.g. d[0]".into()),
        },
        _ => Err(format!("a {} can't be indexed", o.kind())),
    }
}

/// Names whose unknown calls are undefined functions: a(t), A(r), f(x), f2(x), a_1(t)
fn function_name(f: &str) -> bool {
    let mut c = f.chars();
    let first = c.next().is_some_and(|x| x.is_alphabetic());
    let rest: String = c.collect();
    first && (rest.is_empty() || rest.starts_with('_') || rest.chars().all(|x| x.is_ascii_digit()))
}

/// a plain name: a letter, then letters, digits or _
fn word(f: &str) -> bool {
    f.chars().next().is_some_and(|c| c.is_alphabetic())
        && f.chars().all(|c| c.is_alphanumeric() || c == '_')
}

/// the command whose name is f with one letter added or dropped, if any: f is then taken for a slip
fn near_command(f: &str) -> Option<&'static str> {
    fn one_edit(a: &str, b: &str) -> bool {
        let (a, b): (Vec<char>, Vec<char>) = (a.chars().collect(), b.chars().collect());
        let (short, long) = if a.len() <= b.len() {
            (&a, &b)
        } else {
            (&b, &a)
        };
        if long.len() - short.len() > 1 {
            return false;
        }
        let k = short
            .iter()
            .zip(long.iter())
            .take_while(|(x, y)| x == y)
            .count();
        // one letter too many or too few (sinx, sqr); a changed letter is not a slip,
        // or rho would be taken for who
        short.len() != long.len() && short[k..] == long[k + 1..]
    }
    crate::help::names()
        .into_iter()
        .find(|n| n.len() >= 3 && *n != f && one_edit(f, n))
}

pub(crate) fn ident(n: &Node, what: &str) -> R<String> {
    match n {
        Node::Ident(s) => Ok(s.clone()),
        _ => Err(format!("{} must be a variable name", what)),
    }
}

/// [r phi] or [r, phi]: a list of names, taken literally (not evaluated)
pub(crate) fn names(n: &Node, what: &str) -> R<Vec<String>> {
    match n {
        Node::Matrix(rows) => rows.iter().flatten().map(|x| ident(x, what)).collect(),
        Node::Ident(s) => Ok(vec![s.clone()]),
        _ => Err(format!("{} must be a list of names such as [r phi]", what)),
    }
}

fn flat(e: Expr) -> Vec<Expr> {
    match e {
        Expr::Matrix(m) => m.into_iter().flatten().collect(),
        other => vec![other],
    }
}

/// plot labels are the expressions as typed
pub(crate) fn label(n: &Node, _v: &Expr) -> String {
    crate::parser::source(n)
}

fn give_values(free: &[String]) -> String {
    format!(
        "give values to {} first, e.g. {} = 1",
        free.join(", "),
        free[0]
    )
}

/// A labelled solution: (label, [(t, state)])
type Trajectory = (String, Vec<(f64, Vec<f64>)>);

impl Session {
    pub(crate) fn command_call(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        if let Some(r) = self.files_call(f, args) {
            return r;
        }
        if let Some(r) = self.graph_call(f, args) {
            return r;
        }
        if let Some(r) = self.cov_call(f, args) {
            return r;
        }
        if let Some(r) = self.dyn_call(f, args) {
            return r;
        }
        if let Some(r) = self.pde_call(f, args) {
            return r;
        }
        if let Some(r) = self.schrod_call(f, args) {
            return r;
        }
        if let Some(r) = self.stoch_call(f, args) {
            return r;
        }
        if let Some(r) = self.finance_call(f, args) {
            return r;
        }
        if let Some(r) = self.control_call(f, args) {
            return r;
        }
        if let Some(r) = self.draw_call(f, args) {
            return r;
        }
        if let Some(r) = self.calculus_call(f, args) {
            return r;
        }
        if let Some(r) = self.transform_call(f, args) {
            return r;
        }
        if let Some(r) = self.models_call(f, args) {
            return r;
        }
        if let Some(r) = self.cas_call(f, args) {
            return r;
        }
        if let Some(r) = self.de_call(f, args) {
            return r;
        }
        if let Some(r) = self.units_call(f, args) {
            return r;
        }
        if let Some(r) = self.signal_call(f, args) {
            return r;
        }
        if let Some(r) = self.stats_call(f, args) {
            return r;
        }
        if let Some(r) = self.nm_call(f, args) {
            return r;
        }
        if let Some(r) = self.cx_call(f, args) {
            return r;
        }
        if let Some(r) = self.quantum_call(f, args) {
            return r;
        }
        if let Some(r) = self.la_call(f, args) {
            return r;
        }
        if let Some(r) = self.mv_call(f, args) {
            return r;
        }
        if let Some(r) = self.factor_call(f, args) {
            return r;
        }
        if let Some(r) = self.groups_call(f, args) {
            return r;
        }
        if let Some(r) = self.extra_call(f, args) {
            return r;
        }
        if let Some(r) = self.discover_call(f, args) {
            return r;
        }
        match f {
            "sound" | "tones" => self.sound_call(f, args),
            "plot" => self.plot(args),
            "parametric" => self.parametric(args),
            "animate" => self.animate(args),
            "plot3d" => self.plot3d(args),
            "surface" => self.surface(args),
            "parametric3d" => self.parametric3d(args),
            "show" => self.show(args),
            "metric" => self.metric(args),
            "ds2" => {
                let [g] = args else {
                    return Err("usage: ds2(g), with g a metric".into());
                };
                Ok(self.metric_arg(g, f)?.ds2())
            }
            "geodesics" => {
                let (g, s) =
                    match args {
                        [g] => (g, "s".to_string()),
                        [g, Node::Ident(s)] => (g, s.clone()),
                        _ => return Err(
                            "usage: geodesics(g) or geodesics(g, s), with s the curve parameter"
                                .into(),
                        ),
                    };
                let m = self.metric_arg(g, f)?;
                geometry::geodesics(&m, &s).map_err(|e| format!("geodesics: {}", e))
            }
            "nonzero" => {
                let independent = match args {
                    [_] => false,
                    [_, Node::Ident(w)] if w == "independent" => true,
                    _ => return Err("usage: nonzero(t) or nonzero(t, independent)".into()),
                };
                match self.eval(&args[0])? {
                    Expr::Obj(o) => match o.as_ref() {
                        Obj::Components(c) => Ok(geometry::nonzero_rows(c, independent)),
                        Obj::Metric(m) => geometry::metric_rows(m, independent),
                        other => Err(format!(
                            "nonzero needs a tensor or a metric, got a {}",
                            other.kind()
                        )),
                    },
                    other => Err(format!(
                        "nonzero needs a tensor or a metric, got {}",
                        show(&other)
                    )),
                }
            }
            "recoord" => {
                let [g, new, old] = args else {
                    return Err("usage: recoord(g, [u v], [x y]), with x and y the old coordinates written in the new ones u, v".into());
                };
                let m = self.metric_arg(g, f)?;
                let new = names(new, "the new coordinates")?;
                let old = flat(self.eval_hidden(old, &new)?);
                let out =
                    geometry::recoord(&m, &new, &old).map_err(|e| format!("recoord: {}", e))?;
                self.note_metric(&out);
                Ok(obj(Obj::Metric(out)))
            }
            "inducedmetric" => {
                if args.len() != 2 {
                    return Err("usage: inducedmetric([x(u,v) y(u,v) z(u,v)], [u v])".into());
                }
                let coords = names(&args[1], "the coordinates")?;
                let emb = flat(self.eval_hidden(&args[0], &coords)?);
                if emb.iter().any(|e| !e.is_scalar()) {
                    return Err("inducedmetric: the embedding must be a row of expressions".into());
                }
                let m = geometry::induced(&emb, &coords);
                self.note_metric(&m);
                Ok(obj(Obj::Metric(m)))
            }
            "odeplot" | "odesolve" => self.ode(f == "odeplot", args),
            "geodesic" => self.geodesic(args),
            "atan2" => {
                if args.len() != 2 {
                    return Err("atan2 takes 2 arguments".into());
                }
                let y = self.eval(&args[0])?;
                let x = self.eval(&args[1])?;
                if let (Some(a), Some(b)) = (y.num(), x.num()) {
                    if !a.is_exact() || !b.is_exact() {
                        return Ok(Expr::float(a.to_f64().atan2(b.to_f64())));
                    }
                }
                // exact real numbers (1, sqrt(3), pi): the exact angle of the point (x, y), in (-pi, pi]
                let real = |e: &Expr| {
                    e.symbols().is_empty() && !e.contains_const_i() && !crate::vcalc::has_float(e)
                };
                if real(&y) && real(&x) {
                    let sign = |e: &Expr| -> Option<f64> {
                        if crate::calc::simplify(e).is_zero() {
                            return Some(0.0);
                        }
                        crate::calc::evalf(e)
                            .num()
                            .map(|n| n.to_f64())
                            .filter(|v| v.is_finite())
                    };
                    if let (Some(yv), Some(xv)) = (sign(&y), sign(&x)) {
                        if xv == 0.0 && yv == 0.0 {
                            return Err("atan2(0, 0): the point (0, 0) has no angle".into());
                        }
                        let pi = Expr::Const(crate::expr::Const::Pi);
                        let half = crate::build::div(pi.clone(), Expr::int(2));
                        if xv == 0.0 {
                            return Ok(if yv > 0.0 {
                                half
                            } else {
                                crate::build::neg(half)
                            });
                        }
                        let at = |n: Expr, d: Expr| {
                            crate::calc::simplify(&crate::build::func(
                                crate::expr::Func::Atan,
                                crate::calc::simplify(&crate::build::div(n, d)),
                            ))
                        };
                        // left half-plane: pi - atan(y/|x|) above the axis, atan(|y|/|x|) - pi below,
                        // with a positive ratio so that exact angles such as atan(1/sqrt(3)) = pi/6 are found
                        let nx = crate::build::neg(x.clone());
                        return Ok(if xv > 0.0 {
                            at(y.clone(), x.clone())
                        } else if yv >= 0.0 {
                            crate::calc::simplify(&crate::build::sub(pi, at(y.clone(), nx)))
                        } else {
                            crate::calc::simplify(&crate::build::sub(
                                at(crate::build::neg(y.clone()), nx),
                                pi,
                            ))
                        });
                    }
                }
                Ok(Expr::Apply("atan2".into(), vec![y, x]))
            }
            _ if geometry::NAMED.contains(&f) => {
                if args.len() != 1 {
                    return Err(format!("{} takes a metric", f));
                }
                let m = self.metric_arg(&args[0], f)?;
                let v = geometry::named(f, &m).map_err(|e| format!("{}: {}", f, e))?;
                if let Expr::Obj(o) = &v {
                    if let Obj::Components(c) = o.as_ref() {
                        self.note2(c.listing(), c.markdown());
                        if f == "cottontensor" {
                            self.cotton_notes(c, m.dim());
                        }
                    }
                }
                Ok(v)
            }
            _ if function_name(f) && !self.vars.contains_key(f) => {
                let mut vals = vec![];
                for a in args {
                    let v = self.eval(a)?;
                    if !v.is_scalar() {
                        return Err(format!("{}: arguments must be expressions", f));
                    }
                    vals.push(v);
                }
                Ok(Expr::Apply(f.to_string(), vals))
            }
            // a longer name, as in rho(t) or mass(r): an unknown function when it is applied
            // to variables and is not a slip of a command name (sinx(1), sine(x))
            _ if word(f) && !self.vars.contains_key(f) && !args.is_empty() => {
                if let Some(near) = near_command(f) {
                    return Err(format!("unknown function {} (did you mean {}?)", f, near));
                }
                let mut vals = vec![];
                for a in args {
                    match self.eval(a) {
                        Ok(v) if v.is_scalar() => vals.push(v),
                        _ => return Err(format!("unknown function {}", f)),
                    }
                }
                if vals.iter().all(|v| v.symbols().is_empty()) {
                    return Err(format!("unknown function {}", f));
                }
                Ok(Expr::Apply(f.to_string(), vals))
            }
            _ => Err(format!("unknown function {}", f)),
        }
    }

    pub(crate) fn metric_arg(&mut self, n: &Node, f: &str) -> R<Metric> {
        match self.eval(n)? {
            Expr::Obj(o) => match &*o {
                Obj::Metric(m) => Ok(m.clone()),
                other => Err(format!("{} needs a metric, got a {}", f, other.kind())),
            },
            other => Err(format!(
                "{} needs a metric (e.g. g = metric([r phi], [1 0; 0 r^2])), got {}",
                f,
                show(&other)
            )),
        }
    }

    /// A number, or an error naming the argument
    pub(crate) fn number(&mut self, n: &Node, what: &str) -> R<f64> {
        let v = self.eval(n)?;
        let x = numeric::value(&v);
        if x.is_finite() {
            Ok(x)
        } else {
            Err(format!("{} must be a number, got {}", what, show(&v)))
        }
    }

    /// The history of a delay equation: start values that are numbers (held
    /// constant before t0) or expressions in t, one per unknown
    pub(crate) fn dde_history(
        &mut self,
        n: &Node,
        t: &str,
        count: usize,
        cmd: &str,
    ) -> R<Rc<dyn Fn(f64) -> Vec<f64>>> {
        let v = flat(self.eval_hidden(n, &[t.to_string()])?);
        if v.len() != count {
            return Err(format!(
                "{}: give one start value or history per unknown",
                cmd
            ));
        }
        for e in &v {
            let fr = numeric::free(e, &[t]);
            if !fr.is_empty() {
                return Err(format!(
                    "{}: the history may only use {}; {}",
                    cmd,
                    t,
                    give_values(&fr)
                ));
            }
        }
        let codes: Vec<numeric::Code> = v.iter().map(|e| compile(e, &[t])).collect();
        Ok(Rc::new(move |tt: f64| {
            codes.iter().map(|c| run(c, &[tt])).collect()
        }))
    }

    pub(crate) fn numbers(&mut self, n: &Node, what: &str) -> R<Vec<f64>> {
        let v = self.eval(n)?;
        let xs: Vec<f64> = flat(v.clone()).iter().map(numeric::value).collect();
        if xs.iter().all(|x| x.is_finite()) {
            Ok(xs)
        } else {
            Err(format!("{} must be numbers, got {}", what, show(&v)))
        }
    }

    /// Two numeric lists of the same length (at least two values), for plot(xs, ys) and scatter(xs, ys)
    pub(crate) fn two_lists(
        &mut self,
        a: &Node,
        b: &Node,
        f: &str,
    ) -> R<Option<(Vec<f64>, Vec<f64>)>> {
        if let Node::Ident(n) = b {
            // a plain name with no value is the variable of plot(f, x); s.y is a record field
            let known = self.vars.contains_key(n.as_str())
                || n.split_once('.')
                    .is_some_and(|(r, _)| self.vars.contains_key(r));
            if !known {
                return Ok(None);
            }
        }
        let (Ok(va), Ok(vb)) = (self.eval(a), self.eval(b)) else {
            return Ok(None);
        };
        // a single point [x0], [y0] may come out as two plain numbers
        let list = |v: Expr| -> Option<Vec<f64>> {
            match v {
                Expr::Matrix(_) => Some(flat(v).iter().map(numeric::value).collect()),
                ref e if !matches!(b, Node::Ident(_)) && e.is_scalar() => {
                    Some(vec![numeric::value(e)])
                }
                _ => None,
            }
        };
        let (Some(xs), Some(ys)) = (list(va), list(vb)) else {
            return Ok(None);
        };
        if xs.is_empty() || !xs.iter().chain(&ys).all(|x| x.is_finite()) {
            return Ok(None);
        }
        if xs.len() != ys.len() {
            return Err(format!(
                "{}: the two lists need the same length ({} and {})",
                f,
                xs.len(),
                ys.len()
            ));
        }
        Ok(Some((xs, ys)))
    }

    pub(crate) fn range(&mut self, cmd: &str, a: &Node, b: &Node) -> R<(f64, f64)> {
        let (x, y) = (self.number(a, "the range")?, self.number(b, "the range")?);
        if x == y {
            return Err(format!("{}: the range must be two different numbers", cmd));
        }
        Ok((x, y))
    }

    /// Evaluate `n` with `vars` unbound and compile it as a function of them
    /// n at each x: compiled once when n works out as a formula; run point by point
    /// when it calls a loop that would build an ever larger formula from x
    pub(crate) fn values_at(&mut self, n: &Node, var: &str, xs: &[f64]) -> R<Vec<f64>> {
        match self.function(n, &[var.to_string()]) {
            Ok((code, _)) => Ok(xs.iter().map(|&x| run(&code, &[x])).collect()),
            Err(e) if Session::grew(&e) => {
                let vals: Vec<Expr> = xs.iter().map(|&x| Expr::float(x)).collect();
                let out = self.with_values(n, var, &vals)?;
                Ok(out.iter().map(numeric::value).collect())
            }
            Err(e) => Err(e),
        }
    }

    pub(crate) fn function(&mut self, n: &Node, vars: &[String]) -> R<(numeric::Code, Expr)> {
        let v = self.eval_hidden(n, vars)?;
        if !v.is_scalar() {
            return Err(format!("can't plot {}", show(&v)));
        }
        let names: Vec<&str> = vars.iter().map(|s| s.as_str()).collect();
        Ok((compile(&v, &names), v))
    }

    // ---------- plots ----------

    fn plot(&mut self, args: &[Node]) -> R<Expr> {
        let usage =
            "usage: plot(f, x), plot(f1, f2, ..., x, from, to), or plot(xs, ys) for two lists";
        let k = args.len();
        if k == 2 {
            if let Some((xs, ys)) = self.two_lists(&args[0], &args[1], "plot")? {
                self.note(format!(
                    "plot: a line through the {} points (x, y) of the two lists.",
                    xs.len()
                ));
                let s = Series {
                    label: label(&args[1], &Expr::sym("y")),
                    points: xs.into_iter().zip(ys).collect(),
                    ..Default::default()
                };
                return Ok(obj(Obj::Figure(Figure::new(vec![s], "", "", false))));
            }
        }
        // plot(f..., x, from, to) when the last two are numbers, else plot(f..., x) on -10..10
        let explicit = k >= 4 && matches!(args[k - 3], Node::Ident(_)) && {
            let a = self.eval(&args[k - 2]).map(|v| numeric::value(&v));
            let b = self.eval(&args[k - 1]).map(|v| numeric::value(&v));
            matches!((a, b), (Ok(a), Ok(b)) if a.is_finite() && b.is_finite())
        };
        let (fs, var, a, b) = if explicit {
            let (a, b) = self.range("plot", &args[k - 2], &args[k - 1])?;
            (
                &args[..k - 3],
                ident(&args[k - 3], "the plot variable")?,
                a,
                b,
            )
        } else if k >= 2 && matches!(args[k - 1], Node::Ident(_)) {
            (
                &args[..k - 1],
                ident(&args[k - 1], "the plot variable")?,
                -10.0,
                10.0,
            )
        } else {
            return Err(usage.into());
        };
        let xs = plot::steps(a.min(b), a.max(b), plot::SAMPLES);
        let mut series = vec![];
        for n in fs {
            let ys = self.values_at(n, &var, &xs)?;
            // a stored result worked out while the plot variable had a value (r = f(s) with
            // s = 0.9 set earlier) no longer depends on it and plots as a flat line
            let flat = ys.len() > 1 && ys.iter().all(|y| y.is_finite() && *y == ys[0]);
            if flat && !matches!(n, Node::Num(_)) {
                if let Some(v) = self.vars.get(&var).cloned() {
                    self.note(format!(
                        "plot: {} does not change with {}. {} has the value {} in this session, so an expression stored while it had that value was worked out at that value. Define it as a function, such as f({}) := ..., or clear({}) and define it again.",
                        label(n, &Expr::zero()), var, var, crate::print::show(&v), var, var
                    ));
                }
            }
            series.push(Series {
                label: label(n, &Expr::zero()),
                points: xs.iter().copied().zip(ys).collect(),
                ..Default::default()
            });
        }
        Ok(obj(Obj::Figure(Figure::new(series, &var, "", false))))
    }

    fn parametric(&mut self, args: &[Node]) -> R<Expr> {
        let [fx, fy, t, a, b] = args else {
            return Err("usage: parametric(fx, fy, t, from, to)".into());
        };
        let t = ident(t, "the parameter")?;
        let (a, b) = self.range("parametric", a, b)?;
        let (gx, vx) = self.function(fx, std::slice::from_ref(&t))?;
        let (gy, vy) = self.function(fy, std::slice::from_ref(&t))?;
        let pts = plot::steps(a, b, plot::SAMPLES)
            .iter()
            .map(|&s| (run(&gx, &[s]), run(&gy, &[s])))
            .collect();
        let s = Series {
            label: format!("({}, {})", label(fx, &vx), label(fy, &vy)),
            points: pts,
            ..Default::default()
        };
        Ok(obj(Obj::Figure(Figure::new(vec![s], "", "", true))))
    }

    /// animate(f, x, a, b, t, t0, t1[, frames]): the curve y = f(x, t) as t runs;
    /// animate(fx, fy, t, t0, t1[, frames]): a point moving along a path;
    /// animate(xs, ys): a point moving through data (a numeric solution)
    fn animate(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: animate(f, x, a, b, t, t0, t1) for a curve that moves, animate(fx, fy, t, t0, t1) for a moving point, animate(xs, ys) for data; an optional last argument sets the number of frames (60)";
        let frames_arg = |s: &mut Session, n: Option<&Node>| -> R<usize> {
            match n {
                None => Ok(60),
                Some(n) => {
                    let k = s.number(n, "the number of frames")?;
                    if !(2.0..=1000.0).contains(&k) {
                        return Err("animate: between 2 and 1000 frames".into());
                    }
                    Ok(k as usize)
                }
            }
        };
        let tag = |t: &str, v: f64| {
            format!("{} = {}", t, {
                let r = (v * 1000.0).round() / 1000.0;
                if r == r.trunc() {
                    format!("{}", r as i64)
                } else {
                    format!("{}", r)
                }
            })
        };
        match args.len() {
            7 | 8 => {
                let [f, x, a, b, t, t0, t1] = &args[..7] else {
                    unreachable!()
                };
                let nf = frames_arg(self, args.get(7))?;
                let (x, t) = (ident(x, "x")?, ident(t, "the time")?);
                let (a, b) = self.range("animate", a, b)?;
                let (t0, t1) = self.range("animate", t0, t1)?;
                let (g, e) = self.function(f, &[x.clone(), t.clone()])?;
                let xs = plot::steps(a, b, plot::SAMPLES);
                let ts = plot::steps(t0, t1, nf - 1);
                let at = |tv: f64| {
                    xs.iter()
                        .map(|&xv| (xv, run(&g, &[xv, tv])))
                        .collect::<Vec<_>>()
                };
                let mut fig = Figure::new(
                    vec![Series {
                        label: label(f, &e),
                        points: at(t0),
                        ..Default::default()
                    }],
                    &x,
                    "",
                    false,
                );
                fig.frames = ts
                    .iter()
                    .map(|&tv| plot::Frame {
                        label: tag(&t, tv),
                        series: vec![(0, at(tv))],
                    })
                    .collect();
                Ok(obj(Obj::Figure(fig)))
            }
            5 | 6 => {
                let [fx, fy, t, t0, t1] = &args[..5] else {
                    unreachable!()
                };
                let nf = frames_arg(self, args.get(5))?;
                let t = ident(t, "the time")?;
                let (t0, t1) = self.range("animate", t0, t1)?;
                let ts1 = std::slice::from_ref(&t);
                let (gx, ex) = self.function(fx, ts1)?;
                let (gy, ey) = self.function(fy, ts1)?;
                let p = |tv: f64| (run(&gx, &[tv]), run(&gy, &[tv]));
                let path: Vec<(f64, f64)> = plot::steps(t0, t1, plot::SAMPLES)
                    .iter()
                    .map(|&tv| p(tv))
                    .collect();
                let ts = plot::steps(t0, t1, nf - 1);
                Ok(obj(Obj::Figure(moving_point(
                    path,
                    format!("({}, {})", label(fx, &ex), label(fy, &ey)),
                    ts.iter().map(|&tv| (tag(&t, tv), p(tv))).collect(),
                ))))
            }
            2 => {
                // matrices with a row per point: a linkage (pendulum rods), drawn joined
                let (mx, my) = (self.eval(&args[0])?, self.eval(&args[1])?);
                if let (Expr::Matrix(rx), Expr::Matrix(ry)) = (&mx, &my) {
                    if rx.len() > 1 || ry.len() > 1 {
                        return self.animate_linkage(rx, ry);
                    }
                }
                let xs = self.numbers(&args[0], "animate")?;
                let ys = self.numbers(&args[1], "animate")?;
                if xs.len() != ys.len() || xs.len() < 2 {
                    return Err("animate(xs, ys): two lists of the same length".into());
                }
                let path: Vec<(f64, f64)> = xs.iter().copied().zip(ys.iter().copied()).collect();
                let step = path.len().div_ceil(200).max(1);
                let pts: Vec<(String, (f64, f64))> = path
                    .iter()
                    .enumerate()
                    .step_by(step)
                    .map(|(k, &q)| (format!("point {}", k + 1), q))
                    .collect();
                Ok(obj(Obj::Figure(moving_point(
                    path,
                    "the moving point".into(),
                    pts,
                ))))
            }
            _ => Err(usage.into()),
        }
    }

    /// animate(X, Y) with one row per point and one column per moment: at each moment
    /// the points are joined in order (rods of a pendulum, arms of a linkage), and the
    /// last point leaves a trail
    fn animate_linkage(&mut self, rx: &[Vec<Expr>], ry: &[Vec<Expr>]) -> R<Expr> {
        let bad = "animate(X, Y): X and Y are matrices of the same size, one row per point and one column per moment";
        let num = |rows: &[Vec<Expr>]| -> R<Vec<Vec<f64>>> {
            rows.iter()
                .map(|r| {
                    r.iter()
                        .map(|x| {
                            x.num()
                                .or_else(|| crate::calc::evalf(x).num())
                                .map(|v| v.to_f64())
                                .ok_or_else(|| bad.to_string())
                        })
                        .collect()
                })
                .collect()
        };
        let (xs, ys) = (num(rx)?, num(ry)?);
        let k = xs.len();
        let m = xs[0].len();
        if ys.len() != k || m < 2 || xs.iter().chain(&ys).any(|r| r.len() != m) {
            return Err(bad.into());
        }
        let at = |j: usize| -> Vec<(f64, f64)> { (0..k).map(|i| (xs[i][j], ys[i][j])).collect() };
        let trail: Vec<(f64, f64)> = (0..m).map(|j| (xs[k - 1][j], ys[k - 1][j])).collect();
        let step = m.div_ceil(300).max(1);
        let picks: Vec<usize> = (0..m).step_by(step).collect();
        let mut fig = Figure::new(
            vec![
                Series {
                    label: "trail of the last point".into(),
                    points: vec![trail[0]],
                    thin: true,
                    ..Default::default()
                },
                Series {
                    label: "the linkage".into(),
                    points: at(0),
                    ..Default::default()
                },
                Series {
                    label: "the points".into(),
                    points: at(0),
                    markers: true,
                    ..Default::default()
                },
            ],
            "x",
            "y",
            true,
        );
        // the trail grows; the view stays put, fixed by the whole motion
        let all: Vec<(f64, f64)> = xs
            .iter()
            .flatten()
            .copied()
            .zip(ys.iter().flatten().copied())
            .collect();
        let (x0, x1) = all
            .iter()
            .fold((f64::INFINITY, f64::NEG_INFINITY), |(a, b), p| {
                (a.min(p.0), b.max(p.0))
            });
        let (y0, y1) = all
            .iter()
            .fold((f64::INFINITY, f64::NEG_INFINITY), |(a, b), p| {
                (a.min(p.1), b.max(p.1))
            });
        let pad = 0.06 * (x1 - x0).max(y1 - y0).max(1e-9);
        fig.window = Some((x0 - pad, x1 + pad, y0 - pad, y1 + pad));
        fig.frames = picks
            .iter()
            .map(|&j| plot::Frame {
                label: format!("moment {}", j + 1),
                series: vec![
                    (0, trail[j.saturating_sub(60 * step)..=j].to_vec()),
                    (1, at(j)),
                    (2, at(j)),
                ],
            })
            .collect();
        self.note(format!(
            "An animation of {} points joined in order, over {} moments ({} frames); the last point leaves a trail.",
            k,
            m,
            picks.len()
        ));
        Ok(obj(Obj::Figure(fig)))
    }

    fn grid(
        &mut self,
        f: &Node,
        u: &str,
        v: &str,
        us: &[f64],
        vs: &[f64],
    ) -> R<(Vec<Vec<f64>>, Expr)> {
        let (g, e) = self.function(f, &[u.to_string(), v.to_string()])?;
        Ok((
            us.iter()
                .map(|&a| vs.iter().map(|&b| run(&g, &[a, b])).collect())
                .collect(),
            e,
        ))
    }

    fn plot3d(&mut self, args: &[Node]) -> R<Expr> {
        let [f, x, a, b, y, c, d] = args else {
            return Err("usage: plot3d(f, x, from, to, y, from, to)".into());
        };
        let (x, y) = (ident(x, "x")?, ident(y, "y")?);
        let (x0, x1) = self.range("plot3d", a, b)?;
        let (y0, y1) = self.range("plot3d", c, d)?;
        let xs = plot::steps(x0, x1, plot::GRID - 1);
        let ys = plot::steps(y0, y1, plot::GRID - 1);
        let (gz, e) = self.grid(f, &x, &y, &xs, &ys)?;
        let gx = xs.iter().map(|&a| ys.iter().map(|_| a).collect()).collect();
        let gy = xs.iter().map(|_| ys.clone()).collect();
        let s = Surface {
            label: label(f, &e),
            x: gx,
            y: gy,
            z: gz,
        };
        Ok(obj(Obj::Figure3D(Figure3D::new(
            vec![s],
            vec![],
            [&x, &y, "z"],
            false,
        ))))
    }

    fn surface(&mut self, args: &[Node]) -> R<Expr> {
        let [fx, fy, fz, u, a, b, v, c, d] = args else {
            return Err("usage: surface(fx, fy, fz, u, from, to, v, from, to)".into());
        };
        let (u, v) = (ident(u, "u")?, ident(v, "v")?);
        let (u0, u1) = self.range("surface", a, b)?;
        let (v0, v1) = self.range("surface", c, d)?;
        let us = plot::steps(u0, u1, plot::GRID - 1);
        let vs = plot::steps(v0, v1, plot::GRID - 1);
        let (x, ex) = self.grid(fx, &u, &v, &us, &vs)?;
        let (y, ey) = self.grid(fy, &u, &v, &us, &vs)?;
        let (z, ez) = self.grid(fz, &u, &v, &us, &vs)?;
        let s = Surface {
            label: format!(
                "({}, {}, {})",
                label(fx, &ex),
                label(fy, &ey),
                label(fz, &ez)
            ),
            x,
            y,
            z,
        };
        Ok(obj(Obj::Figure3D(Figure3D::new(
            vec![s],
            vec![],
            ["x", "y", "z"],
            true,
        ))))
    }

    fn parametric3d(&mut self, args: &[Node]) -> R<Expr> {
        let [fx, fy, fz, t, a, b] = args else {
            return Err("usage: parametric3d(fx, fy, fz, t, from, to)".into());
        };
        let t = ident(t, "the parameter")?;
        let (a, b) = self.range("parametric3d", a, b)?;
        let ts = std::slice::from_ref(&t);
        let (gx, ex) = self.function(fx, ts)?;
        let (gy, ey) = self.function(fy, ts)?;
        let (gz, ez) = self.function(fz, ts)?;
        let pts = plot::steps(a, b, plot::CURVE3D_SAMPLES)
            .iter()
            .map(|&s| (run(&gx, &[s]), run(&gy, &[s]), run(&gz, &[s])))
            .collect();
        let c = Curve {
            label: format!(
                "({}, {}, {})",
                label(fx, &ex),
                label(fy, &ey),
                label(fz, &ez)
            ),
            points: pts,
        };
        Ok(obj(Obj::Figure3D(Figure3D::new(
            vec![],
            vec![c],
            ["x", "y", "z"],
            true,
        ))))
    }

    fn show(&mut self, args: &[Node]) -> R<Expr> {
        let mut figs = vec![];
        for a in args {
            match self.eval(a)? {
                Expr::Obj(o) if matches!(*o, Obj::Figure(_) | Obj::Figure3D(_)) => figs.push(o),
                other => return Err(format!("show: {} is not a plot", show(&other))),
            }
        }
        let Some(first) = figs.first().cloned() else {
            return Err("usage: show(figure1, figure2, ...)".into());
        };
        match &*first {
            Obj::Figure(f) => {
                let mut acc = f.clone();
                for g in &figs[1..] {
                    match &**g {
                        Obj::Figure(g) => acc = acc.overlay(g),
                        _ => {
                            return Err(
                                "show: all arguments must be 2D plots, or all 3D plots".into()
                            );
                        }
                    }
                }
                Ok(obj(Obj::Figure(acc)))
            }
            Obj::Figure3D(f) => {
                let mut acc = f.clone();
                for g in &figs[1..] {
                    match &**g {
                        Obj::Figure3D(g) => acc = acc.overlay(g),
                        _ => {
                            return Err(
                                "show: all arguments must be 2D plots, or all 3D plots".into()
                            );
                        }
                    }
                }
                Ok(obj(Obj::Figure3D(acc)))
            }
            _ => unreachable!(),
        }
    }

    // ---------- geometry ----------

    fn metric(&mut self, args: &[Node]) -> R<Expr> {
        let [c, m] = args else {
            return Err("usage: metric([x1 x2 ...], ds2) or metric([x1 x2 ...], [g11 g12 ...; g21 g22 ...])".into());
        };
        let coords = match c {
            Node::Matrix(_) | Node::Ident(_) => names(c, "metric: the first argument")?,
            // computed coordinates, such as coords(g)
            other => match self.eval(other)? {
                Expr::Matrix(m) => m
                    .into_iter()
                    .flatten()
                    .map(|x| match x {
                        Expr::Sym(s) => Ok(s),
                        _ => {
                            Err("metric: the coordinates must be names such as [r phi]".to_string())
                        }
                    })
                    .collect::<R<Vec<String>>>()?,
                _ => {
                    return Err(
                        "metric: the first argument must be a list of names such as [r phi]".into(),
                    );
                }
            },
        };
        // the differentials dr, dphi of the coordinates stay symbols too
        let mut keep = coords.clone();
        keep.extend(coords.iter().map(|x| format!("d{}", x)));
        let g = match self.eval_hidden(m, &keep)? {
            Expr::Matrix(g) => g,
            q if q.is_scalar() && coords.iter().any(|x| q.contains_sym(&format!("d{}", x))) => {
                let m = Metric::from_ds2(coords, &q).map_err(|e| format!("metric: {}", e))?;
                self.note_metric(&m);
                return Ok(obj(Obj::Metric(m)));
            }
            v if coords.len() == 1 && v.is_scalar() => vec![vec![v]],
            _ => return Err(
                "metric: the second argument must be the line element (dr^2 + r^2*dphi^2) or a square matrix with one row per coordinate"
                    .into(),
            ),
        };
        let m = Metric::new(coords, g)?;
        self.note_metric(&m);
        Ok(obj(Obj::Metric(m)))
    }

    /// The line element of a metric as its explanation
    pub(crate) fn note_metric(&mut self, m: &Metric) {
        self.note2(format!("ds^2 = {}", m.ds2_text()), m.latex());
    }

    /// Substitute session values into e, leaving the given names alone
    fn values(&mut self, e: &Expr, keep: &[String]) -> Expr {
        let k = self.hidden.len();
        self.hidden.extend(keep.iter().cloned());
        let r = self.resolve(e, &mut vec![]);
        self.hidden.truncate(k);
        r
    }

    /// map expressions for odeplot / geodesic: 2 entries give a 2D plot, 3 a 3D plot
    fn figure(
        &mut self,
        trajs: Vec<Trajectory>,
        names: &[String],
        map: Vec<Expr>,
        equal: bool,
    ) -> R<Expr> {
        let nm: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
        let fs: Vec<numeric::Code> = map.iter().map(|m| compile(m, &nm)).collect();
        let labels: Vec<String> = map.iter().map(show).collect();
        let at = |t: f64, y: &[f64]| -> Vec<f64> {
            let mut a = y.to_vec();
            a.push(t);
            a
        };
        match map.len() {
            2 => {
                let series = trajs
                    .into_iter()
                    .map(|(l, pts)| Series {
                        label: l,
                        points: ode::thin_path(
                            &pts.iter()
                                .map(|(t, y)| {
                                    let a = at(*t, y);
                                    (run(&fs[0], &a), run(&fs[1], &a))
                                })
                                .collect::<Vec<_>>(),
                            2 * ode::MAX_PLOT_POINTS,
                        ),
                        ..Default::default()
                    })
                    .collect();
                Ok(obj(Obj::Figure(Figure::new(
                    series, &labels[0], &labels[1], equal,
                ))))
            }
            3 => {
                let curves = trajs
                    .into_iter()
                    .map(|(l, pts)| Curve {
                        label: l,
                        points: ode::thin(&pts, ode::MAX_PLOT_POINTS)
                            .iter()
                            .map(|(t, y)| {
                                let a = at(*t, y);
                                (run(&fs[0], &a), run(&fs[1], &a), run(&fs[2], &a))
                            })
                            .collect(),
                    })
                    .collect();
                Ok(obj(Obj::Figure3D(Figure3D::new(
                    vec![],
                    curves,
                    [&labels[0], &labels[1], &labels[2]],
                    equal,
                ))))
            }
            _ => Err(
                "the plot map must have 2 entries (2D) or 3 entries (3D), e.g. [x y] or [x y z]"
                    .into(),
            ),
        }
    }

    /// odeplot([f1 f2], [y1 y2], t, [y1_0 y2_0], t0, t1, [X Y] (, steps))
    /// odesolve([f1 f2], [y1 y2], t, [y1_0 y2_0], t0, t1 (, steps))
    fn ode(&mut self, plot: bool, args: &[Node]) -> R<Expr> {
        let usage = if plot {
            "usage: odeplot([f1 f2], [y1 y2], t, [y1_0 y2_0], t0, t1, [X Y]) where X, Y (and Z for 3D) are expressions in t, y1, y2"
        } else {
            "usage: odesolve([f1 f2], [y1 y2], t, [y1_0 y2_0], t0, t1)"
        };
        let stiff = matches!(args.last(), Some(Node::Str(s)) if s == "stiff");
        let args = if stiff { &args[..args.len() - 1] } else { args };
        if let Some(Node::Str(s)) = args.last() {
            return Err(format!(
                "{}: unknown option \"{}\"; the option is \"stiff\"",
                if plot { "odeplot" } else { "odesolve" },
                s
            ));
        }
        let (map, steps) = match (plot, args.len()) {
            (true, 7) => (Some(&args[6]), None),
            (true, 8) => (Some(&args[6]), Some(&args[7])),
            (false, 6) => (None, None),
            (false, 7) => (None, Some(&args[6])),
            _ => return Err(usage.into()),
        };
        let vars = names(&args[1], "the unknowns")?;
        let t = ident(&args[2], "the independent variable")?;
        let mut all = vars.clone();
        all.push(t.clone());
        let rhs = flat(self.eval_hidden(&args[0], &all)?);
        let cmd = if plot { "odeplot" } else { "odesolve" };
        // delay equations: y(t - tau) in a right-hand side
        let delay = if crate::dde::has_lags(&rhs, &vars) {
            if stiff {
                return Err(format!(
                    "{}: the stiff solver doesn't take delayed terms; leave out \"stiff\"",
                    cmd
                ));
            }
            let (r, lags) =
                crate::dde::split(&rhs, &vars, &t).map_err(|e| format!("{}: {}", cmd, e))?;
            let hist = self.dde_history(&args[3], &t, vars.len(), cmd)?;
            Some((r, lags, hist))
        } else {
            None
        };
        let y0 = match &delay {
            Some((_, _, hist)) => hist(self.number(&args[4], "t0")?),
            None => self.numbers(&args[3], "the start values")?,
        };
        // odeplot: several rows of start values draw several solutions
        let several =
            plot && !vars.is_empty() && y0.len() > vars.len() && y0.len() % vars.len() == 0;
        let starts: Vec<Vec<f64>> = if several {
            y0.chunks(vars.len()).map(|c| c.to_vec()).collect()
        } else {
            vec![y0.clone()]
        };
        let y0 = starts[0].clone();
        if rhs.len() != vars.len() || y0.len() != vars.len() {
            return Err(format!(
                "{}: give one equation and one start value per unknown",
                if plot { "odeplot" } else { "odesolve" }
            ));
        }
        let t0 = self.number(&args[4], "t0")?;
        let t1 = self.number(&args[5], "t1")?;
        let steps_given = steps.is_some();
        let steps = match steps {
            Some(s) => self.number(s, "the number of steps")?.max(1.0) as usize,
            None => ode::DEFAULT_STEPS,
        };
        let mut nm_all = all.clone();
        let rhs = match &delay {
            Some((r, lags, _)) => {
                nm_all.extend((0..lags.len()).map(crate::dde::lag_name));
                for (_, a) in lags {
                    let base: Vec<&str> = all.iter().map(|s| s.as_str()).collect();
                    let fr = numeric::free(a, &base);
                    if !fr.is_empty() {
                        return Err(give_values(&fr));
                    }
                }
                r.clone()
            }
            None => rhs,
        };
        let nm: Vec<&str> = nm_all.iter().map(|s| s.as_str()).collect();
        let mut free = vec![];
        for r in &rhs {
            for s in numeric::free(r, &nm) {
                if !free.contains(&s) {
                    free.push(s);
                }
            }
        }
        if !free.is_empty() {
            return Err(give_values(&free));
        }
        let dsys = delay
            .as_ref()
            .map(|(r, lags, h)| (crate::dde::System::new(r, lags, &vars, &t), h));
        let fs: Vec<numeric::Code> = rhs.iter().map(|r| compile(r, &nm)).collect();
        let n = vars.len();
        let f = |tt: f64, y: &[f64]| -> Vec<f64> {
            let mut a = y.to_vec();
            a.push(tt);
            fs.iter().map(|g| run(g, &a)).collect()
        };
        if stiff && steps_given {
            return Err(
                "with \"stiff\" the solver picks its own steps: leave out the number of steps"
                    .into(),
            );
        }
        // stiff: implicit Radau steps with the exact Jacobian d rhs_i / d y_j
        let jac: Vec<Vec<numeric::Code>> = if stiff {
            rhs.iter()
                .map(|r| {
                    vars.iter()
                        .map(|v| compile(&crate::calc::simplify(&crate::calc::deriv(r, v)), &nm))
                        .collect()
                })
                .collect()
        } else {
            vec![]
        };
        let jf = |tt: f64, y: &[f64]| -> Vec<Vec<f64>> {
            let mut a = y.to_vec();
            a.push(tt);
            jac.iter()
                .map(|r| r.iter().map(|g| run(g, &a)).collect())
                .collect()
        };
        let solver = crate::stiff::Stiff {
            f: &f,
            jac: &jf,
            rtol: 1e-8,
            atol: 1e-10,
        };
        let solve = |s0: &[f64]| -> R<Vec<(f64, Vec<f64>)>> {
            if let Some((sys, hist)) = &dsys {
                let _ = s0;
                sys.solve(&***hist, t0, t1, steps)
                    .map_err(|e| format!("{}: {}", cmd, e))
            } else if stiff {
                solver
                    .solve(s0, t0, t1, (t1 - t0).abs() / 400.0)
                    .map_err(|e| format!("{}: {}", if plot { "odeplot" } else { "odesolve" }, e))
            } else {
                Ok(ode::rk4(&f, s0, t0, t1, steps))
            }
        };
        let traj = solve(&y0)?;
        if dsys.is_some() {
            self.note(format!(
                "Delay equation, solved by the method of steps: {} Runge-Kutta steps from t = {} to {}; each delayed value comes from the history before t0 or, later, from the solution found so far, by cubic interpolation between steps.",
                traj.len() - 1, crate::parser::source(&args[4]), crate::parser::source(&args[5])
            ));
        }
        if stiff {
            self.note(format!(
                "Stiff solver: implicit Radau steps (order 5, stable however fast the quick parts decay), each solved by Newton's method with the exact Jacobian ∂rhs/∂y; the step size adapts to keep the error near 10⁻⁸ relative. {} steps from t = {} to {}.",
                traj.len() - 1, crate::parser::source(&args[4]), crate::parser::source(&args[5])
            ));
        }
        if several {
            let m = map.unwrap();
            let ms = flat(self.eval_hidden(m, &all)?);
            let polar =
                ms.len() == 2 && show(&ms[0]).contains("cos(") && show(&ms[1]).contains("sin(");
            let what = if ms.len() == 2 {
                show(&ms[1])
            } else {
                "solution".into()
            };
            let trajs: Vec<Trajectory> = starts
                .iter()
                .map(|s0| {
                    let label = format!(
                        "{} from [{}]",
                        what,
                        s0.iter()
                            .map(|v| if v.fract() == 0.0 && v.abs() < 1e15 {
                                format!("{}", *v as i64)
                            } else {
                                crate::num::fmt_float(*v)
                            })
                            .collect::<Vec<_>>()
                            .join(", ")
                    );
                    solve(s0).map(|t| (label, t))
                })
                .collect::<R<Vec<_>>>()?;
            return self.figure(trajs, &all, ms, polar);
        }
        match map {
            None => {
                let last = &traj[traj.len() - 1];
                if (last.0 - t1).abs() > 1e-9 * t1.abs().max(1.0) {
                    return Err(format!(
                        "odesolve: the solution breaks down at t = {}; if the equations are stiff (parts that change on very different time scales), add \"stiff\" as the last argument",
                        last.0
                    ));
                }
                let row: Vec<Expr> = last.1.iter().map(|v| Expr::float(*v)).collect();
                Ok(if n == 1 {
                    row[0].clone()
                } else {
                    Expr::Matrix(vec![row])
                })
            }
            Some(m) => {
                let ms = flat(self.eval_hidden(m, &all)?);
                let polar =
                    ms.len() == 2 && show(&ms[0]).contains("cos(") && show(&ms[1]).contains("sin(");
                // name the curve after what is drawn vertically (or the whole map in 3D)
                let name = match ms.len() {
                    2 => show(&ms[1]),
                    _ => "solution".into(),
                };
                self.figure(vec![(name, traj)], &all, ms, polar)
            }
        }
    }

    /// geodesic(g, [x0 ...], [v0 ...] (one row per geodesic), s1 (, [X Y (Z)] (, steps)))
    fn geodesic(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: geodesic(g, [x0 y0], [vx vy], s1) or geodesic(g, x0, v0, s1, [X Y Z]) with X, Y, Z expressions in the coordinates";
        if args.len() < 4 || args.len() > 6 {
            return Err(usage.into());
        }
        let m = self.metric_arg(&args[0], "geodesic")?;
        let n = m.dim();
        let xs = m.coords.clone();
        let x0 = self.numbers(&args[1], "geodesic: the start point")?;
        if x0.len() != n {
            return Err(format!("geodesic: the start point needs {} numbers", n));
        }
        let v0s: Vec<Vec<f64>> = match self.eval(&args[2])? {
            Expr::Matrix(rows) if rows[0].len() == n => rows
                .iter()
                .map(|r| r.iter().map(numeric::value).collect())
                .collect(),
            _ => {
                return Err(format!(
                    "geodesic: the start velocity needs {} numbers (or one row of {} per geodesic)",
                    n, n
                ));
            }
        };
        if v0s.iter().flatten().any(|v| !v.is_finite()) {
            return Err("geodesic: the start velocity must be numbers".into());
        }
        let s1 = self.number(&args[3], "geodesic: the length s1")?;
        let steps = match args.get(5) {
            Some(s) => self.number(s, "the number of steps")?.max(1.0) as usize,
            None => ode::DEFAULT_STEPS / 4,
        };
        let cv = geometry::curvature(&m)?;
        let nm: Vec<&str> = xs.iter().map(|s| s.as_str()).collect();
        let mut terms = vec![];
        let mut free: Vec<String> = vec![];
        for a in 0..n {
            for b in 0..n {
                for c in b..n {
                    let g = cv.gamma(a, b, c).clone();
                    if g.is_zero() {
                        continue;
                    }
                    let g = self.values(&g, &xs);
                    for s in numeric::free(&g, &nm) {
                        if !free.contains(&s) {
                            free.push(s);
                        }
                    }
                    terms.push((a, b, c, compile(&g, &nm)));
                }
            }
        }
        if !free.is_empty() {
            return Err(format!("geodesic: {}", give_values(&free)));
        }
        let f = |_: f64, y: &[f64]| -> Vec<f64> {
            let mut out = y[n..2 * n].to_vec();
            out.resize(2 * n, 0.0);
            for (a, b, c, g) in &terms {
                let w = if b == c { 1.0 } else { 2.0 };
                out[n + a] -= w * run(g, &y[..n]) * y[n + b] * y[n + c];
            }
            out
        };
        let trajs: Vec<Trajectory> = v0s
            .iter()
            .enumerate()
            .map(|(i, v0)| {
                let mut y0 = x0.clone();
                y0.extend(v0);
                (
                    format!("geodesic {}", i + 1),
                    ode::rk4(&f, &y0, 0.0, s1, steps),
                )
            })
            .collect();
        let mut all: Vec<String> = xs.clone();
        all.extend(xs.iter().map(|x| format!("{}'", x)));
        all.push("s".into());
        let map = match args.get(4) {
            Some(mp) => flat(self.eval_hidden(mp, &all)?),
            None if n == 2 || n == 3 => xs.iter().map(|x| Expr::sym(x)).collect(),
            None => {
                return Err(format!(
                    "geodesic: for a {}D metric, give a map to 2 or 3 plot coordinates, e.g. [r*cos(phi) r*sin(phi)]",
                    n
                ));
            }
        };
        let map: Vec<Expr> = map.iter().map(|e| self.values(e, &all)).collect();
        self.figure(trajs, &all, map, true)
    }
}

/// a path drawn thin, and a point moving along it
fn moving_point(path: Vec<(f64, f64)>, name: String, frames: Vec<(String, (f64, f64))>) -> Figure {
    let first = frames.first().map(|f| f.1).unwrap_or((0.0, 0.0));
    let mut fig = Figure::new(
        vec![
            Series {
                label: "path".into(),
                points: path,
                thin: true,
                ..Default::default()
            },
            Series {
                label: name,
                points: vec![first],
                markers: true,
                ..Default::default()
            },
        ],
        "x",
        "y",
        true,
    );
    fig.frames = frames
        .into_iter()
        .map(|(label, q)| plot::Frame {
            label,
            series: vec![(1, vec![q])],
        })
        .collect();
    fig
}

impl Session {
    /// What a Cotton tensor says: the convention, and in 3 dimensions conformal flatness
    fn cotton_notes(&mut self, c: &geometry::Components, n: usize) {
        let zero = c.values.iter().all(|v| v.is_zero());
        if self.teaching() {
            self.note(
                "The Cotton tensor is built from the Schouten tensor P_ab = (R_ab - R g_ab / (2(n-1))) / (n-2): \
                 C_abc = ∇_c P_ab - ∇_b P_ac, the covariant derivative of P antisymmetrized in its last two indices, \
                 so C_abc = -C_acb, and its cyclic sum and its trace vanish.",
            );
            self.note(
                "In 3 dimensions the Weyl tensor is always zero, and the Cotton tensor takes its place: \
                 a 3-dimensional metric is conformally flat (a function times a flat metric) exactly when its Cotton tensor is zero. \
                 In 4 or more dimensions the test is the Weyl tensor, and a zero Weyl tensor makes the Cotton tensor zero as well.",
            );
        }
        let line = match (n, zero) {
            (3, true) => {
                "The Cotton tensor is zero, so this 3-dimensional metric is conformally flat."
            }
            (3, false) => {
                "The Cotton tensor is not zero, so this 3-dimensional metric is not conformally flat."
            }
            (_, true) => "The Cotton tensor is zero (C_abc = ∇_c P_ab - ∇_b P_ac).",
            _ => "C_abc = ∇_c P_ab - ∇_b P_ac, with P the Schouten tensor.",
        };
        self.note(line);
    }
}
