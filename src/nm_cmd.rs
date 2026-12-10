//! Numerical methods on data and constrained optimization: interp, spline,
//! polyfit, trapz, and minimize / maximize with constraints.

use crate::build::*;
use crate::calc::{deriv, evalf, simplify, subst};
use crate::commands::names;
use crate::eval::{R, Session};
use crate::expr::Expr;
use crate::interp::{self, Ends, Piece};
use crate::num::Number;
use crate::numeric;
use crate::optim::{self, Lin, Lp, Nlp, Qp, Smooth};
use crate::parser::{Node, Op};
use crate::print::show;
use num_rational::BigRational;

fn flat(e: Expr) -> Vec<Expr> {
    match e {
        Expr::Matrix(m) => m.into_iter().flatten().collect(),
        v => vec![v],
    }
}

fn row(v: Vec<Expr>) -> Expr {
    Expr::Matrix(vec![v])
}

/// a number of the data, or an error naming the command
fn number_of(e: &Expr, f: &str) -> R<Number> {
    match e {
        Expr::Num(n) => Ok(n.clone()),
        other => match evalf(other) {
            Expr::Num(n) if n.to_f64().is_finite() => Ok(n),
            _ => Err(format!("{}: needs numbers, got {}", f, show(other))),
        },
    }
}

fn numbers_of(e: Expr, f: &str) -> R<Vec<Number>> {
    flat(e).iter().map(|v| number_of(v, f)).collect()
}

/// a float as the exact rational with the same binary value
fn exact(n: &Number) -> Number {
    if n.is_exact() {
        return n.clone();
    }
    match n {
        Number::Dec(r, _) => Number::from_big((**r).clone()),
        _ => Number::from_big(BigRational::from_float(n.to_f64()).unwrap_or_default()),
    }
}

/// How the answers of an exact computation are shown
#[derive(Clone, Copy, Default)]
struct Style {
    float: bool,
}

impl Style {
    fn of(data: &[&[Number]]) -> Style {
        let mut st = Style::default();
        data.iter().for_each(|d| d.iter().for_each(|n| st.see(n)));
        st
    }
    fn num(&self, n: &Number) -> Number {
        match self.show(n) {
            Expr::Num(m) => m,
            _ => unreachable!(),
        }
    }
    fn see(&mut self, n: &Number) {
        if !n.is_exact() {
            self.float = true;
        }
    }
    fn show(&self, n: &Number) -> Expr {
        if self.float {
            Expr::float(n.to_f64())
        } else {
            Expr::Num(n.clone())
        }
    }
}

/// x − x0 expanded powers: the piece as a polynomial in x
fn piece_expr(p: &Piece, x: &str, st: Style) -> Expr {
    let u = sub(Expr::sym(x), st.show(&p.x0));
    let mut terms = vec![];
    for (k, c) in p.c.iter().enumerate() {
        if !c.is_zero() {
            terms.push(mul2(st.show(c), pow(u.clone(), Expr::int(k as i128))));
        }
    }
    simplify(&add(terms))
}

/// a relation of a constraint list, as g <= 0 or g == 0
struct Rel {
    g: Expr,
    eq: bool,
    text: String,
}

fn relation_nodes(n: &Node) -> Option<Vec<&Node>> {
    let is_rel = |n: &Node| {
        matches!(
            n,
            Node::Bin(Op::Le | Op::Ge | Op::Eq | Op::Lt | Op::Gt, _, _)
        )
    };
    match n {
        Node::Matrix(rows) => {
            let v: Vec<&Node> = rows.iter().flatten().collect();
            (!v.is_empty() && v.iter().all(|x| is_rel(x))).then_some(v)
        }
        Node::List(v) => (!v.is_empty() && v.iter().all(is_rel)).then(|| v.iter().collect()),
        other if is_rel(other) => Some(vec![other]),
        _ => None,
    }
}

/// the relations held by a value: a relation, or a vector or list of them, as
/// (operator, left, right); entries that are already true (1) are left out
pub(crate) fn value_relations(v: &Expr) -> Option<Vec<(String, Expr, Expr)>> {
    let items: Vec<&Expr> = match v {
        Expr::Matrix(m) => m.iter().flatten().collect(),
        other => vec![other],
    };
    let mut out = vec![];
    let mut any = false;
    for e in items {
        match e {
            Expr::Apply(op, ab)
                if ab.len() == 2 && matches!(op.as_str(), "<=" | ">=" | "==" | "<" | ">") =>
            {
                out.push((op.clone(), ab[0].clone(), ab[1].clone()));
                any = true;
            }
            Expr::Matrix(_) => out.extend(value_relations(e)?),
            Expr::Bool(true) => {}
            Expr::Num(n) if n.is_one() => {}
            _ => return None,
        }
    }
    (any || !out.is_empty()).then_some(out)
}

/// constraint texts for a note, with the entries of one vector relation listed together:
/// "x >= 0 (entries 2, 3, 5)" instead of one item per entry
fn group_entries<S: AsRef<str>>(texts: &[S]) -> String {
    let mut out: Vec<(String, Vec<String>)> = vec![];
    for t in texts {
        let t = t.as_ref();
        match t.rsplit_once(" (entry ") {
            Some((base, k)) if k.ends_with(')') => {
                let k = k.trim_end_matches(')').to_string();
                match out.iter_mut().find(|(b, ks)| b == base && !ks.is_empty()) {
                    Some((_, ks)) => ks.push(k),
                    None => out.push((base.to_string(), vec![k])),
                }
            }
            _ => out.push((t.to_string(), vec![])),
        }
    }
    out.into_iter()
        .map(|(b, ks)| match ks.len() {
            0 => b,
            1 => format!("{} (entry {})", b, ks[0]),
            _ => format!("{} (entries {})", b, ks.join(", ")),
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// whether the argument is a list of constraints such as [x + y <= 4, x >= 0]
pub(crate) fn is_constraints(n: &Node) -> bool {
    relation_nodes(n).is_some()
}

/// coefficients of e as a polynomial of degree <= 2 in the variables:
/// (constant, gradient at 0, Hessian), or None when e is not one
fn quadratic(e: &Expr, vs: &[String]) -> Option<(Number, Vec<Number>, Vec<Vec<Number>>)> {
    let zero: Vec<(String, Expr)> = vs.iter().map(|v| (v.clone(), Expr::zero())).collect();
    let at0 = |e: &Expr| -> Option<Number> {
        let mut r = e.clone();
        for (v, z) in &zero {
            r = subst(&r, v, z);
        }
        match simplify(&r) {
            Expr::Num(n) => Some(n),
            _ => None,
        }
    };
    let k = at0(e)?;
    let mut g = vec![];
    let mut h = vec![];
    for x in vs {
        let d = deriv(e, x);
        g.push(at0(&d)?);
        let mut hr = vec![];
        for y in vs {
            match simplify(&deriv(&d, y)) {
                Expr::Num(n) => hr.push(n),
                _ => return None,
            }
        }
        h.push(hr);
    }
    // e must equal its quadratic model exactly
    let mut model = vec![Expr::Num(k.clone())];
    for (i, x) in vs.iter().enumerate() {
        model.push(mul2(Expr::Num(g[i].clone()), Expr::sym(x)));
        for (j, y) in vs.iter().enumerate() {
            model.push(mul(vec![
                rat(1, 2),
                Expr::Num(h[i][j].clone()),
                Expr::sym(x),
                Expr::sym(y),
            ]));
        }
    }
    if !crate::cas::is_zero(&simplify(&sub(e.clone(), add(model)))) {
        return None;
    }
    Some((k, g, h))
}

impl Session {
    pub(crate) fn nm_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        let r = match f {
            "interp" => self.interp_cmd(args),
            "spline" => self.spline_cmd(args),
            "polyfit" => self.polyfit_cmd(args),
            "trapz" => self.trapz_cmd(args),
            _ => return None,
        };
        Some(r)
    }

    /// a method name given as text, typed ("spline") or held in a variable (kind = "spline")
    fn method_arg(&mut self, n: &Node) -> Option<String> {
        match n {
            Node::Str(s) => Some(s.clone()),
            Node::Ident(_) => match self.eval(n) {
                Ok(Expr::Str(s)) => Some(s),
                _ => None,
            },
            _ => None,
        }
    }

    fn xy(&mut self, a: &Node, b: &Node, f: &str) -> R<(Vec<Number>, Vec<Number>)> {
        let xs = self.eval(a)?;
        let ys = self.eval(b)?;
        let (xs, ys) = (numbers_of(xs, f)?, numbers_of(ys, f)?);
        interp::sorted(&xs, &ys, f)
    }

    /// evaluate the pieces (or nearest values) at every entry of t, keeping its shape
    fn at_points(
        &mut self,
        t: &Node,
        f: &str,
        x: &[Number],
        st: Style,
        value: &dyn Fn(&Number) -> Option<Number>,
    ) -> R<Expr> {
        let tv = self.eval(t)?;
        let one = |e: &Expr| -> R<Expr> {
            let n = number_of(e, f).map_err(|_| {
                format!("{}: the points must be numbers, got {}; spline(xs, ys) gives the pieces as polynomials", f, show(e))
            })?;
            let v = value(&n).ok_or_else(|| {
                format!(
                    "{}: {} is outside the data, which run from {} to {}",
                    f,
                    show(e),
                    x[0],
                    x[x.len() - 1]
                )
            })?;
            let mut st = st;
            st.see(&n);
            Ok(st.show(&v))
        };
        match tv {
            Expr::Matrix(m) => Ok(Expr::Matrix(
                m.iter()
                    .map(|r| r.iter().map(&one).collect::<R<Vec<_>>>())
                    .collect::<R<Vec<_>>>()?,
            )),
            other => one(&other),
        }
    }

    /// interp(xs, ys, t) or interp(xs, ys, t, "linear" | "nearest" | "spline" | "monotone")
    fn interp_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: interp(xs, ys, t) or interp(xs, ys, t, method) with method \"linear\", \"nearest\", \"spline\" or \"monotone\"";
        let (a, b, t, method) = match args {
            [a, b, t] => (a, b, t, "linear".to_string()),
            [a, b, t, m] => match self.method_arg(m) {
                Some(m) => (a, b, t, m),
                None => return Err(usage.into()),
            },
            _ => return Err(usage.into()),
        };
        let (x, y) = self.xy(a, b, "interp")?;
        if x.len() < 2 {
            return Err("interp: needs at least 2 points".into());
        }
        let pieces = match method.as_str() {
            "linear" => interp::linear(&x, &y),
            "spline" => interp::cubic(&x, &y, Ends::Natural),
            "monotone" => interp::monotone(&x, &y),
            "nearest" => {
                let r = self.at_points(t, "interp", &x, Style::of(&[&x, &y]), &|v| {
                    interp::nearest(&x, &y, v)
                })?;
                self.note("Nearest-neighbour interpolation: each point takes the y value of the closest data x (the right one when two are equally close).");
                return Ok(r);
            }
            _ => return Err(usage.into()),
        };
        let r = self.at_points(t, "interp", &x, Style::of(&[&x, &y]), &|v| {
            interp::locate(&pieces, v).map(|p| p.at(v))
        })?;
        self.note(match method.as_str() {
            "linear" => "Linear interpolation: between neighbouring data points the value runs along the straight line joining them.",
            "spline" => "Natural cubic spline: one cubic between each pair of neighbouring points, joined so that value, slope and curvature match, with curvature 0 at both ends. spline(xs, ys) shows the pieces.",
            _ => "Shape-preserving cubic: slopes at the data points are chosen so the curve never overshoots the data and rises (falls) wherever the data rise (fall). spline(xs, ys, \"monotone\") shows the pieces.",
        });
        Ok(r)
    }

    /// spline(xs, ys), spline(xs, ys, x), spline(xs, ys, t), and a last "natural" | "notaknot" | "monotone"
    fn spline_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: spline(xs, ys) for the pieces in x, spline(xs, ys, t) for values at t, spline(xs, ys, var) for pieces in var; a last \"natural\" (default), \"notaknot\" or \"monotone\" picks the kind";
        let mut args = args.to_vec();
        let mut kind = "natural".to_string();
        if let Some(s) = args.last().and_then(|n| self.method_arg(n)) {
            kind = s;
            args.pop();
        }
        if !["natural", "notaknot", "monotone"].contains(&kind.as_str()) {
            return Err(usage.into());
        }
        let (a, b, t) = match args.as_slice() {
            [a, b] => (a, b, None),
            [a, b, t] => (a, b, Some(t)),
            _ => return Err(usage.into()),
        };
        let (x, y) = self.xy(a, b, "spline")?;
        if x.len() < 2 {
            return Err("spline: needs at least 2 points".into());
        }
        let pieces = match kind.as_str() {
            "natural" => interp::cubic(&x, &y, Ends::Natural),
            "notaknot" => interp::cubic(&x, &y, Ends::NotAKnot),
            _ => interp::monotone(&x, &y),
        };
        self.note(match kind.as_str() {
            "natural" => "Natural cubic spline: one cubic between each pair of neighbouring points, joined so that value, slope and curvature (second derivative) match at every inner point, with curvature 0 at both ends.",
            "notaknot" => "Not-a-knot cubic spline: value, slope and curvature match at every inner point, and the third derivative also matches at the second and second-to-last points, so the first two and last two pieces are one cubic each. Data from a cubic are reproduced exactly.",
            _ => "Shape-preserving cubic: slopes at the data points are weighted harmonic means of the neighbouring secant slopes (0 at a peak or dip of the data), so the curve never overshoots and is monotone wherever the data are.",
        });
        let var = match t {
            None => Some("x".to_string()),
            Some(Node::Ident(s)) => match self.eval(&Node::Ident(s.clone()))? {
                Expr::Sym(v) => Some(v),
                _ => None,
            },
            Some(_) => None,
        };
        if let Some(v) = var {
            let rows: Vec<Vec<Expr>> = pieces
                .iter()
                .map(|p| {
                    let st = Style::of(&[&x, &y]);
                    vec![st.show(&p.x0), st.show(&p.x1), piece_expr(p, &v, st)]
                })
                .collect();
            return Ok(Expr::Matrix(rows));
        }
        self.at_points(t.unwrap(), "spline", &x, Style::of(&[&x, &y]), &|v| {
            interp::locate(&pieces, v).map(|p| p.at(v))
        })
    }

    /// polyfit(xs, ys, n) or polyfit(xs, ys, n, x)
    fn polyfit_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: polyfit(xs, ys, n) for the least-squares polynomial of degree n in x, or polyfit(xs, ys, n, var)";
        let (a, b, d, var) = match args {
            [a, b, d] => (a, b, d, "x".to_string()),
            [a, b, d, v] => (a, b, d, crate::commands::ident(v, "polyfit: the variable")?),
            _ => return Err(usage.into()),
        };
        let (x, y) = self.xy(a, b, "polyfit")?;
        let dv = self.eval(d)?;
        let deg = dv
            .num()
            .and_then(|n| n.as_int())
            .filter(|k| (0..=50).contains(k))
            .ok_or("polyfit: the degree must be a whole number from 0 to 50")?
            as usize;
        if deg + 1 > x.len() {
            return Err(format!(
                "polyfit: a polynomial of degree {} needs at least {} points, got {}",
                deg,
                deg + 1,
                x.len()
            ));
        }
        let st = Style::of(&[&x, &y]);
        let c: Vec<Number> = interp::polyfit(&x, &y, deg)
            .ok_or("polyfit: the data do not determine the polynomial")?
            .iter()
            .map(|v| st.num(v))
            .collect();
        let p = simplify(&add(c
            .iter()
            .enumerate()
            .map(|(k, ck)| {
                mul2(
                    Expr::Num(ck.clone()),
                    pow(Expr::sym(&var), Expr::int(k as i128)),
                )
            })
            .collect()));
        // residuals
        let fitted: Vec<Number> = x
            .iter()
            .map(|xi| {
                c.iter()
                    .rev()
                    .fold(Number::zero(), |s, ck| s.mul(xi).add(ck))
            })
            .collect();
        let rss = y.iter().zip(&fitted).fold(Number::zero(), |s, (a, b)| {
            let r = a.sub(b);
            s.add(&r.mul(&r))
        });
        let mean = y
            .iter()
            .fold(Number::zero(), |s, v| s.add(v))
            .div(Number::int(y.len() as i128))
            .unwrap();
        let tss = y.iter().fold(Number::zero(), |s, v| {
            let r = v.sub(&mean);
            s.add(&r.mul(&r))
        });
        if deg + 1 == x.len() {
            self.note(format!(
                "With {} points and degree {}, the least-squares polynomial passes through every point: it is the interpolating polynomial.",
                x.len(), deg
            ));
        } else {
            let r2 = if tss.is_zero() {
                Number::one()
            } else {
                Number::one().sub(&rss.div(&tss).unwrap())
            };
            self.note(format!(
                "Least-squares polynomial of degree {}: of all such polynomials it has the smallest sum of squared vertical distances to the {} points, here {}. r² = {}: the fraction of the variance of y it explains.",
                deg, x.len(), show(&st.show(&rss)), show(&st.show(&r2))
            ));
        }
        Ok(p)
    }

    /// trapz(ys) with spacing 1, or trapz(xs, ys)
    fn trapz_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let (x, y) = match args {
            [b] => {
                let ys = numbers_of(self.eval(b)?, "trapz")?;
                ((0..ys.len()).map(|k| Number::int(k as i128)).collect(), ys)
            }
            [a, b] => {
                let xs = numbers_of(self.eval(a)?, "trapz")?;
                let ys = numbers_of(self.eval(b)?, "trapz")?;
                if xs.len() != ys.len() {
                    return Err(format!(
                        "trapz: xs and ys need the same length ({} and {})",
                        xs.len(),
                        ys.len()
                    ));
                }
                (xs, ys)
            }
            _ => return Err("usage: trapz(ys) with spacing 1, or trapz(xs, ys)".into()),
        };
        if x.len() < 2 {
            return Err("trapz: needs at least 2 points".into());
        }
        self.note("Trapezoid rule: the area under the straight lines joining the data points, Σ (x_{k+1} − x_k)(y_k + y_{k+1})/2.");
        Ok(Style::of(&[&x, &y]).show(&interp::trapz(&x, &y)))
    }

    fn relations(&mut self, n: &Node, vs: &[String], out: &mut Vec<Rel>) -> R<()> {
        let Node::Bin(op, l, r) = n else {
            return Err(
                "constraints must be relations such as x + y <= 4, x >= 0 or x == 2*y".into(),
            );
        };
        // a chain such as 0 <= x <= 1
        let left = match &**l {
            Node::Bin(Op::Le | Op::Ge | Op::Eq | Op::Lt | Op::Gt, _, mid) => {
                self.relations(l, vs, out)?;
                &**mid
            }
            other => other,
        };
        let a = self.eval_hidden(left, vs)?;
        let b = self.eval_hidden(r, vs)?;
        let text = format!(
            "{} {} {}",
            crate::parser::source(left),
            match op {
                Op::Le => "<=",
                Op::Ge => ">=",
                _ => "==",
            },
            crate::parser::source(r)
        );
        let eq = match op {
            Op::Le | Op::Ge => false,
            Op::Eq => true,
            _ => return Err("use <= or >= in constraints: with a strict inequality the minimum need not be attained".into()),
        };
        // a vector or matrix relation such as A*x <= b or x >= 0 holds entry by entry:
        // one constraint per entry, a scalar side compared with every entry
        let shape = |e: &Expr| match e {
            Expr::Matrix(m) => Some((m.len(), m.first().map_or(0, |r| r.len()))),
            _ => None,
        };
        let (sa, sb) = (shape(&a), shape(&b));
        if !(a.is_scalar() || sa.is_some()) || !(b.is_scalar() || sb.is_some()) {
            return Err(format!("the constraint {} must compare expressions", text));
        }
        let (pa, pb): (Vec<Expr>, Vec<Expr>) = match (sa, sb) {
            (None, None) => (vec![a], vec![b]),
            (Some(_), None) => {
                let v = flat(a);
                let k = v.len();
                (v, vec![b; k])
            }
            (None, Some(_)) => {
                let v = flat(b);
                let k = v.len();
                (vec![a; k], v)
            }
            (Some(x), Some(y)) => {
                let (va, vb) = (flat(a), flat(b));
                if va.len() != vb.len() || (x != y && x != (y.1, y.0)) {
                    return Err(format!(
                        "the constraint {} compares a {}×{} matrix with a {}×{} one",
                        text, x.0, x.1, y.0, y.1
                    ));
                }
                (va, vb)
            }
        };
        let many = pa.len() > 1;
        for (k, (a, b)) in pa.into_iter().zip(pb).enumerate() {
            let g = match op {
                Op::Ge => sub(b, a),
                _ => sub(a, b),
            };
            let text = if many {
                format!("{} (entry {})", text, k + 1)
            } else {
                text.clone()
            };
            out.push(Rel {
                g: simplify(&g),
                eq,
                text,
            });
        }
        Ok(())
    }

    /// the variables of minimize: names such as [x y], or a name that holds a row or
    /// column of names (x = [x1 x2 x3]), so that many variables can be written once
    /// whether a minimize argument that is not written as relations holds them (a name
    /// such as cons = [x + y <= 4, x >= 0]); a start point of numbers does not
    pub(crate) fn holds_constraints(&mut self, n: &Node) -> bool {
        if !matches!(n, Node::Ident(_) | Node::Matrix(_) | Node::List(_)) {
            return false;
        }
        match self.eval(n) {
            Ok(v) => value_relations(&v).is_some_and(|r| !r.is_empty()),
            Err(_) => false,
        }
    }

    /// the shape of variables kept in a name as a matrix of names, with at least two rows and columns
    pub(crate) fn var_shape(&self, n: &Node) -> Option<(usize, usize)> {
        if let Node::Ident(k) = n {
            if let Some(Expr::Matrix(m)) = self.vars.get(k) {
                let (r, c) = (m.len(), m.first().map_or(0, |r| r.len()));
                if r > 1 && c > 1 && m.iter().flatten().all(|e| matches!(e, Expr::Sym(_))) {
                    return Some((r, c));
                }
            }
        }
        None
    }

    pub(crate) fn var_names(&mut self, n: &Node, what: &str) -> R<Vec<String>> {
        // a name holding a vector or matrix of names stands for those names
        let held = |s: &Session, k: &str| -> Option<Vec<String>> {
            if let Some(Expr::Matrix(m)) = s.vars.get(k) {
                let v: Vec<&Expr> = m.iter().flatten().collect();
                if !v.is_empty() && v.iter().all(|e| matches!(e, Expr::Sym(_))) {
                    return Some(
                        v.iter()
                            .map(|e| {
                                if let Expr::Sym(s) = e {
                                    s.clone()
                                } else {
                                    unreachable!()
                                }
                            })
                            .collect(),
                    );
                }
            }
            None
        };
        match n {
            Node::Ident(k) => {
                if let Some(v) = held(self, k) {
                    return Ok(v);
                }
            }
            // [u v] with u and v such names: all of them, in order
            Node::Matrix(rows) => {
                let items: Vec<&Node> = rows.iter().flatten().collect();
                if items
                    .iter()
                    .any(|x| matches!(x, Node::Ident(k) if held(self, k).is_some()))
                {
                    let mut out = vec![];
                    for x in items {
                        match x {
                            Node::Ident(k) => {
                                out.extend(held(self, k).unwrap_or_else(|| vec![k.clone()]))
                            }
                            other => out.push(crate::commands::ident(other, what)?),
                        }
                    }
                    return Ok(out);
                }
            }
            _ => {}
        }
        names(n, what)
    }

    /// minimize(f, vars, constraints) and minimize(f, vars, constraints, start)
    pub(crate) fn constrained(&mut self, max: bool, args: &[Node]) -> R<Expr> {
        let cmd = if max { "maximize" } else { "minimize" };
        let word = if max { "maximum" } else { "minimum" };
        let (fnode, vnode, cnode, start) = match args {
            [f, v, c] => (f, v, c, None),
            [f, v, c, s] => (f, v, c, Some(s)),
            _ => {
                return Err(format!(
                    "usage: {}(f, [x y], [constraints]) or {}(f, [x y], [constraints], [x0 y0])",
                    cmd, cmd
                ));
            }
        };
        let vs = self.var_names(vnode, &format!("{}: the variables", cmd))?;
        let fx = self.eval_hidden(fnode, &vs)?;
        if !fx.is_scalar() {
            return Err(format!("{}: f must be an expression", cmd));
        }
        let target = simplify(&if max { neg(fx.clone()) } else { fx.clone() });
        let mut rels = vec![];
        match relation_nodes(cnode) {
            Some(ns) => {
                for n in ns {
                    self.relations(n, &vs, &mut rels)?;
                }
            }
            None => {
                // a name or expression holding relations: cons = [x + y <= 4, x >= 0]
                let v = self.eval(cnode)?;
                let rs = value_relations(&v).ok_or_else(|| {
                    format!(
                        "{}: the constraints must be relations such as x + y <= 4",
                        cmd
                    )
                })?;
                for (op, a, b) in rs {
                    let text = format!(
                        "{} {} {}",
                        crate::print::show(&a),
                        op,
                        crate::print::show(&b)
                    );
                    let (g, eq) = match op.as_str() {
                        "<=" => (sub(a, b), false),
                        ">=" => (sub(b, a), false),
                        "==" => (sub(a, b), true),
                        _ => return Err("use <= or >= in constraints: with a strict inequality the minimum need not be attained".into()),
                    };
                    rels.push(Rel {
                        g: simplify(&g),
                        eq,
                        text,
                    });
                }
            }
        }
        let start = match start {
            Some(s) => {
                let v = self.numbers(s, &format!("{}: the starting point", cmd))?;
                if v.len() != vs.len() {
                    return Err(format!(
                        "{}: the starting point needs one number per variable",
                        cmd
                    ));
                }
                Some(v)
            }
            None => None,
        };
        let n = vs.len();
        // exact path: linear constraints and a linear or quadratic objective
        let fq = quadratic(&target, &vs);
        let lins: Option<Vec<(Number, Vec<Number>)>> = rels
            .iter()
            .map(|r| {
                quadratic(&r.g, &vs)
                    .filter(|(_, _, h)| h.iter().flatten().all(|v| v.is_zero()))
                    .map(|(k, g, _)| (k, g))
            })
            .collect();
        if let (Some((_, c, h)), Some(lins)) = (fq, lins) {
            let mut style = Style::default();
            for v in c.iter().chain(h.iter().flatten()) {
                style.see(v);
            }
            for (k, g) in &lins {
                style.see(k);
                g.iter().for_each(|v| style.see(v));
            }
            let cons: Vec<Lin> = lins
                .iter()
                .zip(&rels)
                .map(|((k, g), r)| Lin {
                    a: g.iter().map(exact).collect(),
                    b: exact(&k.neg()),
                    eq: r.eq,
                })
                .collect();
            let c: Vec<Number> = c.iter().map(exact).collect();
            let h: Vec<Vec<Number>> = h.iter().map(|r| r.iter().map(exact).collect()).collect();
            let linear = h.iter().flatten().all(|v| v.is_zero());
            let point = |x: &[Number]| -> Vec<Expr> { x.iter().map(|v| style.show(v)).collect() };
            let value_at = |s: &mut Session, p: &[Expr]| -> Expr {
                let mut e = fx.clone();
                for (v, pv) in vs.iter().zip(p) {
                    e = subst(&e, v, pv);
                }
                let _ = s;
                simplify(&e)
            };
            let active_text = |x: &[Number]| -> String {
                let act: Vec<&str> = cons
                    .iter()
                    .zip(&rels)
                    .filter(|(k, _)| {
                        !k.eq
                            && k.a
                                .iter()
                                .zip(x)
                                .fold(Number::zero(), |s, (a, b)| s.add(&a.mul(b)))
                                .sub(&k.b)
                                .is_zero()
                    })
                    .map(|(_, r)| r.text.as_str())
                    .collect();
                if act.is_empty() {
                    "none of the inequalities is tight there".into()
                } else {
                    format!("tight constraints there: {}", group_entries(&act))
                }
            };
            let assign = |p: &[Expr]| -> String {
                vs.iter()
                    .zip(p)
                    .map(|(v, e)| format!("{} = {}", v, show(e)))
                    .collect::<Vec<_>>()
                    .join(", ")
            };
            let result = |p: Vec<Expr>| if p.len() == 1 { p[0].clone() } else { row(p) };
            if linear {
                return match optim::lp(&c, &cons) {
                    Lp::Optimal(x, _, tie) => {
                        let p = point(&x);
                        let v = value_at(self, &p);
                        self.note(format!(
                            "Linear program, solved exactly by the simplex method (moving from corner to corner of the region while f improves): the {} is f = {} at {}; {}.{}",
                            word, show(&v), assign(&p), active_text(&x),
                            if tie { format!(" Other points of the region may give the same {}.", word) } else { String::new() }
                        ));
                        Ok(result(p))
                    }
                    Lp::Infeasible => {
                        self.note("No point satisfies all the constraints, so there is nothing to optimize; [] means no solution.");
                        Ok(Expr::Matrix(vec![]))
                    }
                    Lp::Unbounded => {
                        self.note(format!("f {} without bound on the region the constraints describe, so there is no {}; [] means no solution.", if max { "grows" } else { "decreases" }, word));
                        Ok(Expr::Matrix(vec![]))
                    }
                };
            }
            let (r, info) = optim::qp(&h, &c, &cons);
            match r {
                Qp::Optimal(x, _) => {
                    let p = point(&x);
                    let v = value_at(self, &p);
                    let how = if info.convex {
                        // maximize works on -f: f itself is concave
                        format!(
                            "f is {}, so the point that meets the optimality (KKT) conditions is the global {}",
                            if max { "concave" } else { "convex" },
                            word
                        )
                    } else if info.proven {
                        format!(
                            "f is not {}; the region is bounded, so Galileo compared every point that meets the optimality (KKT) conditions and took the best: the global {}",
                            if max { "concave" } else { "convex" },
                            word
                        )
                    } else {
                        format!(
                            "f is not {} and the region is unbounded: this is the best point that meets the optimality (KKT) conditions, a local {}; f may be {} far away",
                            if max { "concave" } else { "convex" },
                            word,
                            if max { "larger" } else { "smaller" }
                        )
                    };
                    self.note(format!(
                        "Quadratic program, solved exactly by checking the optimality (KKT) conditions on each set of tight constraints: the {} is f = {} at {}; {}. {}.",
                        word, show(&v), assign(&p), active_text(&x), how
                    ));
                    return Ok(result(p));
                }
                Qp::Infeasible => {
                    self.note("No point satisfies all the constraints, so there is nothing to optimize; [] means no solution.");
                    return Ok(Expr::Matrix(vec![]));
                }
                Qp::Unbounded | Qp::NoMinimum => {
                    self.note(format!("f {} without bound on the region the constraints describe, so there is no {}; [] means no solution.", if max { "grows" } else { "decreases" }, word));
                    return Ok(Expr::Matrix(vec![]));
                }
                Qp::TooLarge => {} // fall through to the numeric search
            }
        }
        // numeric path
        let nm: Vec<&str> = vs.iter().map(|s| s.as_str()).collect();
        let mut free = numeric::free(&target, &nm);
        for r in &rels {
            free.extend(numeric::free(&r.g, &nm));
        }
        free.sort();
        free.dedup();
        if !free.is_empty() {
            return Err(format!("{}: give values to {} first", cmd, free.join(", ")));
        }
        let smooth = |e: &Expr| {
            let d: Vec<Expr> = vs.iter().map(|x| simplify(&deriv(e, x))).collect();
            Smooth {
                f: numeric::compile(e, &nm),
                grad: d.iter().map(|g| numeric::compile(g, &nm)).collect(),
                hess: d
                    .iter()
                    .map(|g| {
                        vs.iter()
                            .map(|y| numeric::compile(&simplify(&deriv(g, y)), &nm))
                            .collect()
                    })
                    .collect(),
            }
        };
        let prob = Nlp {
            f: smooth(&target),
            ineq: rels
                .iter()
                .filter(|r| !r.eq)
                .map(|r| smooth(&r.g))
                .collect(),
            eq: rels.iter().filter(|r| r.eq).map(|r| smooth(&r.g)).collect(),
        };
        let given = start.clone();
        let starts: Vec<Vec<f64>> = match start {
            Some(s) => vec![s],
            None => vec![],
        };
        let spread = || -> Vec<Vec<f64>> {
            {
                // the origin, all ones, and a fixed spread of points in [-3, 3]^n
                let mut v = vec![vec![0.0; n], vec![1.0; n]];
                let mut seed: u64 = 0x9e37_79b9_7f4a_7c15;
                for _ in 0..10 {
                    v.push(
                        (0..n)
                            .map(|_| {
                                seed = seed
                                    .wrapping_mul(6364136223846793005)
                                    .wrapping_add(1442695040888963407);
                                ((seed >> 11) as f64 / (1u64 << 53) as f64) * 6.0 - 3.0
                            })
                            .collect(),
                    );
                }
                v
            }
        };
        let feasible = |r: &optim::NlpResult| {
            let sc = 1.0 + r.x.iter().map(|v| v.abs()).fold(0.0, f64::max);
            r.violation <= 1e-6 * sc && r.value.is_finite()
        };
        let search = |starts: &[Vec<f64>]| -> R<optim::NlpResult> {
            let mut best: Option<optim::NlpResult> = None;
            let mut last_err = String::new();
            for s0 in starts {
                match prob.solve(s0) {
                    Ok(r) => {
                        let better = match &best {
                            None => true,
                            Some(b) => {
                                let (ok, bok) = (feasible(&r), feasible(b));
                                (ok && !bok)
                                    || (ok == bok
                                        && if ok {
                                            r.value < b.value
                                        } else {
                                            r.violation < b.violation
                                        })
                            }
                        };
                        if better {
                            best = Some(r);
                        }
                    }
                    Err(e) => last_err = e,
                }
            }
            best.ok_or(last_err)
        };
        let mut from_spread = starts.is_empty();
        let mut res = if from_spread {
            search(&spread())
        } else {
            search(&starts)
        };
        if !from_spread && !res.as_ref().is_ok_and(feasible) {
            // the given start led nowhere: search from the spread of starts
            if let Ok(r) = search(&spread()) {
                if feasible(&r) {
                    res = Ok(r);
                    from_spread = true;
                }
            }
        }
        let res = res.map_err(|e| format!("{}: {}", cmd, e))?;
        let nstarts = spread().len();
        let value = if max { -res.value } else { res.value };
        let scale = 1.0 + res.x.iter().map(|v| v.abs()).fold(0.0, f64::max);
        if res.violation > 1e-6 * scale {
            self.note(format!(
                "The search could not satisfy the constraints (they are violated by {} at the end); the region may be empty, or the search needs a start inside it: {}(f, vars, constraints, [x0 y0]). [] means no solution.",
                crate::num::fmt_float(res.violation), cmd
            ));
            return Ok(Expr::Matrix(vec![]));
        }
        let tight: Vec<&str> = rels
            .iter()
            .filter(|r| {
                let v = numeric::run(&numeric::compile(&r.g, &nm), &res.x);
                r.eq || v.abs() <= 1e-7 * scale
            })
            .map(|r| r.text.as_str())
            .collect();
        let pe: Vec<Expr> = res.x.iter().map(|x| Expr::float(round10(*x))).collect();
        self.note(format!(
            "Numeric search (augmented Lagrangian: a downhill search on f plus growing penalties for breaking the constraints, with multiplier updates) from {}: a local {} f = {} at {}; {}.{} Another start can find another local {}.",
            match (&given, from_spread) {
                (Some(x0), false) => format!("[{}]", x0.iter().map(|v| crate::num::fmt_float(*v)).collect::<Vec<_>>().join(", ")),
                (Some(_), true) => format!("{} starting points (the given start did not reach a point that meets the constraints; the best result is shown)", nstarts),
                (None, _) => format!("{} starting points (the best result is shown)", nstarts),
            },
            word,
            crate::num::fmt_float(round10(value)),
            vs.iter().zip(&pe).map(|(v, e)| format!("{} = {}", v, show(e))).collect::<Vec<_>>().join(", "),
            if tight.is_empty() { "no constraint is tight there".to_string() } else { format!("tight constraints: {}", group_entries(&tight)) },
            if res.violation > 1e-12 * scale { format!(" The constraints hold to within {:.1e}.", res.violation) } else { String::new() },
            word
        ));
        Ok(if pe.len() == 1 {
            pe[0].clone()
        } else {
            row(pe)
        })
    }
}

/// 10 significant digits: a numeric search is not more accurate than that
fn round10(x: f64) -> f64 {
    if x == 0.0 || x.abs() < 1e-9 {
        0.0
    } else {
        let m = 10f64.powi(9 - x.abs().log10().floor() as i32);
        (x * m).round() / m
    }
}
