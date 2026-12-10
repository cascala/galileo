//! Tensors as values: a tensor carries its components, its metric and which of its
//! indices are up or down, so indices can be raised, lowered and contracted, tensors
//! added and multiplied, and covariant derivatives taken.
//!
//! Index slots count from 0, like the components t[a, b].

use crate::build::*;
use crate::calc::deriv;
use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::geometry::{Components, Metric, Symmetry, curvature};
use crate::parser::Node;
use crate::print::show;
use crate::ratfun::tidy;
use std::rc::Rc;

/// commands that only tensors answer to
const OWN: [&str; 8] = [
    "tensor",
    "raise",
    "lower",
    "contract",
    "outer",
    "covd",
    "symmetrize",
    "antisymmetrize",
];
/// commands that give a tensor, so their result can be told from the call alone
const GIVES_TENSOR: &[&str] = &[
    "tensor",
    "raise",
    "lower",
    "contract",
    "outer",
    "covd",
    "symmetrize",
    "antisymmetrize",
    "riemann",
    "riemannfirst",
    "riemannsecond",
    "riccitensor",
    "einsteintensor",
    "schoutentensor",
    "weyltensor",
    "cottontensor",
    "inverse",
];

pub(crate) fn wrap(c: Components) -> Expr {
    Expr::Obj(Rc::new(Obj::Components(c)))
}

pub fn as_tensor(e: &Expr) -> Option<&Components> {
    match e {
        Expr::Obj(o) => match o.as_ref() {
            Obj::Components(c) => Some(c),
            _ => None,
        },
        _ => None,
    }
}

pub(crate) fn address(ix: &[usize], n: usize) -> usize {
    ix.iter().fold(0, |acc, i| acc * n + i)
}

/// every index tuple of the given rank, in the order the components are stored
pub(crate) fn tuples(rank: usize, n: usize) -> Vec<Vec<usize>> {
    let mut out = vec![vec![]];
    for _ in 0..rank {
        out = out
            .into_iter()
            .flat_map(|ix: Vec<usize>| {
                (0..n).map(move |i| {
                    let mut v = ix.clone();
                    v.push(i);
                    v
                })
            })
            .collect();
    }
    out
}

impl Components {
    /// A tensor of the metric m with the given index positions
    pub fn tensor(m: &Metric, upper: Vec<bool>, values: Vec<Expr>) -> Components {
        Components {
            title: "Tensor".into(),
            symbol: "T".into(),
            latex_symbol: "T".into(),
            upper,
            coords: m.coords.clone(),
            values: values.iter().map(tidy).collect(),
            symmetry: Symmetry::None,
            metric: m.clone(),
            tensorial: true,
        }
    }

    fn dim(&self) -> usize {
        self.coords.len()
    }

    fn slot(&self, k: usize, what: &str) -> R<()> {
        if k < self.rank() {
            Ok(())
        } else {
            Err(format!(
                "{}: this tensor has index slots 0 to {}, not {}",
                what,
                self.rank().saturating_sub(1),
                k
            ))
        }
    }

    fn need_tensor(&self, what: &str) -> R<()> {
        if self.tensorial {
            Ok(())
        } else {
            Err(format!("{}: Christoffel symbols are not a tensor", what))
        }
    }

    /// The same tensor with slot k up (or down): contracted with g^ab (or g_ab)
    pub fn moved(&self, k: usize, up: bool) -> R<Components> {
        let what = if up { "raise" } else { "lower" };
        self.need_tensor(what)?;
        self.slot(k, what)?;
        if self.upper[k] == up {
            return Err(format!(
                "{}: index {} is already {}",
                what,
                k,
                if up { "up" } else { "down" }
            ));
        }
        let g = if up {
            self.metric.raised()?
        } else {
            self.metric.lower()?
        };
        let n = self.dim();
        let values = tuples(self.rank(), n)
            .iter()
            .map(|ix| {
                let mut ts = vec![];
                for b in 0..n {
                    if g[ix[k]][b].is_zero() {
                        continue;
                    }
                    let mut from = ix.clone();
                    from[k] = b;
                    ts.push(mul2(
                        g[ix[k]][b].clone(),
                        self.values[address(&from, n)].clone(),
                    ));
                }
                add(ts)
            })
            .collect();
        let mut upper = self.upper.clone();
        upper[k] = up;
        Ok(Components::tensor(&self.metric, upper, values))
    }

    /// The sum over an upper and a lower slot; a number (an expression) when no index is left
    pub fn contracted(&self, i: usize, j: usize) -> R<Expr> {
        self.need_tensor("contract")?;
        self.slot(i, "contract")?;
        self.slot(j, "contract")?;
        if i == j {
            return Err("contract: give two different index slots".into());
        }
        if self.upper[i] == self.upper[j] {
            let w = if self.upper[i] { "up" } else { "down" };
            return Err(format!(
                "contract: indices {} and {} are both {}; raise or lower one first, as in contract({}(t, {}), {}, {})",
                i,
                j,
                w,
                if self.upper[i] { "lower" } else { "raise" },
                j,
                i,
                j
            ));
        }
        let n = self.dim();
        let rest: Vec<usize> = (0..self.rank()).filter(|&k| k != i && k != j).collect();
        let values: Vec<Expr> = tuples(rest.len(), n)
            .iter()
            .map(|ix| {
                let mut full = vec![0; self.rank()];
                for (slot, v) in rest.iter().zip(ix) {
                    full[*slot] = *v;
                }
                add((0..n)
                    .map(|a| {
                        full[i] = a;
                        full[j] = a;
                        self.values[address(&full, n)].clone()
                    })
                    .collect())
            })
            .collect();
        if rest.is_empty() {
            return Ok(tidy(&values[0]));
        }
        let upper = rest.iter().map(|&k| self.upper[k]).collect();
        Ok(wrap(Components::tensor(&self.metric, upper, values)))
    }

    fn same_space(&self, o: &Components, what: &str) -> R<()> {
        self.need_tensor(what)?;
        o.need_tensor(what)?;
        if self.metric.coords != o.metric.coords || self.metric.g != o.metric.g {
            return Err(format!(
                "{}: the two tensors belong to different metrics",
                what
            ));
        }
        Ok(())
    }

    /// The tensor product, with the indices of self first
    pub fn outer(&self, o: &Components) -> R<Components> {
        self.same_space(o, "outer")?;
        let mut values = Vec::with_capacity(self.values.len() * o.values.len());
        for a in &self.values {
            for b in &o.values {
                values.push(mul2(a.clone(), b.clone()));
            }
        }
        let mut upper = self.upper.clone();
        upper.extend(&o.upper);
        Ok(Components::tensor(&self.metric, upper, values))
    }

    /// self + sign * o
    pub fn plus(&self, o: &Components, sign: i128) -> R<Components> {
        let what = if sign > 0 { "+" } else { "-" };
        self.same_space(o, what)?;
        if self.upper != o.upper {
            return Err(format!(
                "{}: the index positions differ (\"{}\" and \"{}\"); raise or lower to match",
                what,
                self.letters(),
                o.letters()
            ));
        }
        let values = self
            .values
            .iter()
            .zip(&o.values)
            .map(|(a, b)| add2(a.clone(), mul2(Expr::int(sign), b.clone())))
            .collect();
        Ok(Components::tensor(&self.metric, self.upper.clone(), values))
    }

    /// every component through f
    pub fn map(&self, f: impl Fn(&Expr) -> Expr) -> Components {
        let mut c = self.clone();
        c.values = self.values.iter().map(f).collect();
        c
    }

    /// The symmetric (sign 1) or antisymmetric (sign -1) part in slots i and j
    pub fn symmetrized(&self, i: usize, j: usize, sign: i128) -> R<Components> {
        let what = if sign > 0 {
            "symmetrize"
        } else {
            "antisymmetrize"
        };
        self.need_tensor(what)?;
        self.slot(i, what)?;
        self.slot(j, what)?;
        if i == j || self.upper[i] != self.upper[j] {
            return Err(format!(
                "{}: give two different slots that are both up or both down",
                what
            ));
        }
        let n = self.dim();
        let values = tuples(self.rank(), n)
            .iter()
            .map(|ix| {
                let mut sw = ix.clone();
                sw.swap(i, j);
                mul2(
                    rat(1, 2),
                    add2(
                        self.values[address(ix, n)].clone(),
                        mul2(Expr::int(sign), self.values[address(&sw, n)].clone()),
                    ),
                )
            })
            .collect();
        Ok(Components::tensor(&self.metric, self.upper.clone(), values))
    }

    /// The covariant derivative: one more lower index, in the last slot.
    /// (nabla_c T)^a.._b.. = d_c T + Gamma^a_cd T^d.._b.. - Gamma^d_cb T^a.._d..
    pub fn covd(&self) -> R<Components> {
        self.need_tensor("covd")?;
        let cv = curvature(&self.metric)?;
        let n = self.dim();
        let r = self.rank();
        let values = tuples(r + 1, n)
            .iter()
            .map(|full| {
                let (ix, c) = (&full[..r], full[r]);
                let mut ts = vec![deriv(&self.values[address(ix, n)], &self.coords[c])];
                for k in 0..r {
                    for d in 0..n {
                        let mut from = ix.to_vec();
                        from[k] = d;
                        let t = &self.values[address(&from, n)];
                        if t.is_zero() {
                            continue;
                        }
                        let (gamma, sign) = if self.upper[k] {
                            (cv.gamma(ix[k], c, d), 1)
                        } else {
                            (cv.gamma(d, c, ix[k]), -1)
                        };
                        if !gamma.is_zero() {
                            ts.push(mul(vec![Expr::int(sign), gamma.clone(), t.clone()]));
                        }
                    }
                }
                add(ts)
            })
            .collect();
        let mut upper = self.upper.clone();
        upper.push(false);
        Ok(Components::tensor(&self.metric, upper, values))
    }
}

/// The metric itself as a tensor with two lower indices
pub fn metric_tensor(m: &Metric) -> R<Components> {
    let mut c = Components::tensor(
        m,
        vec![false, false],
        m.lower()?.into_iter().flatten().collect(),
    );
    c.symmetry = Symmetry::Pair;
    c.title = "Metric tensor".into();
    c.symbol = "g".into();
    c.latex_symbol = "g".into();
    Ok(c)
}

/// The gradient of a function as a vector: g^ab d_b f
pub fn gradient(f: &Expr, m: &Metric) -> R<Components> {
    let d: Vec<Expr> = m.coords.iter().map(|x| deriv(f, x)).collect();
    Components::tensor(m, vec![false], d).moved(0, true)
}

/// The components of a tensor of the given rank from a Galileo value: a row for one
/// index, a matrix for two, a list of matrices for three, and so on
fn components(e: &Expr, rank: usize, n: usize) -> R<Vec<Expr>> {
    let bad = || -> String {
        match rank {
            1 => format!("tensor: one index takes a row of {} components", n),
            2 => format!("tensor: two indices take a {}x{} matrix", n, n),
            _ => format!(
                "tensor: {} indices take a list of {} items, each the value for one index fewer",
                rank, n
            ),
        }
    };
    match (rank, e) {
        (1, Expr::Matrix(m)) => {
            let flat: Vec<Expr> = m.iter().flatten().cloned().collect();
            if flat.len() == n && (m.len() == 1 || m.iter().all(|r| r.len() == 1)) {
                Ok(flat)
            } else {
                Err(bad())
            }
        }
        (2, Expr::Matrix(m)) if m.len() == n && m.iter().all(|r| r.len() == n) => {
            Ok(m.iter().flatten().cloned().collect())
        }
        (r, other) if r >= 1 => {
            let items = crate::lang::as_list(other).ok_or_else(bad)?;
            if items.len() != n || r == 1 && items.iter().any(|x| !x.is_scalar()) {
                return Err(bad());
            }
            if r == 1 {
                return Ok(items.to_vec());
            }
            let mut out = vec![];
            for it in items.iter() {
                out.extend(components(it, r - 1, n)?);
            }
            Ok(out)
        }
        _ => Err(bad()),
    }
}

/// tensor + tensor, tensor - tensor, number * tensor, tensor / number
pub fn arith(op: crate::parser::Op, a: &Expr, b: &Expr) -> R<Expr> {
    use crate::parser::Op;
    let scalar = |x: &Expr| x.is_scalar() && !crate::units::has_units(x);
    match (op, as_tensor(a), as_tensor(b)) {
        (Op::Add, Some(x), Some(y)) => Ok(wrap(x.plus(y, 1)?)),
        (Op::Sub, Some(x), Some(y)) => Ok(wrap(x.plus(y, -1)?)),
        (Op::Mul, Some(_), Some(_)) => {
            Err("tensors multiply with outer(t, u); contract(t, i, j) then sums over two indices".into())
        }
        (Op::Mul, Some(x), None) if scalar(b) => {
            x.need_tensor("*")?;
            Ok(wrap(x.map(|v| tidy(&mul2(b.clone(), v.clone())))))
        }
        (Op::Mul, None, Some(y)) if scalar(a) => {
            y.need_tensor("*")?;
            Ok(wrap(y.map(|v| tidy(&mul2(a.clone(), v.clone())))))
        }
        (Op::Div, Some(x), None) if scalar(b) => {
            x.need_tensor("/")?;
            Ok(wrap(x.map(|v| tidy(&div(v.clone(), b.clone())))))
        }
        _ => Err("a tensor can be added to or subtracted from a tensor, and multiplied or divided by a number or an expression".into()),
    }
}

impl Session {
    /// whether a node is plainly a tensor: a variable holding one, or a call that gives one
    fn tensor_node(&self, n: &Node) -> bool {
        match n {
            Node::Ident(v) => self.vars.get(v).is_some_and(|e| as_tensor(e).is_some()),
            Node::Call(f, _) if self.funcs.contains_key(f) || self.procs.contains_key(f) => false,
            Node::Call(f, a) if matches!(f.as_str(), "simplify" | "expand") => {
                a.first().is_some_and(|x| self.tensor_node(x))
            }
            Node::Call(f, a) if f == "grad" => a.len() == 2 && self.metric_node(&a[1]),
            Node::Call(f, _) => {
                GIVES_TENSOR.contains(&f.as_str())
                    || crate::spacetime::GIVES_TENSOR.contains(&f.as_str())
            }
            Node::Neg(a) => self.tensor_node(a),
            Node::Bin(_, a, b) => self.tensor_node(a) || self.tensor_node(b),
            _ => false,
        }
    }

    /// whether a node is plainly a metric
    fn metric_node(&self, n: &Node) -> bool {
        match n {
            Node::Ident(v) => {
                v.split_once('.').is_some_and(|(b, _)| b == "metric")
                    || self.vars.get(v).is_some_and(
                        |e| matches!(e, Expr::Obj(o) if matches!(o.as_ref(), Obj::Metric(_))),
                    )
            }
            Node::Call(f, _) => matches!(f.as_str(), "metric" | "inducedmetric" | "recoord"),
            _ => false,
        }
    }

    pub(crate) fn tensor_arg(&mut self, n: &Node, what: &str) -> R<Components> {
        let v = self.eval(n)?;
        match &v {
            Expr::Obj(o) => match o.as_ref() {
                Obj::Components(c) => Ok(c.clone()),
                Obj::Metric(m) => metric_tensor(m),
                other => Err(format!("{} needs a tensor, got a {}", what, other.kind())),
            },
            other => Err(format!(
                "{} needs a tensor (such as tensor(g, \"u\", [1 0]) or riccitensor(g)), got {}",
                what,
                show(other)
            )),
        }
    }

    fn slot_arg(&mut self, n: &Node, what: &str) -> R<usize> {
        let v = self.eval(n)?;
        v.num()
            .and_then(|k| k.as_int())
            .filter(|k| *k >= 0)
            .map(|k| k as usize)
            .ok_or_else(|| format!("{}: an index slot is a whole number, counting from 0", what))
    }

    /// The tensor commands. None when the call is not about a tensor (div of
    /// a flat vector field, simplify of an expression), so its other meaning applies.
    pub(crate) fn tensor_cmd(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        if self.funcs.contains_key(f) || self.procs.contains_key(f) {
            return None;
        }
        let about_tensor = args.first().is_some_and(|a| self.tensor_node(a));
        let with_metric = args.len() == 2 && self.metric_node(&args[1]);
        let mine = match f {
            "div" | "simplify" | "expand" => about_tensor,
            "grad" | "laplacian" => with_metric,
            _ => OWN.contains(&f) || crate::spacetime::OWN.contains(&f),
        };
        if !mine {
            return None;
        }
        let r = self.tensor_run(f, args);
        if let Ok(v) = &r {
            if let Some(c) = as_tensor(v) {
                self.note2(c.listing(), c.markdown());
            }
        }
        Some(r)
    }

    fn tensor_run(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        match (f, args) {
            ("tensor", [g]) => {
                let m = self.metric_arg(g, "tensor")?;
                Ok(wrap(metric_tensor(&m)?))
            }
            ("tensor", [g, Node::Str(letters), values]) => {
                let m = self.metric_arg(g, "tensor")?;
                if letters.is_empty() || letters.chars().any(|c| c != 'u' && c != 'd') {
                    return Err("tensor: the index positions are letters u (up) and d (down), one per index, as in \"udd\"".into());
                }
                let upper: Vec<bool> = letters.chars().map(|c| c == 'u').collect();
                let v = self.eval_hidden(values, &m.coords)?;
                let values = components(&v, upper.len(), m.dim())?;
                Ok(wrap(Components::tensor(&m, upper, values)))
            }
            ("tensor", _) => Err("usage: tensor(g, \"ud\", components), with one letter u or d per index, or tensor(g) for the metric tensor".into()),
            ("raise" | "lower", [t, k]) => {
                let t = self.tensor_arg(t, f)?;
                let k = self.slot_arg(k, f)?;
                Ok(wrap(t.moved(k, f == "raise")?))
            }
            ("raise" | "lower", _) => Err(format!("usage: {}(t, k), with k the index slot, counting from 0", f)),
            ("contract", [t, i, j]) => {
                let t = self.tensor_arg(t, f)?;
                let (i, j) = (self.slot_arg(i, f)?, self.slot_arg(j, f)?);
                t.contracted(i, j)
            }
            ("contract", _) => Err("usage: contract(t, i, j), with i and j two index slots, one up and one down".into()),
            ("outer", [a, b]) => {
                let (a, b) = (self.tensor_arg(a, f)?, self.tensor_arg(b, f)?);
                Ok(wrap(a.outer(&b)?))
            }
            ("outer", _) => Err("usage: outer(t, u)".into()),
            ("symmetrize" | "antisymmetrize", [t, i, j]) => {
                let t = self.tensor_arg(t, f)?;
                let (i, j) = (self.slot_arg(i, f)?, self.slot_arg(j, f)?);
                Ok(wrap(t.symmetrized(i, j, if f == "symmetrize" { 1 } else { -1 })?))
            }
            ("symmetrize" | "antisymmetrize", _) => Err(format!("usage: {}(t, i, j), with i and j two index slots", f)),
            ("covd", [t]) => {
                let t = self.tensor_arg(t, f)?;
                Ok(wrap(t.covd()?))
            }
            ("covd", _) => Err("usage: covd(t), the covariant derivative of a tensor (for a function f use grad(f, g))".into()),
            ("div", [t]) => {
                let t = self.tensor_arg(t, f)?;
                if !t.upper[0] {
                    return Err("div: index 0 must be up; use div(raise(t, 0))".into());
                }
                let r = t.rank();
                t.covd()?.contracted(0, r)
            }
            ("simplify" | "expand", [t]) => {
                let go = |v: &Expr| {
                    if f == "simplify" {
                        crate::calc::simplify_target(v)
                    } else {
                        crate::calc::expand(v)
                    }
                };
                // contract and lie can give a plain expression
                let v = self.eval(t)?;
                match as_tensor(&v) {
                    Some(t) => Ok(wrap(t.map(go))),
                    None if matches!(&v, Expr::Obj(_)) => {
                        let t = self.tensor_arg(t, f)?;
                        Ok(wrap(t.map(go)))
                    }
                    None => Ok(go(&v)),
                }
            }
            ("grad", [e, g]) => {
                let m = self.metric_arg(g, f)?;
                let e = self.eval_hidden(e, &m.coords)?;
                Ok(wrap(gradient(&e, &m)?))
            }
            ("laplacian", [e, g]) => {
                let m = self.metric_arg(g, f)?;
                let e = self.eval_hidden(e, &m.coords)?;
                gradient(&e, &m)?.covd()?.contracted(0, 1)
            }
            _ => self.spacetime_run(f, args),
        }
    }
}
