//! The language around the math: blocks (for, while, if, function), lists,
//! records, strings, and assignments to parts of values (`x(k) = v`,
//! `A[i, j] = v`, `p.mass = v`).
//!
//! Statements inside a block show their results as they run, like typed
//! statements: each result is queued in [`Session::emitted`] and the caller
//! (`run_all`, `load_file`) hands them out in order before the block's own
//! (empty) result. `print` queues text the same way.

use crate::eval::{Note, Output, Session};
use crate::expr::{Expr, Obj};
use crate::parser::{Block, Node, Op, Stmt};
use crate::print::{show, show_value};
use std::rc::Rc;

type R<T> = Result<T, String>;

/// How a statement finished
pub(crate) enum Flow {
    Normal,
    Break,
    Continue,
    Return(Option<Expr>),
}

/// A function defined with `function ... end`
#[derive(Clone, Debug)]
pub struct Proc {
    pub params: Vec<String>,
    pub out: Option<String>,
    pub body: Rc<Block>,
}

/// Loops stop after this many rounds (an endless while loop ends with a message)
const MAX_ROUNDS: u64 = 100_000_000;

pub fn list(v: Vec<Expr>) -> Expr {
    Expr::Obj(Rc::new(Obj::List(v)))
}

pub fn record(v: Vec<(String, Expr)>) -> Expr {
    Expr::Obj(Rc::new(Obj::Record(v)))
}

pub fn as_list(e: &Expr) -> Option<&Vec<Expr>> {
    match e {
        Expr::Obj(o) => match &**o {
            Obj::List(v) => Some(v),
            _ => None,
        },
        _ => None,
    }
}

pub fn as_record(e: &Expr) -> Option<&Vec<(String, Expr)>> {
    match e {
        Expr::Obj(o) => match &**o {
            Obj::Record(v) => Some(v),
            _ => None,
        },
        _ => None,
    }
}

/// {1, "a", x}
pub fn list_text(v: &[Expr]) -> String {
    let items: Vec<String> = v.iter().map(show_value).collect();
    if items.iter().any(|s| s.contains('\n')) {
        // matrices with several rows: one item per line, columns aligned
        let items: Vec<String> = items.iter().map(|s| s.replace('\n', "\n ")).collect();
        return format!("{{{}}}", items.join(",\n "));
    }
    format!("{{{}}}", items.join(", "))
}

/// {mass: 3, name: "ball"}
pub fn record_text(v: &[(String, Expr)]) -> String {
    format!(
        "{{{}}}",
        v.iter()
            .map(|(k, x)| format!("{}: {}", k, show_value(x)))
            .collect::<Vec<_>>()
            .join(", ")
    )
}

fn whole(v: &Expr, what: &str) -> R<i128> {
    let n = v
        .num()
        .ok_or_else(|| format!("{}: positions are whole numbers, got {}", what, show(v)))?;
    if n.is_integer() {
        if let Some(k) = n.as_int() {
            return Ok(k);
        }
        if !n.is_exact() {
            return Ok(n.to_f64() as i128);
        }
    }
    Err(format!(
        "{}: positions are whole numbers, got {}",
        what,
        show(v)
    ))
}

/// (rows, columns) of a value that can be indexed; a list or string is one row
fn dims_of(v: &Expr) -> (usize, usize) {
    match v {
        Expr::Matrix(m) => (m.len(), m.first().map_or(0, |r| r.len())),
        Expr::Str(s) => (1, s.chars().count()),
        _ => match as_list(v) {
            Some(l) => (1, l.len()),
            None => (1, 1),
        },
    }
}

/// the positions one index argument picks (from 0), and whether it was a single number
struct Pick {
    ks: Vec<i128>,
    one: bool,
    /// came from a bare `:` (all positions); A(:) on a 2D matrix then flattens to a column
    colon: bool,
    /// a mask the shape of a whole matrix (rows, columns): ks then count the
    /// entries row by row
    grid: Option<(usize, usize)>,
    /// picked by a mask such as v > 0: one marked entry gives the entry itself
    mask: bool,
}

/// 0/1 (or true/false) entries of a mask: None when some entry is neither
fn mask_bits(xs: &[Expr]) -> Option<Vec<bool>> {
    xs.iter()
        .map(|x| match x {
            Expr::Bool(b) => Some(*b),
            _ if x.is_zero() => Some(false),
            _ if *x == Expr::one() => Some(true),
            _ => None,
        })
        .collect()
}

/// [] as a value: removes positions when assigned
fn is_empty_matrix(v: &Expr) -> bool {
    matches!(v, Expr::Matrix(m) if m.iter().all(|r| r.is_empty()))
}

fn element_ok(v: &Expr) -> bool {
    v.is_scalar() || matches!(v, Expr::Bool(_) | Expr::Str(_))
}

/// the entries of a row or column vector (or a list), None for anything else
fn vector_items(v: &Expr) -> Option<Vec<Expr>> {
    match v {
        Expr::Matrix(m) if m.len() <= 1 || m.iter().all(|r| r.len() == 1) => {
            Some(m.iter().flatten().cloned().collect())
        }
        _ => as_list(v).cloned(),
    }
}

/// x(2:4) = v, A(:, 2) = v, A(1, :) = v: v is one value for every position,
/// or as many values as positions (a vector for a row or column of positions,
/// a matrix of the same shape otherwise). Missing positions grow with zeros.
fn set_slice(cur: Expr, ps: &[Pick], v: Expr, name: &str, what: &str) -> R<Expr> {
    let us = |p: &Pick| -> Vec<usize> { p.ks.iter().map(|&k| k as usize).collect() };
    if let Some(l) = as_list(&cur) {
        let [p] = ps else {
            return Err(format!("{}: a list takes one position", what));
        };
        let ks = us(p);
        let vals = if element_ok(&v) {
            vec![v; ks.len()]
        } else {
            match vector_items(&v) {
                Some(xs) if xs.len() == ks.len() => xs,
                _ => {
                    return Err(format!(
                        "{}: {} positions need {} values",
                        what,
                        ks.len(),
                        ks.len()
                    ));
                }
            }
        };
        let mut l = l.clone();
        for (k, x) in ks.into_iter().zip(vals) {
            while l.len() <= k {
                l.push(Expr::zero());
            }
            l[k] = x;
        }
        return Ok(list(l));
    }
    let mut m = match cur {
        Expr::Matrix(m) => m,
        other if other.is_scalar() => vec![vec![other]],
        other => {
            return Err(format!(
                "{} can't be changed by position ({})",
                name,
                show(&other)
            ));
        }
    };
    m.retain(|r| !r.is_empty());
    let (r, c) = (m.len(), m.first().map_or(0, |x| x.len()));
    if let [
        Pick {
            grid: Some(g), ks, ..
        },
    ] = ps
    {
        if *g != (r, c) {
            return Err(format!(
                "{}: the mask is {}x{}, the matrix {}x{}",
                what, g.0, g.1, r, c
            ));
        }
        let vals = if element_ok(&v) {
            vec![v; ks.len()]
        } else {
            match vector_items(&v) {
                Some(xs) if xs.len() == ks.len() => xs,
                _ => {
                    return Err(format!(
                        "{}: {} positions need {} values",
                        what,
                        ks.len(),
                        ks.len()
                    ));
                }
            }
        };
        for (&k, x) in ks.iter().zip(vals) {
            m[k as usize / c][k as usize % c] = x;
        }
        return Ok(Expr::Matrix(m));
    }
    let (rows, cols) = match ps {
        [p] if r <= 1 => (vec![0], us(p)),
        [p] if c == 1 => (us(p), vec![0]),
        [p] => (us(p), (0..c).collect()),
        [p, q] => (us(p), us(q)),
        _ => return Err(format!("{}: use one or two positions", what)),
    };
    let (nr, nc) = (rows.len(), cols.len());
    let vals: Vec<Expr> = if element_ok(&v) {
        vec![v; nr * nc]
    } else {
        let shape = match &v {
            Expr::Matrix(x) => (x.len(), x.first().map_or(0, |y| y.len())),
            _ => (0, 0),
        };
        match (&v, vector_items(&v)) {
            (_, Some(xs)) if (nr == 1 || nc == 1) && xs.len() == nr * nc => xs,
            (Expr::Matrix(x), _) if shape == (nr, nc) => x.iter().flatten().cloned().collect(),
            _ => {
                return Err(format!(
                    "{}: the positions form {}x{}, the value is {}",
                    what,
                    nr,
                    nc,
                    match shape {
                        (0, 0) => "not a matrix".to_string(),
                        (a, b) => format!("{}x{}", a, b),
                    }
                ));
            }
        }
    };
    if nr * nc == 0 {
        return Ok(Expr::Matrix(if m.is_empty() { vec![vec![]] } else { m }));
    }
    let need_r = r.max(rows.iter().max().unwrap() + 1);
    let need_c = c.max(cols.iter().max().unwrap() + 1);
    for row in m.iter_mut() {
        row.resize(need_c, Expr::zero());
    }
    while m.len() < need_r {
        m.push(vec![Expr::zero(); need_c]);
    }
    let mut it = vals.into_iter();
    for &i in &rows {
        for &j in &cols {
            m[i][j] = it.next().unwrap();
        }
    }
    Ok(Expr::Matrix(m))
}

/// x(k) = []: removes entries of a vector or list, rows of a matrix
/// (A(i, :) = [] or A(i) = []) or columns (A(:, j) = [])
fn remove_positions(cur: Expr, ps: &[Pick], what: &str) -> R<Expr> {
    let gone = |p: &Pick, n: usize| -> R<Vec<bool>> {
        let mut out = vec![false; n];
        for &k in &p.ks {
            if k < 0 || k >= n as i128 {
                return Err(format!(
                    "{}: there is no position {} to remove",
                    what,
                    k + 1
                ));
            }
            out[k as usize] = true;
        }
        Ok(out)
    };
    let keep = |xs: Vec<Expr>, g: &[bool]| -> Vec<Expr> {
        xs.into_iter()
            .zip(g)
            .filter(|(_, d)| !**d)
            .map(|(x, _)| x)
            .collect()
    };
    if let Some(l) = as_list(&cur) {
        let [p] = ps else {
            return Err(format!("{}: a list takes one position", what));
        };
        let g = gone(p, l.len())?;
        return Ok(list(keep(l.clone(), &g)));
    }
    let Expr::Matrix(m) = cur else {
        return Err(format!(
            "{}: only vectors, matrices and lists lose positions",
            what
        ));
    };
    let (r, c) = (m.len(), m.first().map_or(0, |x| x.len()));
    let all = |p: &Pick, n: usize| {
        p.ks.len() == n && p.ks.iter().enumerate().all(|(i, &k)| k == i as i128)
    };
    let rows_out = |g: &[bool]| -> Expr {
        let m: Vec<Vec<Expr>> = keep_rows(m.clone(), g);
        Expr::Matrix(if m.is_empty() { vec![vec![]] } else { m })
    };
    fn keep_rows(m: Vec<Vec<Expr>>, g: &[bool]) -> Vec<Vec<Expr>> {
        m.into_iter()
            .zip(g)
            .filter(|(_, d)| !**d)
            .map(|(x, _)| x)
            .collect()
    }
    match ps {
        [p] if p.grid.is_some() => Err(format!(
            "{}: a mask can't remove entries from a matrix",
            what
        )),
        [p] if r == 1 => {
            let g = gone(p, c)?;
            Ok(Expr::Matrix(vec![keep(m[0].clone(), &g)]))
        }
        [p] if c == 1 => Ok(rows_out(&gone(p, r)?)),
        [p] => Ok(rows_out(&gone(p, r)?)),
        [p, q] if all(q, c) => Ok(rows_out(&gone(p, r)?)),
        [p, q] if all(p, r) => {
            let g = gone(q, c)?;
            let m: Vec<Vec<Expr>> = m.into_iter().map(|row| keep(row, &g)).collect();
            Ok(Expr::Matrix(if m.iter().all(|x| x.is_empty()) {
                vec![vec![]]
            } else {
                m
            }))
        }
        [_, _] => Err(format!(
            "{}: remove whole rows A(i, :) = [] or whole columns A(:, j) = []",
            what
        )),
        _ => Err(format!("{}: use one or two positions", what)),
    }
}

/// built-in functions of numbers that the quick paths for loops may work out in place
pub(crate) const QUICK_FUNCS: [&str; 5] = ["mod", "abs", "floor", "ceil", "round"];

impl Session {
    /// for, while, if, function, break, continue, return at the top level
    pub(crate) fn exec_block_stmt(&mut self, s: &Stmt) -> R<Output> {
        match self.run_stmt(s, true)? {
            Flow::Normal => Ok(Output::Nothing),
            Flow::Break => Err("break is only allowed inside a loop".into()),
            Flow::Continue => Err("continue is only allowed inside a loop".into()),
            Flow::Return(_) => Err("return is only allowed inside a function".into()),
        }
    }

    fn emit(&mut self, o: Output) {
        if matches!(o, Output::Nothing) {
            return;
        }
        let notes = if self.in_proc > 0 || self.in_loop > 0 {
            vec![]
        } else {
            std::mem::take(&mut self.notes)
        };
        self.notes.clear();
        self.emitted.push((o, notes));
    }

    /// queue text to show (print)
    pub(crate) fn emit_text(&mut self, t: String) {
        self.emitted.push((Output::Text(t), vec![]));
    }

    pub(crate) fn run_block(&mut self, b: &Block) -> R<Flow> {
        for (s, quiet) in b {
            match self.run_stmt(s, *quiet)? {
                Flow::Normal => {}
                f => return Ok(f),
            }
        }
        Ok(Flow::Normal)
    }

    fn run_stmt(&mut self, s: &Stmt, quiet: bool) -> R<Flow> {
        match s {
            Stmt::For(var, vals, body) => {
                self.in_loop += 1;
                let r = self.run_for(var, vals, body);
                self.in_loop -= 1;
                r
            }
            Stmt::While(c, body) => {
                self.in_loop += 1;
                let r = self.run_while(c, body);
                self.in_loop -= 1;
                r
            }
            Stmt::If(branches, other) => {
                for (c, body) in branches {
                    let v = self.eval(c)?;
                    if crate::eval::truthy(&v).map_err(|_| {
                        format!("if: can't tell whether {} is true or false", show(&v))
                    })? {
                        return self.inner(body);
                    }
                }
                match other {
                    Some(b) => self.inner(b),
                    None => Ok(Flow::Normal),
                }
            }
            Stmt::Function(name, params, out, body) => {
                if crate::expr::Func::from_name(name).is_some()
                    || ["exp", "sqrt", "if", "print"].contains(&name.as_str())
                {
                    return Err(format!(
                        "{} is a built-in function; pick another name",
                        name
                    ));
                }
                self.funcs.remove(name);
                self.procs.insert(
                    name.clone(),
                    Proc {
                        params: params.clone(),
                        out: out.clone(),
                        body: Rc::new(body.clone()),
                    },
                );
                Ok(Flow::Normal)
            }
            Stmt::Break => Ok(Flow::Break),
            Stmt::Continue => Ok(Flow::Continue),
            Stmt::Return(v) => Ok(Flow::Return(match v {
                Some(n) => Some(self.eval(n)?),
                None => None,
            })),
            other => {
                self.notes.clear();
                self.quiet_stmt = quiet;
                let o = self.exec(other);
                self.quiet_stmt = false;
                let o = o?;
                if !quiet {
                    self.emit(o);
                } else {
                    self.notes.clear();
                }
                Ok(Flow::Normal)
            }
        }
    }

    fn inner(&mut self, b: &Block) -> R<Flow> {
        self.in_block += 1;
        let r = self.run_block(b);
        self.in_block -= 1;
        r
    }

    /// one round of a loop body, stopped when a variable grows past grow_limit
    fn round(&mut self, b: &Block) -> R<Flow> {
        let r = self.inner(b)?;
        if let Some(limit) = self.grow_limit {
            // a matrix counts by its largest entry: big symbolic matrices are fine
            let big = |v: &Expr| match v {
                Expr::Matrix(m) => m.iter().flatten().any(|x| x.size() > limit),
                v => v.size() > limit,
            };
            if let Some((name, _)) = self.vars.iter().find(|(_, v)| big(v)) {
                return Err(format!(
                    "the loop {} for {}: a variable in it has no value, so each round works on a formula instead of a number",
                    crate::eval::GROWS,
                    name
                ));
            }
        }
        Ok(r)
    }

    fn run_for(&mut self, var: &str, vals: &Node, body: &Block) -> R<Flow> {
        // a range is walked without building it: for k = 1:10^7
        if let Node::Range(a, step, b) = vals {
            let a = self.eval(a)?;
            let s = match step {
                Some(s) => self.eval(s)?,
                None => Expr::one(),
            };
            let b = self.eval(b)?;
            if let (Some(x), Some(st), Some(y)) = (a.num(), s.num(), b.num()) {
                let (x, st, y) = (x.to_f64(), st.to_f64(), y.to_f64());
                if st == 0.0 {
                    return Err("for: the step of a range can't be 0".into());
                }
                let n = ((y - x) / st + 1e-9).floor();
                let n = if n.is_finite() && n >= 0.0 {
                    n as u64 + 1
                } else {
                    0
                };
                if n > MAX_ROUNDS {
                    return Err(format!("for: {} rounds is too many", n));
                }
                for k in 0..n {
                    let v = crate::eval::arith(
                        Op::Add,
                        a.clone(),
                        crate::eval::arith(Op::Mul, Expr::int(k as i128), s.clone())?,
                    )?;
                    self.set(var, v);
                    match self.round(body)? {
                        Flow::Break => break,
                        Flow::Return(v) => return Ok(Flow::Return(v)),
                        _ => {}
                    }
                }
                return Ok(Flow::Normal);
            }
        }
        let v = self.eval(vals)?;
        let items: Vec<Expr> = match &v {
            Expr::Matrix(m) if m.len() == 1 => m[0].clone(),
            Expr::Matrix(m) if m.first().is_some_and(|r| r.len() == 1) => {
                m.iter().map(|r| r[0].clone()).collect()
            }
            // a matrix: one row at a time
            Expr::Matrix(m) => m.iter().map(|r| Expr::Matrix(vec![r.clone()])).collect(),
            Expr::Str(s) => s.chars().map(|c| Expr::Str(c.to_string())).collect(),
            _ => match (as_list(&v), as_record(&v)) {
                (Some(l), _) => l.clone(),
                (_, Some(r)) => r.iter().map(|(k, _)| Expr::Str(k.clone())).collect(),
                _ => vec![v.clone()],
            },
        };
        for x in items {
            self.set(var, x);
            match self.round(body)? {
                Flow::Break => break,
                Flow::Return(v) => return Ok(Flow::Return(v)),
                _ => {}
            }
        }
        Ok(Flow::Normal)
    }

    fn run_while(&mut self, c: &Node, body: &Block) -> R<Flow> {
        let mut rounds = 0u64;
        loop {
            let v = self.eval(c)?;
            let go = crate::eval::truthy(&v)
                .map_err(|_| format!("while: can't tell whether {} is true or false", show(&v)))?;
            if !go {
                return Ok(Flow::Normal);
            }
            rounds += 1;
            if rounds > MAX_ROUNDS {
                return Err("while: still running after 100 million rounds (does the condition ever become false?)".into());
            }
            match self.round(body)? {
                Flow::Break => return Ok(Flow::Normal),
                Flow::Return(v) => return Ok(Flow::Return(v)),
                _ => {}
            }
        }
    }

    /// Calls a `function ... end`: its own variables, the arguments bound to
    /// its parameters. None when it gives no value.
    pub(crate) fn call_proc(&mut self, f: &str, args: &[Node]) -> R<Option<Expr>> {
        let p = self.procs.get(f).cloned().unwrap();
        if args.len() != p.params.len() {
            return Err(format!(
                "{} takes {} argument{}",
                f,
                p.params.len(),
                if p.params.len() == 1 { "" } else { "s" }
            ));
        }
        let mut vals = vec![];
        for a in args {
            vals.push(self.eval(a)?);
        }
        if self.depth >= 2000 {
            return Err(format!(
                "{}: too many nested calls (does the recursion stop?)",
                f
            ));
        }
        let mut scope = crate::eval::builtins();
        if let Some(x) = self.vars.get("explain") {
            scope.insert("explain".into(), x.clone());
        }
        // the function sees the variables of the session that its body (or a
        // function it may call) names; what it assigns stays its own
        let mut names = std::collections::BTreeSet::new();
        idents_block(&p.body, &mut names);
        for (_, body) in self.funcs.values() {
            idents(body, &mut names);
        }
        for q in self.procs.values() {
            idents_block(&q.body, &mut names);
        }
        for n in &names {
            if !scope.contains_key(n) && n != "end" && n != "ans" {
                if let Some(v) = self.vars.get(n) {
                    scope.insert(n.clone(), v.clone());
                }
            }
        }
        // swap(y, x) for swap(x, y): an x inside an argument is the caller's x,
        // not the parameter of that name
        let own = |k: &String, v: &Expr| matches!(v, Expr::Sym(s) if s == k);
        let used: Vec<String> = vals.iter().flat_map(|v| v.symbols()).collect();
        let sealed: Vec<String> = p
            .params
            .iter()
            .zip(&vals)
            .filter(|(k, v)| !own(k, v) && used.contains(k))
            .map(|(k, _)| k.clone())
            .collect();
        for (k, v) in p.params.iter().zip(vals) {
            scope.insert(k.clone(), v);
        }
        let sealed = std::mem::replace(&mut self.sealed, sealed);
        let settled = std::mem::take(&mut self.settled);
        let outer = std::mem::replace(&mut self.vars, scope);
        let hidden = std::mem::take(&mut self.hidden);
        let (lp, bl) = (self.in_loop, self.in_block);
        self.in_loop = 0;
        self.in_block = 1;
        self.depth += 1;
        self.in_proc += 1;
        let r = self.run_block(&p.body);
        self.in_proc -= 1;
        self.depth -= 1;
        self.in_loop = lp;
        self.in_block = bl;
        let local = std::mem::replace(&mut self.vars, outer);
        self.hidden = hidden;
        self.sealed = sealed;
        self.settled = settled;
        match r.map_err(|e| format!("{}: {}", f, e))? {
            Flow::Return(Some(v)) => Ok(Some(v)),
            Flow::Break | Flow::Continue => Err(format!("{}: break or continue outside a loop", f)),
            _ => match &p.out {
                Some(o) => match local.get(o) {
                    Some(v) => Ok(Some(v.clone())),
                    None => Err(format!("{}: the result {} was never set", f, o)),
                },
                None => Ok(None),
            },
        }
    }

    /// Evaluate index arguments where `end` stands for the last position
    /// (`dims` per position; counting from 0 when `zero`). A position is one
    /// number, a vector of numbers (a range such as 2:4), a vector of
    /// true/false of the same length, or `:` for all of them.
    fn positions(&mut self, args: &[Node], dims: &[usize], zero: bool, what: &str) -> R<Vec<Pick>> {
        // plain positions such as v(k + 1): no `end` to bind, which a loop does at every step
        if !args.iter().any(|a| self.may_use_end(a)) {
            return self.positions_with(args, dims, zero, what, false);
        }
        let saved = self.vars.get("end").cloned();
        let r = self.positions_with(args, dims, zero, what, true);
        match saved {
            Some(v) => self.vars.insert("end".into(), v),
            None => self.vars.remove("end"),
        };
        r
    }

    /// whether the quick paths for loops apply: inside a loop or a function, with no
    /// names hidden (as plot and fsolve hide their variable)
    pub(crate) fn quick(&self) -> bool {
        (self.in_loop > 0 || self.in_proc > 0) && self.hidden.is_empty()
    }

    /// a node worked out from numbers, variables, arithmetic, entries of matrices and a few
    /// built-in functions of numbers: evaluating it has no side effects, so the quick paths
    /// may evaluate it and still fall back to the general path
    pub(crate) fn pure_number_node(&self, n: &Node) -> bool {
        match n {
            Node::Num(_) => true,
            Node::Ident(x) => x != "end" && x != ":" && !x.contains('.'),
            Node::Neg(a) => self.pure_number_node(a),
            Node::Bin(op, a, b) => {
                !matches!(op, Op::Tilde) && self.pure_number_node(a) && self.pure_number_node(b)
            }
            Node::Call(f, args) => {
                !self.procs.contains_key(f)
                    && !self.funcs.contains_key(f)
                    && (matches!(self.vars.get(f), Some(Expr::Matrix(_)))
                        || (QUICK_FUNCS.contains(&f.as_str()) && !self.vars.contains_key(f)))
                    && args.iter().all(|a| self.pure_number_node(a))
            }
            _ => false,
        }
    }

    /// positions that are whole numbers from 1 up, worked out from pure nodes: counted from 0
    fn quick_positions(&mut self, idx: &[Node]) -> Option<[usize; 2]> {
        if idx.is_empty() || idx.len() > 2 || !idx.iter().all(|a| self.pure_number_node(a)) {
            return None;
        }
        let mut ks = [0usize; 2];
        for (slot, a) in ks.iter_mut().zip(idx) {
            match self.eval(a).ok()? {
                Expr::Num(crate::num::Number::Rat(k, 1)) if (1..=10_000_000).contains(&k) => {
                    *slot = k as usize - 1
                }
                _ => return None,
            }
        }
        Some(ks)
    }

    /// v(i) or A(i, j) read inside a loop: the number at a position inside the matrix
    pub(crate) fn index_quick(&mut self, name: &str, idx: &[Node]) -> Option<Expr> {
        if !matches!(self.vars.get(name), Some(Expr::Matrix(_)))
            || self.procs.contains_key(name)
            || self.funcs.contains_key(name)
        {
            return None;
        }
        let [i, j] = self.quick_positions(idx)?;
        let Some(Expr::Matrix(m)) = self.vars.get(name) else {
            return None;
        };
        let (r, c) = (m.len(), m.first().map_or(0, |x| x.len()));
        let x = match idx.len() {
            1 if r == 1 => m[0].get(i)?,
            1 if c == 1 => m.get(i)?.first()?,
            2 => m.get(i)?.get(j)?,
            _ => return None,
        };
        let x = match x {
            Expr::Num(n) => n.clone(),
            _ => return None,
        };
        // a fraction picked with positions worked out from decimals reads as a decimal:
        // the general path does that
        if !x.is_integer() && idx.iter().any(|a| self.node_has_decimal(a)) {
            return None;
        }
        Some(Expr::Num(x))
    }

    /// V(i) = number inside a loop, for a position inside V; None when the general path
    /// has to handle it (a new size, a range, a mask, a matrix of another kind)
    fn set_quick(&mut self, name: &str, idx: &[Node], v: &Expr) -> Option<Output> {
        if !matches!(self.vars.get(name), Some(Expr::Matrix(m)) if !m.is_empty()) {
            return None;
        }
        let [i, j] = self.quick_positions(idx)?;
        let Some(Expr::Matrix(m)) = self.vars.get_mut(name) else {
            return None;
        };
        let (r, c) = (m.len(), m[0].len());
        // a matrix over a ring or of other entries keeps its own rules
        let slot = match idx.len() {
            1 if r == 1 && i < c => &mut m[0][i],
            1 if c == 1 && i < r => &mut m[i][0],
            2 if i < r && j < c => &mut m[i][j],
            _ => return None,
        };
        if !matches!(slot, Expr::Num(_)) {
            return None;
        }
        *slot = v.clone();
        Some(if self.quiet_stmt {
            Output::Nothing
        } else {
            Output::Value(self.vars[name].clone())
        })
    }

    /// whether a position can read `end`: it names end, or calls a function of the user's
    fn may_use_end(&self, n: &Node) -> bool {
        match n {
            Node::Num(_) | Node::Str(_) => false,
            Node::Ident(x) => x == "end",
            Node::Neg(a) | Node::Transpose(a) => self.may_use_end(a),
            Node::Bin(_, a, b) => self.may_use_end(a) || self.may_use_end(b),
            Node::Range(a, s, b) => {
                self.may_use_end(a)
                    || s.as_ref().is_some_and(|s| self.may_use_end(s))
                    || self.may_use_end(b)
            }
            Node::Call(f, args) => {
                self.procs.contains_key(f)
                    || self.funcs.contains_key(f)
                    || args.iter().any(|a| self.may_use_end(a))
            }
            _ => true,
        }
    }

    fn positions_with(
        &mut self,
        args: &[Node],
        dims: &[usize],
        zero: bool,
        what: &str,
        bind_end: bool,
    ) -> R<Vec<Pick>> {
        let mut out = vec![];
        let mut err = None;
        for (k, a) in args.iter().enumerate() {
            let n = *dims.get(k).unwrap_or(&0);
            if matches!(a, Node::Ident(c) if c == ":") {
                out.push(Pick {
                    ks: (0..n as i128).collect(),
                    one: false,
                    grid: None,
                    mask: false,
                    colon: true,
                });
                continue;
            }
            if bind_end {
                self.set(
                    "end",
                    Expr::int(if zero { n as i128 - 1 } else { n as i128 }),
                );
            }
            let shift = |p: i128| if zero { p } else { p - 1 };
            let r = self.eval(a).and_then(|v| {
                let items: Option<Vec<Expr>> = match &v {
                    Expr::Matrix(m) if m.len() <= 1 || m.iter().all(|r| r.len() == 1) => {
                        Some(m.iter().flatten().cloned().collect())
                    }
                    // a whole-matrix mask such as A > 4: the entries it marks, row by row
                    Expr::Matrix(m) if args.len() == 1 => {
                        let bits = mask_bits(&m.iter().flatten().cloned().collect::<Vec<_>>())
                            .ok_or_else(|| {
                                format!("{}: a position is a number or a vector", what)
                            })?;
                        let ks = (0..bits.len() as i128)
                            .filter(|&i| bits[i as usize])
                            .collect();
                        return Ok(Pick {
                            ks,
                            one: false,
                            grid: Some((m.len(), m[0].len())),
                            mask: true,
                            colon: false,
                        });
                    }
                    Expr::Matrix(_) => {
                        return Err(format!("{}: a position is a number or a vector", what));
                    }
                    _ => as_list(&v).cloned(),
                };
                match items {
                    None => Ok(Pick {
                        ks: vec![shift(whole(&v, what)?)],
                        one: true,
                        grid: None,
                        mask: false,
                        colon: false,
                    }),
                    Some(xs) if !xs.is_empty() && xs.iter().all(|x| matches!(x, Expr::Bool(_))) => {
                        if xs.len() != n {
                            return Err(format!(
                                "{}: {} true/false values for {} positions",
                                what,
                                xs.len(),
                                n
                            ));
                        }
                        let ks = (0..n as i128)
                            .filter(|&i| matches!(xs[i as usize], Expr::Bool(true)))
                            .collect();
                        Ok(Pick {
                            ks,
                            one: false,
                            grid: None,
                            mask: true,
                            colon: false,
                        })
                    }
                    // a vector of 0s and 1s as long as the positions, such as v > 0, is a mask
                    Some(xs) if n > 0 && xs.len() == n && mask_bits(&xs).is_some() => {
                        let bits = mask_bits(&xs).unwrap();
                        let ks = (0..n as i128).filter(|&i| bits[i as usize]).collect();
                        Ok(Pick {
                            ks,
                            one: false,
                            grid: None,
                            mask: true,
                            colon: false,
                        })
                    }
                    Some(xs) => {
                        let ks = xs
                            .iter()
                            .map(|x| whole(x, what).map(shift))
                            .collect::<R<Vec<_>>>()?;
                        Ok(Pick {
                            ks,
                            one: false,
                            grid: None,
                            mask: false,
                            colon: false,
                        })
                    }
                }
            });
            match r {
                Ok(p) => out.push(p),
                Err(e) => {
                    err = Some(e);
                    break;
                }
            }
        }
        match err {
            Some(e) => Err(e),
            None => Ok(out),
        }
    }

    /// dims used for `end`: one position counts all elements of a vector
    fn end_dims(v: &Expr, n: usize) -> Vec<usize> {
        let (r, c) = dims_of(v);
        if n == 1 {
            vec![if r == 1 || c == 1 { r * c } else { r }]
        } else {
            vec![r, c]
        }
    }

    /// x(k), x[k] for matrices, lists and strings, with ranges, vectors of
    /// positions, true/false masks and `:` as positions
    pub(crate) fn index_value(
        &mut self,
        v: &Expr,
        args: &[Node],
        zero: bool,
        what: &str,
    ) -> R<Expr> {
        let dims = Self::end_dims(v, args.len());
        let ps = self.positions(args, &dims, zero, what)?;
        Self::pick(v, &ps, zero, what)
    }

    /// x(k) for a variable or a record field, read in place: one entry of a long
    /// vector costs the same as of a short one (no copy of the whole value)
    pub(crate) fn index_var(&mut self, name: &str, args: &[Node]) -> Option<R<Expr>> {
        if args.is_empty() || args.len() > 2 {
            return None;
        }
        let dims = {
            let v = self.var_ref(name)?;
            // a single value is a vector of one: r = solve(...) with one root, then r(1) or r(end)
            if args.len() == 1 && v.is_scalar() && !matches!(v, Expr::Obj(_) | Expr::Bool(_)) {
                let saved = self.vars.insert("end".into(), Expr::one());
                let k = self.eval(&args[0]);
                match saved {
                    Some(s) => self.vars.insert("end".into(), s),
                    None => self.vars.remove("end"),
                };
                return Some(match k {
                    Ok(k) if k.num().is_some_and(|n| n.is_one()) => Ok(self.lookup(name)),
                    Ok(k) if k.num().is_some() => Err(format!(
                        "{}: position {} is outside 1..1 ({} holds one value)",
                        name,
                        show(&k),
                        name
                    )),
                    Ok(_) => return None,
                    Err(e) => Err(e),
                });
            }
            if !(matches!(v, Expr::Matrix(_) | Expr::Str(_)) || as_list(v).is_some()) {
                return None;
            }
            Self::end_dims(v, args.len())
        };
        let ps = match self.positions(args, &dims, false, name) {
            Ok(ps) => ps,
            Err(e) => return Some(Err(e)),
        };
        // the positions could have called a function that changed the variable
        let r = match self.var_ref(name) {
            Some(v) if Self::end_dims(v, args.len()) == dims => Self::pick(v, &ps, false, name),
            _ => return None,
        };
        Some(match r {
            Ok(x) if crate::eval::has_held(&x) => self.lower(&x),
            Ok(x) if self.settled.iter().any(|p| p == name) => Ok(x),
            // names given values after the vector was made count, as they do for L itself
            Ok(x)
                if !matches!(
                    x,
                    Expr::Num(_) | Expr::Str(_) | Expr::Bool(_) | Expr::Obj(_)
                ) =>
            {
                let base = name.split('.').next().unwrap_or(name).to_string();
                Ok(self.resolve(&x, &mut vec![base]))
            }
            r => r,
        })
    }

    /// The value of a variable or of a record field (p.mass, a.b.c), borrowed
    pub(crate) fn var_ref(&self, name: &str) -> Option<&Expr> {
        let hidden = |n: &str| self.hidden.iter().any(|h| h == n);
        if let Some(v) = self.vars.get(name) {
            return if hidden(name) { None } else { Some(v) };
        }
        let mut parts = name.split('.');
        let base = parts.next()?;
        if hidden(base) {
            return None;
        }
        let mut cur = self.vars.get(base)?;
        let mut any = false;
        for k in parts {
            cur = as_record(cur)?
                .iter()
                .find(|(n, _)| n == k)
                .map(|(_, x)| x)?;
            any = true;
        }
        any.then_some(cur)
    }

    /// The entries of `v` that positions `ps` pick
    fn pick(v: &Expr, ps: &[Pick], zero: bool, what: &str) -> R<Expr> {
        let first = if zero { 0 } else { 1 };
        let bad = |k: i128, n: usize| -> R<usize> {
            if k < 0 || k >= n as i128 {
                Err(format!(
                    "{}: position {} is outside {}..{}",
                    what,
                    k + first,
                    first,
                    n as i128 - 1 + first
                ))
            } else {
                Ok(k as usize)
            }
        };
        let all =
            |p: &Pick, n: usize| -> R<Vec<usize>> { p.ks.iter().map(|&k| bad(k, n)).collect() };
        match v {
            Expr::Str(s) => {
                let c: Vec<char> = s.chars().collect();
                match ps {
                    [p] => Ok(Expr::Str(
                        all(p, c.len())?.into_iter().map(|k| c[k]).collect(),
                    )),
                    _ => Err(format!("{}: a string takes one position", what)),
                }
            }
            Expr::Matrix(m) => {
                let (r, c) = dims_of(v);
                let sub = |rows: &[usize], cols: &[usize]| -> Expr {
                    if rows.is_empty() {
                        return Expr::Matrix(vec![vec![]]);
                    }
                    Expr::Matrix(
                        rows.iter()
                            .map(|&i| cols.iter().map(|&j| m[i][j].clone()).collect())
                            .collect(),
                    )
                };
                match &ps[..] {
                    // A(:) flattens the whole matrix to one column, read row by row
                    [p] if p.colon && r > 1 && c > 1 => {
                        let flat: Vec<Expr> = m.iter().flatten().cloned().collect();
                        Ok(Expr::Matrix(flat.into_iter().map(|e| vec![e]).collect()))
                    }
                    [
                        Pick {
                            grid: Some(g), ks, ..
                        },
                    ] => {
                        if *g != (r, c) {
                            return Err(format!(
                                "{}: the mask is {}x{}, the matrix {}x{}",
                                what, g.0, g.1, r, c
                            ));
                        }
                        let flat: Vec<Expr> = m.iter().flatten().cloned().collect();
                        if ks.len() == 1 {
                            return Ok(flat[ks[0] as usize].clone());
                        }
                        Ok(Expr::Matrix(vec![
                            ks.iter().map(|&k| flat[k as usize].clone()).collect(),
                        ]))
                    }
                    [p] if r == 1 => {
                        let ks = all(p, c)?;
                        if p.one || (p.mask && ks.len() == 1) {
                            Ok(m[0][ks[0]].clone())
                        } else {
                            Ok(sub(&[0], &ks))
                        }
                    }
                    [p] if c == 1 => {
                        let ks = all(p, r)?;
                        if p.one || (p.mask && ks.len() == 1) {
                            Ok(m[ks[0]][0].clone())
                        } else if ks.is_empty() {
                            Ok(Expr::Matrix(vec![vec![]]))
                        } else {
                            Ok(sub(&ks, &[0]))
                        }
                    }
                    // one position of a matrix picks rows
                    [p] => Ok(sub(&all(p, r)?, &(0..c).collect::<Vec<_>>())),
                    [p, q] => {
                        let (rows, cols) = (all(p, r)?, all(q, c)?);
                        if p.one && q.one {
                            Ok(m[rows[0]][cols[0]].clone())
                        } else {
                            Ok(sub(&rows, &cols))
                        }
                    }
                    _ => Err(format!("{}: use one or two positions", what)),
                }
            }
            // a number is a 1 x 1 matrix: solve(...)(1) and x(1, 1) are the number itself
            v if v.is_scalar()
                && as_list(v).is_none()
                && !ps.is_empty()
                && ps.len() <= 2
                && ps.iter().all(|p| p.ks.iter().all(|&k| k == 0)) =>
            {
                for p in ps.iter() {
                    all(p, 1)?;
                }
                Ok(v.clone())
            }
            _ => match as_list(v) {
                Some(l) => match &ps[..] {
                    [p] => {
                        let ks = all(p, l.len())?;
                        if p.one {
                            Ok(l[ks[0]].clone())
                        } else {
                            Ok(list(ks.into_iter().map(|k| l[k].clone()).collect()))
                        }
                    }
                    _ => Err(format!("{}: a list takes one position", what)),
                },
                None => Err(format!("{} can't be indexed", show(v))),
            },
        }
    }

    /// name(i, j) = value (from 1) or name[i, j] = value (from 0)
    pub(crate) fn set_index(
        &mut self,
        name: &str,
        idx: &[Node],
        zero: bool,
        value: &Node,
    ) -> R<Output> {
        let v = self.eval(value)?;
        // inside a loop, V(i) = number for a position inside V: change that entry and go on
        if !zero && matches!(v, Expr::Num(_)) && self.quick() {
            if let Some(o) = self.set_quick(name, idx, &v) {
                return Ok(o);
            }
        }
        let has = self
            .vars
            .get(name)
            .filter(|_| !self.hidden.iter().any(|h| h == name))
            .is_some_and(|c| !matches!(c, Expr::Sym(s) if s == name));
        let what = if zero {
            format!("{}[...]", name)
        } else {
            format!("{}(...)", name)
        };
        let dims = match self.vars.get(name) {
            Some(c) if has => Self::end_dims(c, idx.len()),
            _ => Self::end_dims(&Expr::Matrix(vec![]), idx.len()),
        };
        let ps = self.positions(idx, &dims, zero, &what)?;
        if ps.iter().any(|p| p.ks.iter().any(|&k| k < 0)) {
            return Err(format!(
                "{}: positions start at {}",
                what,
                if zero { 0 } else { 1 }
            ));
        }
        if ps.iter().any(|p| p.ks.iter().any(|&k| k > 10_000_000)) {
            return Err(format!("{}: position too large", what));
        }
        // one entry changed in place: w(k) = x costs the same for a long vector as for a short one
        let v = if has && !is_empty_matrix(&v) {
            match self.set_in_place(name, &ps, v, &what)? {
                Ok(o) => return Ok(o),
                Err(v) => v,
            }
        } else {
            v
        };
        let cur = match self.vars.get(name) {
            Some(c) if has => c.clone(),
            _ => Expr::Matrix(vec![]),
        };
        if is_empty_matrix(&v) && !is_empty_matrix(&cur) {
            let new = remove_positions(cur, &ps, &what)?;
            self.set(name, new.clone());
            return Ok(Output::Value(new));
        }
        if ps.iter().any(|p| !p.one) {
            let new = set_slice(cur, &ps, v, name, &what)?;
            self.set(name, new.clone());
            return Ok(Output::Value(new));
        }
        let ks: Vec<i128> = ps.iter().map(|p| p.ks[0]).collect();
        if ks.iter().any(|&k| k < 0) {
            return Err(format!(
                "{}: positions start at {}",
                what,
                if zero { 0 } else { 1 }
            ));
        }
        let ks: Vec<usize> = ks.into_iter().map(|k| k as usize).collect();
        if ks.iter().any(|&k| k > 10_000_000) {
            return Err(format!("{}: position too large", what));
        }
        let new = if let Some(l) = as_list(&cur) {
            let mut l = l.clone();
            match ks[..] {
                [k] => {
                    while l.len() <= k {
                        l.push(Expr::zero());
                    }
                    l[k] = v;
                }
                _ => return Err(format!("{}: a list takes one position", what)),
            }
            list(l)
        } else {
            match cur {
                Expr::Matrix(mut m) => {
                    let (r, c) = (m.len(), m.first().map_or(0, |x| x.len()));
                    match ks[..] {
                        [k] if r <= 1 || c == 1 && r > 1 => {
                            if !element_ok(&v) {
                                return Err(format!("{}: an entry must be a single value", what));
                            }
                            if r > 1 {
                                // a column
                                while m.len() <= k {
                                    m.push(vec![Expr::zero()]);
                                }
                                m[k][0] = v;
                            } else {
                                if m.is_empty() {
                                    m.push(vec![]);
                                }
                                while m[0].len() <= k {
                                    m[0].push(Expr::zero());
                                }
                                m[0][k] = v;
                            }
                        }
                        [k] => {
                            // a whole row
                            let row = match v {
                                Expr::Matrix(x) if x.len() == 1 && x[0].len() == c => x[0].clone(),
                                _ => {
                                    return Err(format!(
                                        "{}: a row of {} needs {} values",
                                        what, name, c
                                    ));
                                }
                            };
                            while m.len() <= k {
                                m.push(vec![Expr::zero(); c]);
                            }
                            m[k] = row;
                        }
                        [i, j] => {
                            if !element_ok(&v) {
                                return Err(format!("{}: an entry must be a single value", what));
                            }
                            let cols = c.max(j + 1);
                            for row in m.iter_mut() {
                                row.resize(cols, Expr::zero());
                            }
                            while m.len() <= i {
                                m.push(vec![Expr::zero(); cols]);
                            }
                            m[i][j] = v;
                        }
                        _ => return Err(format!("{}: use one or two positions", what)),
                    }
                    Expr::Matrix(m)
                }
                other if other.is_scalar() && ks.iter().all(|&k| k == 0) => v,
                other => {
                    return Err(format!(
                        "{} can't be changed by position ({})",
                        name,
                        show(&other)
                    ));
                }
            }
        };
        self.set(name, new.clone());
        Ok(Output::Value(new))
    }

    /// x(k) = v or A(i, j) = v on an existing vector, matrix or list, changed where it
    /// is stored; gives the value back (Err) when the change needs the general way
    fn set_in_place(
        &mut self,
        name: &str,
        ps: &[Pick],
        v: Expr,
        what: &str,
    ) -> R<Result<Output, Expr>> {
        if ps.iter().any(|p| !p.one) {
            return Ok(Err(v));
        }
        let ks: Vec<usize> = ps.iter().map(|p| p.ks[0] as usize).collect();
        let Some(slot) = self.vars.get_mut(name) else {
            return Ok(Err(v));
        };
        match slot {
            Expr::Obj(rc) if matches!(**rc, Obj::List(_)) => {
                let [k] = ks[..] else {
                    return Err(format!("{}: a list takes one position", what));
                };
                if let Obj::List(l) = Rc::make_mut(rc) {
                    while l.len() <= k {
                        l.push(Expr::zero());
                    }
                    l[k] = v;
                }
            }
            Expr::Matrix(m) if !m.is_empty() => {
                let (r, c) = (m.len(), m[0].len());
                if !element_ok(&v) {
                    return Ok(Err(v));
                }
                match ks[..] {
                    [k] if r == 1 => {
                        while m[0].len() <= k {
                            m[0].push(Expr::zero());
                        }
                        m[0][k] = v;
                    }
                    [k] if c == 1 => {
                        while m.len() <= k {
                            m.push(vec![Expr::zero()]);
                        }
                        m[k][0] = v;
                    }
                    [i, j] if i < r && j < c => m[i][j] = v,
                    _ => return Ok(Err(v)),
                }
            }
            _ => return Ok(Err(v)),
        }
        Ok(Ok(if self.quiet_stmt {
            Output::Nothing
        } else {
            Output::Value(self.vars[name].clone())
        }))
    }

    /// p.mass = value (and a.b.c = value): makes or updates a record
    pub(crate) fn set_field(&mut self, path: &str, v: Expr) -> R<Output> {
        let parts: Vec<&str> = path.split('.').collect();
        let base = parts[0];
        let cur = self
            .vars
            .get(base)
            .cloned()
            .filter(|c| !matches!(c, Expr::Sym(s) if s == base));
        fn put(cur: Option<&Expr>, keys: &[&str], v: Expr, at: &str) -> R<Expr> {
            let mut fields = match cur {
                None => vec![],
                Some(e) => match as_record(e) {
                    Some(r) => r.clone(),
                    None => return Err(format!("{} is not a record", at)),
                },
            };
            let k = keys[0];
            let pos = fields.iter().position(|(n, _)| n == k);
            let inner = if keys.len() == 1 {
                v
            } else {
                put(
                    pos.map(|p| &fields[p].1),
                    &keys[1..],
                    v,
                    &format!("{}.{}", at, k),
                )?
            };
            match pos {
                Some(p) => fields[p].1 = inner,
                None => fields.push((k.to_string(), inner)),
            }
            Ok(record(fields))
        }
        let new = put(cur.as_ref(), &parts[1..], v, base)?;
        self.set(base, new.clone());
        Ok(Output::Value(new))
    }

    /// p.mass for a record p (None when the name is not a field path)
    pub(crate) fn get_field(&self, path: &str) -> Option<R<Expr>> {
        let mut parts = path.split('.');
        let base = parts.next()?;
        let mut cur = self.vars.get(base)?.clone();
        as_record(&cur)?;
        let mut at = base.to_string();
        for k in parts {
            let next = match as_record(&cur) {
                Some(r) => r.iter().find(|(n, _)| n == k).map(|(_, x)| x.clone()),
                None => return Some(Err(format!("{} is not a record", at))),
            };
            cur = match next {
                Some(x) => x,
                None => return Some(Err(format!("{} has no field {}", at, k))),
            };
            at = format!("{}.{}", at, k);
        }
        Some(Ok(cur))
    }

    /// apply a function (by name) to one value
    fn apply_named(&mut self, f: &Node, x: Expr) -> R<Expr> {
        let name = match f {
            Node::Ident(n) | Node::Str(n) => n.clone(),
            _ => return Err("map and filter take a function name, such as map(f, L)".into()),
        };
        let tmp = "__item";
        let saved = self.vars.insert(tmp.into(), x);
        let r = self.eval(&Node::Call(name, vec![Node::Ident(tmp.into())]));
        match saved {
            Some(v) => self.vars.insert(tmp.into(), v),
            None => self.vars.remove(tmp),
        };
        r
    }

    fn items_of(&self, v: &Expr, f: &str) -> R<Vec<Expr>> {
        if let Some(l) = as_list(v) {
            return Ok(l.clone());
        }
        match v {
            Expr::Matrix(m) => Ok(m.iter().flatten().cloned().collect()),
            Expr::Str(s) => Ok(s.chars().map(|c| Expr::Str(c.to_string())).collect()),
            _ => Err(format!("{} needs a list or a vector, got {}", f, show(v))),
        }
    }

    /// Language functions: print, strings, lists, records. None when `f` is not one of them.
    pub(crate) fn lang_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        let names = [
            "print",
            "disp",
            "str",
            "num",
            "uppercase",
            "lowercase",
            "split",
            "join",
            "replace",
            "contains",
            "trim",
            "format",
            "list",
            "append",
            "concat",
            "map",
            "filter",
            "fields",
            "has",
            "reverse",
            "length",
            "find",
        ];
        if !names.contains(&f) {
            return None;
        }
        Some(self.lang_call_inner(f, args))
    }

    fn lang_call_inner(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        let mut vals = vec![];
        let lazy = matches!(f, "map" | "filter");
        for (k, a) in args.iter().enumerate() {
            if lazy && k == 0 {
                vals.push(Expr::Bool(true));
                continue;
            }
            vals.push(self.eval(a)?);
        }
        let n = |k: usize| -> R<()> {
            if vals.len() == k {
                Ok(())
            } else {
                Err(format!(
                    "{} takes {} argument{}",
                    f,
                    k,
                    if k == 1 { "" } else { "s" }
                ))
            }
        };
        let text = |v: &Expr, what: &str| -> R<String> {
            match v {
                Expr::Str(s) => Ok(s.clone()),
                other => Err(format!("{}: {} is not a string", what, show(other))),
            }
        };
        match f {
            "print" | "disp" => {
                // numbers as the calc setting shows them: 7/30 is 0.2333... with calc = "eval"
                let t = vals
                    .iter()
                    .map(|v| show(&self.digits(v)))
                    .collect::<Vec<_>>()
                    .join(" ");
                self.emit_text(t);
                Ok(Expr::Obj(Rc::new(Obj::List(vec![]))))
            }
            "str" => {
                n(1)?;
                Ok(Expr::Str(show(&vals[0])))
            }
            "num" => {
                n(1)?;
                let s = text(&vals[0], "num")?;
                let stmts =
                    crate::parser::parse(&s).map_err(|e| format!("num(\"{}\"): {}", s, e))?;
                match &stmts[..] {
                    [Stmt::Expr(node)] => {
                        let v = self.eval(node)?;
                        if v.is_number() {
                            Ok(v)
                        } else {
                            Err(format!("num(\"{}\"): not a number", s))
                        }
                    }
                    _ => Err(format!("num(\"{}\"): not a number", s)),
                }
            }
            "uppercase" | "lowercase" | "trim" => {
                n(1)?;
                let s = text(&vals[0], f)?;
                Ok(Expr::Str(match f {
                    "uppercase" => s.to_uppercase(),
                    "lowercase" => s.to_lowercase(),
                    _ => s.trim().to_string(),
                }))
            }
            "split" => {
                if vals.is_empty() || vals.len() > 2 {
                    return Err("split(s) or split(s, separator)".into());
                }
                let s = text(&vals[0], "split")?;
                let parts: Vec<Expr> = match vals.get(1) {
                    Some(sep) => {
                        let sep = text(sep, "split")?;
                        if sep.is_empty() {
                            s.chars().map(|c| Expr::Str(c.to_string())).collect()
                        } else {
                            s.split(sep.as_str()).map(|p| Expr::Str(p.into())).collect()
                        }
                    }
                    None => s.split_whitespace().map(|p| Expr::Str(p.into())).collect(),
                };
                Ok(list(parts))
            }
            "join" => {
                if vals.is_empty() || vals.len() > 2 {
                    return Err("join(list) or join(list, separator)".into());
                }
                let sep = match vals.get(1) {
                    Some(s) => text(s, "join")?,
                    None => String::new(),
                };
                let items = self.items_of(&vals[0], "join")?;
                Ok(Expr::Str(
                    items.iter().map(show).collect::<Vec<_>>().join(&sep),
                ))
            }
            "replace" => {
                n(3)?;
                let (s, a, b) = (text(&vals[0], f)?, text(&vals[1], f)?, text(&vals[2], f)?);
                if a.is_empty() {
                    return Err("replace: the text to replace is empty".into());
                }
                Ok(Expr::Str(s.replace(&a, &b)))
            }
            "contains" => {
                n(2)?;
                if let Expr::Str(s) = &vals[0] {
                    return Ok(Expr::Bool(s.contains(&text(&vals[1], f)?)));
                }
                let items = self.items_of(&vals[0], f)?;
                Ok(Expr::Bool(items.contains(&vals[1])))
            }
            "format" => {
                let t = text(vals.first().ok_or("format(text, values...)")?, f)?;
                let mut out = String::new();
                let mut rest = vals[1..].iter();
                let mut parts = t.split("{}");
                out.push_str(parts.next().unwrap_or(""));
                for p in parts {
                    let v = rest.next().ok_or("format: more {} than values")?;
                    out.push_str(&show(v));
                    out.push_str(p);
                }
                if rest.next().is_some() {
                    return Err("format: more values than {}".into());
                }
                Ok(Expr::Str(out))
            }
            "list" => {
                if vals.len() == 1 {
                    if let Expr::Matrix(_) | Expr::Str(_) = &vals[0] {
                        return Ok(list(self.items_of(&vals[0], f)?));
                    }
                }
                Ok(list(vals))
            }
            "append" => {
                if vals.len() < 2 {
                    return Err("append(list, value, ...)".into());
                }
                let mut l = match as_list(&vals[0]) {
                    Some(l) => l.clone(),
                    None => {
                        if let Expr::Matrix(m) = &vals[0] {
                            if m.len() <= 1 {
                                let mut row = m.first().cloned().unwrap_or_default();
                                for v in &vals[1..] {
                                    if !element_ok(v) {
                                        return Err("append: a vector takes single values".into());
                                    }
                                    row.push(v.clone());
                                }
                                return Ok(Expr::Matrix(vec![row]));
                            }
                        }
                        return Err(format!("append needs a list, got {}", show(&vals[0])));
                    }
                };
                l.extend(vals[1..].iter().cloned());
                Ok(list(l))
            }
            "concat" => {
                if vals.iter().all(|v| matches!(v, Expr::Str(_))) {
                    return Ok(Expr::Str(vals.iter().map(show).collect()));
                }
                let mut l = vec![];
                for v in &vals {
                    l.extend(self.items_of(v, f)?);
                }
                Ok(list(l))
            }
            "find" => {
                n(1)?;
                // positions (from 1) of the entries that are true or not zero
                let items = vector_items(&vals[0]).ok_or_else(|| {
                    format!("find takes a vector or a list, got {}", show(&vals[0]))
                })?;
                let mut ks = vec![];
                for (k, x) in items.iter().enumerate() {
                    if crate::eval::truthy(x)? {
                        ks.push(Expr::int(k as i128 + 1));
                    }
                }
                Ok(Expr::Matrix(vec![ks]))
            }
            "reverse" => {
                n(1)?;
                match &vals[0] {
                    Expr::Str(s) => Ok(Expr::Str(s.chars().rev().collect())),
                    Expr::Matrix(m) if m.len() == 1 => {
                        Ok(Expr::Matrix(vec![m[0].iter().rev().cloned().collect()]))
                    }
                    Expr::Matrix(m) => Ok(Expr::Matrix(m.iter().rev().cloned().collect())),
                    v => {
                        let mut l = self.items_of(v, f)?;
                        l.reverse();
                        Ok(list(l))
                    }
                }
            }
            "map" | "filter" => {
                n(2)?;
                let items = self.items_of(&vals[1], f)?;
                let mut out = vec![];
                for x in items {
                    let y = self.apply_named(&args[0], x.clone())?;
                    if f == "map" {
                        out.push(y);
                    } else if crate::eval::truthy(&y)
                        .map_err(|_| format!("filter: {} is not true or false", show(&y)))?
                    {
                        out.push(x);
                    }
                }
                // a vector stays a vector when every result is a single value
                if matches!(vals[1], Expr::Matrix(_)) && out.iter().all(element_ok) {
                    return Ok(Expr::Matrix(vec![out]));
                }
                Ok(list(out))
            }
            "fields" => {
                n(1)?;
                let r = as_record(&vals[0]).ok_or("fields needs a record")?;
                Ok(list(r.iter().map(|(k, _)| Expr::Str(k.clone())).collect()))
            }
            "has" => {
                n(2)?;
                let r = as_record(&vals[0]).ok_or("has needs a record")?;
                let k = text(&vals[1], f)?;
                Ok(Expr::Bool(r.iter().any(|(n, _)| *n == k)))
            }
            "length" => {
                n(1)?;
                let v = &vals[0];
                Ok(Expr::int(match v {
                    Expr::Str(s) => s.chars().count(),
                    Expr::Matrix(m) => {
                        let (r, c) = (m.len(), m.first().map_or(0, |x| x.len()));
                        if r == 0 || c == 0 { 0 } else { r.max(c) }
                    }
                    _ => match (as_list(v), as_record(v)) {
                        (Some(l), _) => l.len(),
                        (_, Some(r)) => r.len(),
                        _ => 1,
                    },
                } as i128))
            }
            _ => unreachable!(),
        }
    }

    /// queue the results of statements run inside blocks; see the module docs
    pub(crate) fn take_emitted(&mut self) -> Vec<(Output, Vec<Note>)> {
        std::mem::take(&mut self.emitted)
    }
}

/// every name a node uses
fn idents(n: &Node, out: &mut std::collections::BTreeSet<String>) {
    match n {
        Node::Ident(s) => {
            out.insert(s.clone());
        }
        Node::Num(_) | Node::Str(_) => {}
        Node::Neg(a) | Node::Transpose(a) => idents(a, out),
        Node::Bin(_, a, b) => {
            idents(a, out);
            idents(b, out);
        }
        Node::Range(a, s, b) => {
            idents(a, out);
            if let Some(s) = s {
                idents(s, out);
            }
            idents(b, out);
        }
        Node::Call(f, args) => {
            out.insert(f.clone());
            args.iter().for_each(|a| idents(a, out));
        }
        Node::Index(a, args) | Node::Pick(a, args) => {
            idents(a, out);
            args.iter().for_each(|a| idents(a, out));
        }
        Node::Matrix(m) => m.iter().flatten().for_each(|a| idents(a, out)),
        Node::List(l) => l.iter().for_each(|a| idents(a, out)),
        Node::Record(r) => r.iter().for_each(|(_, a)| idents(a, out)),
    }
}

/// every name the statements of a block use
fn idents_block(b: &Block, out: &mut std::collections::BTreeSet<String>) {
    for (st, _) in b {
        match st {
            Stmt::Expr(n)
            | Stmt::Assign(_, n)
            | Stmt::MultiAssign(_, n)
            | Stmt::Define(_, _, n) => idents(n, out),
            Stmt::For(_, n, b) | Stmt::While(n, b) => {
                idents(n, out);
                idents_block(b, out);
            }
            Stmt::If(branches, other) => {
                for (c, b) in branches {
                    idents(c, out);
                    idents_block(b, out);
                }
                if let Some(b) = other {
                    idents_block(b, out);
                }
            }
            Stmt::Function(_, _, _, b) => idents_block(b, out),
            Stmt::Return(Some(n)) => idents(n, out),
            Stmt::SetIndex(_, args, _, n) => {
                args.iter().for_each(|a| idents(a, out));
                idents(n, out);
            }
            Stmt::Command(..) | Stmt::Break | Stmt::Continue | Stmt::Return(None) => {}
        }
    }
}
