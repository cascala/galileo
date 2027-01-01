//! Evaluating parsed statements against a session (variables, `ans`).

use crate::build::{self, *};
use crate::calc;
use crate::expr::{Const, Expr, Func};
use crate::linalg::{self, Mat};
use crate::num::Number;
use crate::parser::{Node, Op, Stmt};
use crate::print::show;
use std::collections::BTreeMap;

pub type R<T> = Result<T, String>;

/// The value of a piece of Galileo source (for building results from text such as a polynomial)
pub fn value_of(src: &str) -> Expr {
    let mut s = Session::tidy();
    match s.run(src).pop() {
        Some(Ok(Output::Value(v))) => v,
        _ => Expr::Str(src.to_string()),
    }
}

/// An explanation of a result: plain text and Markdown
#[derive(Clone, Debug, PartialEq)]
pub struct Note {
    pub plain: String,
    pub markdown: String,
}

/// the Markdown of explanations, one paragraph each
pub fn markdown_notes(notes: &[Note]) -> String {
    notes
        .iter()
        .map(|n| n.markdown.as_str())
        .collect::<Vec<_>>()
        .join("\n\n")
}

/// explanations as `//` comment lines
pub fn comment_notes(notes: &[Note]) -> String {
    notes
        .iter()
        .flat_map(|n| n.plain.lines())
        .map(|l| {
            if l.trim().is_empty() {
                "//".to_string()
            } else {
                format!("// {}", l)
            }
        })
        .collect::<Vec<_>>()
        .join("\n")
}

/// What a statement produced
#[derive(Clone, Debug, PartialEq)]
pub enum Output {
    Value(Expr),
    /// assignments of several names, e.g. [L,U,P] = lu(A)
    Assigned(Vec<(String, Expr)>),
    Text(String),
    Nothing,
    Exit,
}

impl Output {
    pub fn render(&self) -> String {
        match self {
            Output::Value(e) => crate::print::show_value(e),
            Output::Assigned(v) => v
                .iter()
                .map(|(n, e)| format!("{} = {}", n, crate::print::show_value(e)))
                .collect::<Vec<_>>()
                .join("\n"),
            Output::Text(s) => s.clone(),
            Output::Nothing | Output::Exit => String::new(),
        }
    }
}

pub struct Session {
    pub(crate) vars: BTreeMap<String, Expr>,
    /// names that evaluate to themselves for now (plot variables, coordinates)
    pub(crate) hidden: Vec<String>,
    /// parameters of the f(x) := ... calls being worked out: their values are
    /// final, so the y in the value x = y is the caller's y, not the parameter
    pub(crate) settled: Vec<String>,
    /// parameters of the running `function` whose names also occur, with the
    /// caller's meaning, in its arguments: never put into a stored expression
    pub(crate) sealed: Vec<String>,
    /// user-defined functions: name -> (parameters, body)
    pub(crate) funcs: BTreeMap<String, (Vec<String>, Node)>,
    /// how deeply user functions are calling each other
    pub(crate) depth: usize,
    /// explanations (Markdown) for the statement being run; see [`Session::note`]
    pub(crate) notes: Vec<Note>,
    /// how many function calls are being evaluated inside each other; only
    /// the outermost call explains itself (table(factor(n), ...) explains the
    /// table, not each factorization)
    pub(crate) calls: usize,
    /// the files being loaded, innermost last (relative paths also resolve
    /// against the loading file's folder; guards against a file loading itself)
    pub(crate) loading: Vec<(String, String)>,
    /// functions defined with `function ... end`
    pub(crate) procs: BTreeMap<String, crate::lang::Proc>,
    /// results of statements inside blocks, and printed text, waiting to be shown
    pub(crate) emitted: Vec<(Output, Vec<Note>)>,
    /// how deeply blocks, loops and `function` calls are running
    pub(crate) in_block: usize,
    /// the statement being run ends in `;` (inside a block): its result is not shown
    pub(crate) quiet_stmt: bool,
    pub(crate) in_loop: usize,
    pub(crate) in_proc: usize,
    /// inside the argument of eval(...): a sum with no closed form may give its number
    pub(crate) in_eval: usize,
    /// inside eval_hidden: a loop whose variables grow past this many terms stops
    /// (a loop over a variable without a value can double its formula every round)
    pub(crate) grow_limit: Option<usize>,
    /// with calc = "simplify", leave results as the arithmetic gives them
    /// instead of in simplify's form (used by tests of the arithmetic itself)
    pub(crate) tidy_only: bool,
    /// the coefficients of the last fit, in the order of its note, for [a, b] = fit(...)
    pub(crate) fit_coefs: Vec<(String, Expr)>,
    /// fitted formulas and their named coefficients, newest last
    pub(crate) fits: Vec<(Expr, Vec<(String, Expr)>)>,
}

impl Default for Session {
    fn default() -> Self {
        Self::new()
    }
}

pub(crate) fn builtins() -> BTreeMap<String, Expr> {
    let mut v = BTreeMap::new();
    v.insert("pi".into(), Expr::Const(Const::Pi));
    v.insert("e".into(), Expr::Const(Const::E));
    v.insert("eulergamma".into(), Expr::Const(Const::EulerGamma));
    v.insert("catalan".into(), Expr::Const(Const::Catalan));
    v.insert("i".into(), Expr::Const(Const::I));
    v.insert("j".into(), Expr::Const(Const::I));
    v.insert("true".into(), Expr::Bool(true));
    v.insert("false".into(), Expr::Bool(false));
    // a missing value: what read makes of an empty or NA cell, and how it prints
    v.insert("NaN".into(), Expr::float(f64::NAN));
    // a float that overflowed (1e308*10) prints as Inf and reads back as the same float
    v.insert("Inf".into(), Expr::float(f64::INFINITY));
    v.insert("explain".into(), explain_default());
    v.insert("calc".into(), Expr::Str("simplify".into()));
    v
}

/// whether a variable still holds its built-in value (NaN counts as itself here)
pub(crate) fn same_builtin(b: Option<&Expr>, v: &Expr) -> bool {
    let nan = |e: &Expr| matches!(e, Expr::Num(n) if !n.is_exact() && n.to_f64().is_nan());
    match b {
        Some(x) => x == v || (nan(x) && nan(v)),
        None => false,
    }
}

/// The levels of the `explain` setting, from least to most
pub const EXPLAIN_LEVELS: [&str; 3] = ["off", "brief", "teach"];

/// Checks a value for `explain`: one of the strings "off", "brief" or "teach"
pub fn check_explain(v: &Expr) -> Result<(), String> {
    match v {
        Expr::Str(s) if EXPLAIN_LEVELS.contains(&s.as_str()) => Ok(()),
        Expr::Bool(b) => Err(format!(
            "explain is a level: use explain = \"{}\" (the levels are \"off\", \"brief\" and \"teach\")",
            if *b { "brief" } else { "off" }
        )),
        _ => Err(format!(
            "explain is \"off\", \"brief\" or \"teach\", not {}",
            crate::print::show(v)
        )),
    }
}

/// `explain` starts at "brief", or at the level the environment variable
/// GALILEO_EXPLAIN names ("off", "brief" or "teach")
fn explain_default() -> Expr {
    let level = match std::env::var("GALILEO_EXPLAIN") {
        Ok(v) if !v.trim().is_empty() => {
            let v = v.trim().to_ascii_lowercase();
            if EXPLAIN_LEVELS.contains(&v.as_str()) {
                v
            } else {
                eprintln!(
                    "galileo: GALILEO_EXPLAIN is off, brief or teach, not {}; using brief",
                    v
                );
                "brief".into()
            }
        }
        _ => "brief".into(),
    };
    Expr::Str(level)
}

/// the first sentence of a text
fn first_sentence(s: &str) -> &str {
    let b = s.as_bytes();
    for i in 0..b.len() {
        if b[i] == b'.' && (i + 1 == b.len() || b[i + 1] == b' ') {
            return &s[..=i];
        }
    }
    s
}

impl Session {
    /// A session whose results are worked out as the arithmetic gives them,
    /// without being put in simplify's form (for tests of the arithmetic)
    pub fn tidy() -> Session {
        let mut s = Session::new();
        s.tidy_only = true;
        s
    }

    /// the calc setting: "off", "simplify" or "eval"
    pub(crate) fn calc_mode(&self) -> &str {
        match self.vars.get("calc") {
            Some(Expr::Str(m)) => m.as_str(),
            _ => "simplify",
        }
    }

    /// a number as calc = "eval" shows it: fractions, roots and constants in digits
    /// (whole numbers stay whole); unchanged with the other settings or with letters in it
    pub(crate) fn digits(&self, e: &Expr) -> Expr {
        if self.calc_mode() == "eval" && e.symbols().is_empty() && needs_digits(e) {
            eval_num(e)
        } else {
            e.clone()
        }
    }

    /// A top-level result as the calc setting shows it: with "simplify",
    /// arithmetic is put in simplify's form (x = 3; x + 7 is 10); with "eval",
    /// any result with fractions, roots or constants is given in digits
    fn finish(&mut self, n: &Node, v: Expr) -> Expr {
        if self.in_loop > 0 || self.in_proc > 0 {
            return v;
        }
        match self.calc_mode() {
            "simplify"
                if !self.tidy_only
                    && (is_arithmetic(n, self) || self.user_value(n, &v))
                    && (v.is_scalar() || matches!(v, Expr::Matrix(_)))
                    && !crate::units::has_units(&v) =>
            {
                calc::simplify_target(&v)
            }
            "eval" => {
                // a quantity with a root or a constant in it, (355/sqrt(3)) MPa: digits, same units
                if crate::units::has_units(&v)
                    && v.symbols()
                        .iter()
                        .all(|s| crate::units::unit_name(s).is_some())
                {
                    if let Some((c, u)) = crate::units::split(&v) {
                        if !crate::units::has_units(&c) && irrational(&c) {
                            return crate::build::mul2(eval_num(&c), crate::units::expr_of(&u));
                        }
                        // a fraction, (25/974) mol: digits
                        if matches!(&c, Expr::Num(n) if n.is_exact() && !n.is_integer()) {
                            return crate::build::mul2(
                                crate::units::decimal(c),
                                crate::units::expr_of(&u),
                            );
                        }
                    }
                }
                if !v.symbols().is_empty() {
                    // a result with letters is shown as calc = "simplify" shows it:
                    // formulas stay exact, numbers come out in digits
                    if !self.tidy_only
                        && is_arithmetic(n, self)
                        && (v.is_scalar() || matches!(v, Expr::Matrix(_)))
                        && !crate::units::has_units(&v)
                    {
                        calc::simplify_target(&v)
                    } else {
                        v
                    }
                } else if needs_digits(&v) {
                    eval_num(&v)
                } else {
                    v
                }
            }
            _ => v,
        }
    }

    /// a user function called with values: a result without letters is a number
    /// (or matrix of numbers), put in simplify's form like typed arithmetic
    fn user_value(&self, n: &Node, v: &Expr) -> bool {
        matches!(n, Node::Call(f, _) if self.funcs.contains_key(f)) && v.symbols().is_empty()
    }

    pub fn new() -> Session {
        crate::assume::clear();
        Session {
            vars: builtins(),
            hidden: vec![],
            settled: vec![],
            sealed: vec![],
            funcs: BTreeMap::new(),
            depth: 0,
            notes: vec![],
            calls: 0,
            loading: vec![],
            procs: BTreeMap::new(),
            emitted: vec![],
            in_block: 0,
            quiet_stmt: false,
            in_loop: 0,
            in_proc: 0,
            in_eval: 0,
            grow_limit: None,
            tidy_only: false,
            fit_coefs: vec![],
            fits: vec![],
        }
    }

    /// names the user defined
    pub fn variable_names(&self) -> Vec<String> {
        let b = builtins();
        self.vars
            .iter()
            .filter(|(k, v)| !same_builtin(b.get(*k), v))
            .map(|(k, _)| k.clone())
            .collect()
    }

    pub fn get(&self, name: &str) -> Option<&Expr> {
        self.vars.get(name)
    }
    pub fn set(&mut self, name: &str, v: Expr) {
        // an existing variable is overwritten in place (no new key each round of a loop)
        match self.vars.get_mut(name) {
            Some(slot) => *slot = v,
            None => {
                self.vars.insert(name.to_string(), v);
            }
        }
    }

    /// The level of the `explain` setting: "off", "brief" or "teach"
    pub fn explain_level(&self) -> &str {
        match self.vars.get("explain") {
            Some(Expr::Str(s)) if EXPLAIN_LEVELS.contains(&s.as_str()) => s,
            _ => "brief",
        }
    }

    /// Whether commands explain their results (explain is "brief" or "teach")
    pub fn explaining(&self) -> bool {
        self.explain_level() != "off"
    }

    /// Whether commands teach: explain = "teach" walks through the method with the
    /// numbers of this run (commands without a teaching note give their brief one)
    pub fn teaching(&self) -> bool {
        self.explain_level() == "teach"
    }

    /// Adds an explanation (Markdown) to the statement being run. Results stay
    /// plain Galileo values; explanations are shown apart from them.
    pub(crate) fn note(&mut self, md: impl Into<String>) {
        let md = md.into();
        self.note2(md.replace('`', ""), md);
    }

    /// An explanation with separate plain-text and Markdown forms
    pub(crate) fn note2(&mut self, plain: String, markdown: String) {
        if self.explaining()
            && self.calls <= 1
            && !markdown.trim().is_empty()
            && !self.notes.iter().any(|n| n.markdown == markdown)
        {
            self.notes.push(Note { plain, markdown });
        }
    }

    /// Run one statement; returns its result and its explanations
    pub fn exec_notes(&mut self, st: &Stmt) -> (R<Output>, Vec<Note>) {
        self.notes.clear();
        self.calls = 0;
        let r = self.exec(st).map_err(|e| shorten_error(&e));
        if r.is_ok() && self.notes.is_empty() && self.explaining() {
            // every command explains itself at least by what it computes
            let call = match st {
                Stmt::Expr(Node::Call(f, _)) | Stmt::Assign(_, Node::Call(f, _)) => {
                    Some(f.as_str())
                }
                _ => None,
            };
            if let Some((f, e)) = call.and_then(|f| crate::help::entry(f).map(|e| (f, e))) {
                if !self.funcs.contains_key(f) && !self.funcs.contains_key(e.name) {
                    let s = if self.teaching() {
                        e.description.to_string()
                    } else {
                        first_sentence(e.description).to_string()
                    };
                    if f == e.name {
                        self.note(format!("`{}`: {}", f, s));
                    } else {
                        self.note(format!("`{}` (see `{}`): {}", f, e.name, s));
                    }
                }
            }
        }
        (r, std::mem::take(&mut self.notes))
    }

    /// Run source text; one output (or error) per statement
    pub fn run(&mut self, src: &str) -> Vec<R<Output>> {
        self.run_all(src, false)
            .into_iter()
            .map(|(r, _, _)| r)
            .collect()
    }

    /// Run source text; each result comes with whether it should be hidden
    /// (the statement ended in `;`). Stops at the first error.
    pub fn run_quiet(&mut self, src: &str) -> Vec<(R<Output>, bool)> {
        self.run_notes(src)
            .into_iter()
            .map(|(r, q, _)| (r, q))
            .collect()
    }

    /// Run source text: (result, hidden by `;`, explanations) per statement.
    /// Stops at the first error.
    pub fn run_notes(&mut self, src: &str) -> Vec<(R<Output>, bool, Vec<Note>)> {
        self.run_all(src, true)
    }

    /// Run source text, stopping at `exit` and (when `stop_on_error`) at the first error
    pub fn run_all(&mut self, src: &str, stop_on_error: bool) -> Vec<(R<Output>, bool, Vec<Note>)> {
        match crate::parser::parse_quiet(src) {
            Err(e) => {
                // name every slip in the input at once, so a cell is fixed in one go
                let all = crate::parser::syntax_errors(src);
                let e = if all.len() > 1 {
                    all.iter()
                        .map(|e| e.to_string())
                        .collect::<Vec<_>>()
                        .join("\n\n")
                } else {
                    e
                };
                vec![(Err(format!("parse error: {}", e)), false, vec![])]
            }
            Ok(stmts) => {
                let mut out = vec![];
                let later: Vec<Option<String>> = stmts
                    .iter()
                    .map(|(s, _)| match s {
                        Stmt::Expr(n) | Stmt::Assign(_, n) => Some(crate::parser::source(n)),
                        _ => None,
                    })
                    .collect();
                for (k, (s, quiet)) in stmts.into_iter().enumerate() {
                    if let Some(file) = script_file(&s) {
                        // a script's statements show their results as if typed here
                        let res = self.load_file(file);
                        let stop = res.last().is_some_and(|(r, _, _)| {
                            matches!(r, Ok(Output::Exit)) || (stop_on_error && r.is_err())
                        });
                        out.extend(res.into_iter().map(|(r, q, n)| (r, q || quiet, n)));
                        if stop {
                            break;
                        }
                        continue;
                    }
                    let (r, mut notes) = self.exec_notes(&s);
                    if r.is_ok() {
                        if let Some(n) = self.dropped_plot_copy(&s, quiet, &later[k + 1..]) {
                            notes.push(Note {
                                plain: n.clone(),
                                markdown: n,
                            });
                        }
                    }
                    let stop = matches!(r, Ok(Output::Exit)) || (stop_on_error && r.is_err());
                    for (o, n) in self.take_emitted() {
                        out.push((Ok(o), false, n));
                    }
                    out.push((r, quiet, notes));
                    if stop {
                        break;
                    }
                }
                out
            }
        }
    }

    /// title(p, "...") (or legend, labels, window, ...) gives a new plot and leaves p as it
    /// was: a note when that copy is dropped, either hidden by `;` or followed by a later
    /// statement that uses p again, which still has no title
    fn dropped_plot_copy(&self, s: &Stmt, quiet: bool, later: &[Option<String>]) -> Option<String> {
        let Stmt::Expr(Node::Call(f, args)) = s else {
            return None;
        };
        let Some(Node::Ident(p)) = args.first() else {
            return None;
        };
        let copy = [
            "title", "xlabel", "ylabel", "zlabel", "labels", "legend", "window", "logx", "logy",
            "sketch",
        ];
        if !copy.contains(&f.as_str())
            || !self.vars.contains_key(p)
            || self.funcs.contains_key(f)
            || self.procs.contains_key(f)
        {
            return None;
        }
        let uses = |src: &str| {
            src.split(|c: char| !(c.is_alphanumeric() || c == '_'))
                .any(|w| w == p)
        };
        if !quiet && !later.iter().flatten().any(|src| uses(src)) {
            return None;
        }
        Some(format!(
            "{f} gives a new plot and leaves {p} unchanged, so {p} still has no {what}. Assign the copy: {p} = {f}({p}, ...); or nest the calls: title(legend(show(p1, p2), \"a\", \"b\"), \"Title\").",
            what = match f.as_str() {
                "title" => "title",
                "legend" => "legend names",
                "window" => "new window",
                "sketch" => "drawing style",
                "logx" | "logy" => "log axis",
                _ => "axis labels",
            }
        ))
    }

    /// Run a script file, statement by statement, as if its lines were typed in:
    /// (result, hidden by `;`, explanations) per statement. Stops at the first
    /// error, which names the file and line (`file.gg:12: ...`). The name may be
    /// quoted, and `.gg` is added when the name has no extension and no such file
    /// exists. Relative names are tried against the current folder, then against
    /// the folder of the file doing the loading.
    pub fn load_file(&mut self, name: &str) -> Vec<(R<Output>, bool, Vec<Note>)> {
        let err = |e: String| vec![(Err(e), false, vec![])];
        let path = match self.find_script(name) {
            Some(p) => p,
            None => return err(format!("load {}: no such file", unquote(name))),
        };
        let full = crate::vfs::full(&path);
        if self.loading.len() >= 32 || self.loading.iter().any(|(_, f)| *f == full) {
            return err(format!("load {}: the file loads itself", path));
        }
        let src = match crate::vfs::read(&path) {
            Ok(b) => String::from_utf8_lossy(&b).into_owned(),
            Err(e) => return err(format!("load {}", e)),
        };
        let shown = unquote(name).to_string();
        self.loading.push((path, full));
        let mut out = vec![];
        'chunks: for (line, chunk) in crate::parser::statement_chunks(&src) {
            let at = |e: String| {
                // a nested file's error already says where it happened
                if e.starts_with("load ") || e.contains(".gg:") {
                    e
                } else {
                    format!("{}:{}: {}", shown, line, e)
                }
            };
            let stmts = match crate::parser::parse_located(&chunk) {
                Ok(s) => s,
                Err(e) => {
                    // the line in the file, not in the piece
                    let line = line + e.line - 1;
                    let e = format!("{}:{}: parse error: {}", shown, line, e.body());
                    out.push((Err(e), false, vec![]));
                    break;
                }
            };
            for (s, quiet) in stmts {
                let res = match script_file(&s) {
                    Some(f) => self.load_file(f),
                    None => {
                        let (r, n) = self.exec_notes(&s);
                        let mut v: Vec<_> = self
                            .take_emitted()
                            .into_iter()
                            .map(|(o, n)| (Ok(o), false, n))
                            .collect();
                        v.push((r, quiet, n));
                        v
                    }
                };
                for (r, q, n) in res {
                    let stop = matches!(r, Ok(Output::Exit)) || r.is_err();
                    out.push((r.map_err(at), q || quiet, n));
                    if stop {
                        break 'chunks;
                    }
                }
            }
        }
        self.loading.pop();
        out
    }

    /// Where a script name points: the name as given, then with `.gg` added,
    /// each against the current folder and then the loading file's folder
    fn find_script(&self, name: &str) -> Option<String> {
        let name = unquote(name);
        let mut names = vec![name.to_string()];
        let base = name.rsplit('/').next().unwrap_or(name);
        if !base.contains('.') {
            names.push(format!("{}.gg", name));
        }
        let mut bases = vec![String::new()];
        if let Some((f, _)) = self.loading.last() {
            let d = crate::vfs::dir_of(f);
            if !d.is_empty() {
                bases.push(d);
            }
        }
        for b in &bases {
            for n in &names {
                let p = crate::vfs::join(b, n);
                if crate::vfs::is_file(&p) {
                    return Some(p);
                }
            }
        }
        None
    }

    /// Run source text and render it like the REPL does: results, then their
    /// explanations as `//` comments (so the whole output is Galileo source)
    pub fn run_to_string(&mut self, src: &str) -> String {
        self.render_run(src, true)
    }

    /// Results only, as text (no explanations)
    pub fn run_values(&mut self, src: &str) -> String {
        self.render_run(src, false)
    }

    fn render_run(&mut self, src: &str, with_notes: bool) -> String {
        let mut out = vec![];
        for (r, quiet, notes) in self.run_all(src, false) {
            match r {
                Ok(o) => {
                    let _ = quiet;
                    out.push(o.render());
                    if with_notes {
                        out.push(comment_notes(&notes));
                    }
                }
                Err(e) => out.push(format!("Error: {}", e)),
            }
        }
        out.into_iter()
            .filter(|s| !s.is_empty())
            .collect::<Vec<_>>()
            .join("\n")
    }

    pub fn exec(&mut self, s: &Stmt) -> R<Output> {
        match s {
            Stmt::For(..)
            | Stmt::While(..)
            | Stmt::If(..)
            | Stmt::Function(..)
            | Stmt::Break
            | Stmt::Continue
            | Stmt::Return(_) => self.exec_block_stmt(s),
            Stmt::SetIndex(name, idx, zero, v) => self.set_index(name, idx, *zero, v),
            Stmt::Assign(name, _)
                if name.contains('.')
                    && !self.is_field_path(name)
                    && !self.vars.contains_key(name)
                    && self
                        .vars
                        .get(name.split('.').next().unwrap_or(""))
                        .is_some_and(|v| !matches!(v, Expr::Sym(_))) =>
            {
                Err(format!(
                    "{} is not a record",
                    name.split('.').next().unwrap_or("")
                ))
            }
            Stmt::Assign(name, n) if name.contains('.') && self.is_field_path(name) => {
                let v = self.eval(n)?;
                // const.G = 1 changes one constant and keeps the others
                if name.split('.').next() == Some("const") && !self.vars.contains_key("const") {
                    let all = crate::units::CONSTANTS
                        .iter()
                        .filter_map(|c| crate::units::constant(c.0).map(|x| (c.0.to_string(), x)))
                        .collect();
                    self.vars.insert("const".into(), crate::lang::record(all));
                    self.set_field(name, v.clone())?;
                    return Ok(Output::Value(v));
                }
                self.set_field(name, v)
            }
            Stmt::Define(name, params, body) if self.define_is_assignment(name, params) => {
                let idx: Vec<Node> = params.iter().map(|p| Node::Ident(p.clone())).collect();
                self.set_index(name, &idx, false, body)
            }
            Stmt::Expr(Node::Call(f, args)) if f == "print" || f == "disp" => {
                self.lang_call(f, args).unwrap()?;
                Ok(Output::Nothing)
            }
            Stmt::Expr(Node::Call(f, args))
                if f == "seed" && !self.funcs.contains_key(f) && !self.procs.contains_key(f) =>
            {
                self.command_call(f, args)?;
                Ok(Output::Nothing)
            }
            // clear(x, f): forget these variables and functions, keep the rest
            Stmt::Expr(Node::Call(f, args))
                if f == "clear"
                    && !args.is_empty()
                    && args.iter().all(|a| matches!(a, Node::Ident(_))) =>
            {
                for a in args {
                    if let Node::Ident(n) = a {
                        if ["calc", "explain", "pi", "e", "i", "inf", "NaN", "Inf"]
                            .contains(&n.as_str())
                        {
                            return Err(format!("clear: {} can't be cleared", n));
                        }
                        let had = self.vars.remove(n).is_some()
                            | self.funcs.remove(n).is_some()
                            | self.procs.remove(n).is_some();
                        if !had {
                            return Err(format!("clear: {} has no value and is no function", n));
                        }
                    }
                }
                Ok(Output::Nothing)
            }
            Stmt::Expr(Node::Call(f, args)) if self.procs.contains_key(f) => {
                self.calls += 1;
                let r = match self.call_proc(f, args) {
                    Err(e) => match self.call_entrywise(f, args) {
                        Some(r) => r.map(Some),
                        None => Err(e),
                    },
                    ok => ok,
                };
                self.calls -= 1;
                match r? {
                    Some(v) => {
                        self.set("ans", v.clone());
                        Ok(Output::Value(v))
                    }
                    None => Ok(Output::Nothing),
                }
            }
            Stmt::Expr(n) => {
                let v = if self.holding() {
                    self.eval_held(n)?
                } else {
                    self.eval(n)?
                };
                let v = self.finish(n, v);
                self.note_report(&v);
                self.set("ans", v.clone());
                Ok(Output::Value(v))
            }
            Stmt::Assign(name, n) => {
                let setting = matches!(name.as_str(), "calc" | "explain");
                let v = if self.holding() && !setting {
                    self.eval_held(n)?
                } else {
                    self.eval(n)?
                };
                let v = if setting { v } else { self.finish(n, v) };
                if name == "simplify" {
                    return Err("simplify is a command; the setting is calc = \"simplify\" (work results out exactly), \"eval\" (give digits) or \"off\" (keep what you type as typed)".into());
                }
                if name == "calc"
                    && !matches!(&v, Expr::Str(m) if matches!(m.as_str(), "off" | "simplify" | "eval"))
                {
                    return Err(format!(
                        "calc is \"simplify\" (work results out exactly), \"eval\" (give digits) or \"off\" (keep what you type as typed), not {}",
                        show(&v)
                    ));
                }
                if name == "explain" {
                    check_explain(&v)?;
                }
                self.note_report(&v);
                self.set(name, v.clone());
                Ok(Output::Value(v))
            }
            Stmt::MultiAssign(names, n) => {
                let vals = match n {
                    Node::Call(f, args) if f == "lu" && args.len() == 1 => {
                        let m = self.matrix_arg(&args[0], "lu")?;
                        let (l, u, p) = linalg::lu(&m)?;
                        match names.len() {
                            // two outputs: A = L*U with L = P^T * L
                            2 => vec![
                                Expr::Matrix(linalg::matmul(&linalg::transpose(&p), &l)?),
                                Expr::Matrix(u),
                            ],
                            3 => vec![Expr::Matrix(l), Expr::Matrix(u), Expr::Matrix(p)],
                            _ => return Err("lu returns 2 or 3 values".into()),
                        }
                    }
                    Node::Call(f, args) if f == "eig" && args.len() == 1 && names.len() == 2 => {
                        let m = self.matrix_arg(&args[0], "eig")?;
                        let (v, vals) = crate::cas_cmd::eigvec(&m)?;
                        let n = vals.len();
                        let d: Vec<Vec<Expr>> = (0..n)
                            .map(|i| {
                                (0..n)
                                    .map(|j| {
                                        if i == j {
                                            vals[i].clone()
                                        } else {
                                            Expr::zero()
                                        }
                                    })
                                    .collect()
                            })
                            .collect();
                        vec![Expr::Matrix(v), Expr::Matrix(d)]
                    }
                    Node::Call(f, args) if crate::la_cmd::is_multi(f) => {
                        self.la_multi(f, args, names.len()).unwrap()?
                    }
                    // [a, b] = fit(...): the fitted coefficients, in the order the note lists them
                    Node::Call(f, _) if f == "fit" => {
                        let r = self.eval(n)?;
                        let named = std::mem::take(&mut self.fit_coefs);
                        if named.is_empty() {
                            unpack_items(&r).unwrap_or_default()
                        } else {
                            fit_values(names, named)?
                        }
                    }
                    // [m, k] = max(v) / min(v): the value and its position
                    Node::Call(f, args)
                        if (f == "max" || f == "min") && args.len() == 1 && names.len() == 2 =>
                    {
                        let v = self.eval(&args[0])?;
                        let items = unpack_items(&v)
                            .ok_or_else(|| format!("[m, k] = {}(v) needs a row or a column", f))?;
                        if items.is_empty() {
                            return Err(format!("{}: no values", f));
                        }
                        let mut best = 0;
                        let mut bv = calc::evalf(&items[0])
                            .num()
                            .map(|n| n.to_f64())
                            .ok_or_else(|| format!("{} needs real numbers", f))?;
                        for (k, x) in items.iter().enumerate().skip(1) {
                            let y = calc::evalf(x).num().map(|n| n.to_f64()).ok_or_else(|| {
                                format!("{} needs real numbers, got {}", f, show(x))
                            })?;
                            if (f == "max" && y > bv) || (f == "min" && y < bv) {
                                best = k;
                                bv = y;
                            }
                        }
                        vec![items[best].clone(), Expr::int(best as i128 + 1)]
                    }
                    _ => {
                        // unpacking: a row, column or list with one entry per name; a matrix
                        // (such as several solutions of a system) with one column per name
                        let v = self.eval(n)?;
                        let k = names.len();
                        match &v {
                            Expr::Matrix(m) if m.len() > 1 && m[0].len() > 1 => {
                                if m[0].len() != k {
                                    return Err(format!(
                                        "{} names on the left, but the matrix on the right has {} columns",
                                        k,
                                        m[0].len()
                                    ));
                                }
                                (0..k)
                                    .map(|j| {
                                        Expr::Matrix(m.iter().map(|r| vec![r[j].clone()]).collect())
                                    })
                                    .collect()
                            }
                            // a variable holding a fitted formula: its coefficients
                            _ if unpack_items(&v).is_none()
                                && self.fits.iter().any(|(e, _)| *e == v) =>
                            {
                                let named = self
                                    .fits
                                    .iter()
                                    .rev()
                                    .find(|(e, _)| *e == v)
                                    .unwrap()
                                    .1
                                    .clone();
                                fit_values(names, named)?
                            }
                            _ => {
                                let items = unpack_items(&v).ok_or_else(|| {
                                    format!("[a, b] = ... unpacks a row, a column or a list; {} is none of these", show(&v))
                                })?;
                                if items.len() != k {
                                    return Err(format!(
                                        "{} names on the left, but the right side has {} entr{}",
                                        k,
                                        items.len(),
                                        if items.len() == 1 { "y" } else { "ies" }
                                    ));
                                }
                                items
                            }
                        }
                    }
                };
                let pairs: Vec<(String, Expr)> = names.iter().cloned().zip(vals).collect();
                for (n, v) in &pairs {
                    self.set(n, v.clone());
                }
                Ok(Output::Assigned(pairs))
            }
            Stmt::Command(c, arg) => self.command(c, arg.as_deref()),
            Stmt::Define(name, params, body) => {
                if Func::from_name(name).is_some() || ["exp", "sqrt"].contains(&name.as_str()) {
                    return Err(format!(
                        "{} is a built-in function; pick another name",
                        name
                    ));
                }
                // `ans` means the last result at the time of the definition, not when
                // the function is called: d(x) := ans after deriv(f(x), x) is the derivative
                let body = match self.vars.get("ans").cloned() {
                    Some(v) if !params.iter().any(|p| p == "ans") && uses_ident(body, "ans") => {
                        replace_ident(body, "ans", &expr_node(&v)?)
                    }
                    _ => body.clone(),
                };
                let text = format!(
                    "{}({}) := {}",
                    name,
                    params.join(", "),
                    crate::parser::source(&body)
                );
                self.funcs.insert(name.clone(), (params.clone(), body));
                Ok(Output::Text(text))
            }
        }
    }

    /// p.mass = ...: the part before the first dot is a record, or not a value yet
    fn is_field_path(&self, name: &str) -> bool {
        if self.vars.contains_key(name) || name.ends_with('.') || name.contains("..") {
            return false;
        }
        let base = name.split('.').next().unwrap_or("");
        match self.vars.get(base) {
            None => true,
            Some(Expr::Sym(s)) => s == base,
            Some(v) => crate::lang::as_record(v).is_some(),
        }
    }

    /// x(k) = v is an assignment, not a function definition, when x already
    /// holds a vector, matrix or list, or inside a block when every k has a whole-number value
    fn define_is_assignment(&self, name: &str, params: &[String]) -> bool {
        if self.funcs.contains_key(name) {
            return false;
        }
        match self.vars.get(name) {
            Some(Expr::Matrix(_)) => return true,
            Some(v) if crate::lang::as_list(v).is_some() => return true,
            _ => {}
        }
        self.in_block > 0
            && params.iter().all(|p| {
                self.vars
                    .get(p)
                    .and_then(|v| v.num())
                    .is_some_and(|n| n.is_integer())
            })
    }

    /// a report shows its value; its text becomes the explanation
    fn note_report(&mut self, v: &Expr) {
        if let Expr::Obj(o) = v {
            if let crate::expr::Obj::Report(r) = &**o {
                let (t, md) = (r.text.clone(), r.markdown.clone());
                self.note2(t, md);
            }
        }
    }

    fn command(&mut self, c: &str, arg: Option<&str>) -> R<Output> {
        match c {
            "who" | "whos" => {
                let b = builtins();
                let lines: Vec<String> = self
                    .vars
                    .iter()
                    .filter(|(k, v)| !same_builtin(b.get(*k), v))
                    .map(|(k, v)| format!("{}:\t{}", k, type_name(v)))
                    .collect();
                let mut text = format!("Defined variables:\n{}", lines.join("\n"));
                if !self.funcs.is_empty() {
                    let fs: Vec<String> = self
                        .funcs
                        .iter()
                        .map(|(k, (p, b))| {
                            format!("{}({}) := {}", k, p.join(", "), crate::parser::source(b))
                        })
                        .collect();
                    text = format!("{}\nDefined functions:\n{}", text, fs.join("\n"));
                }
                Ok(Output::Text(text))
            }
            "clear" => {
                // clear removes variables and functions; the calc and explain settings stay
                let keep: Vec<(String, Expr)> = ["calc", "explain"]
                    .iter()
                    .filter_map(|k| self.vars.get(*k).map(|v| (k.to_string(), v.clone())))
                    .collect();
                self.vars = builtins();
                self.vars.extend(keep);
                self.funcs.clear();
                self.procs.clear();
                Ok(Output::Nothing)
            }
            "exit" | "quit" => Ok(Output::Exit),
            "pwd" => Ok(Output::Value(Expr::Str(crate::vfs::cwd()?))),
            "ls" => Ok(Output::Value(crate::files::ls(
                arg.map(unquote).unwrap_or("."),
            )?)),
            "cd" => {
                let dir = arg.ok_or("cd needs a folder")?;
                crate::vfs::cd(unquote(dir))?;
                Ok(Output::Nothing)
            }
            "rm" => {
                let file = arg.ok_or("rm needs a file name")?;
                crate::vfs::remove(unquote(file)).map_err(|e| format!("rm {}", e))?;
                Ok(Output::Nothing)
            }
            "load" => {
                let file = arg.ok_or("load needs a file name")?;
                if unquote(file).eq_ignore_ascii_case("rsa") {
                    let (plain, md) = self.load_rsa();
                    self.note2(plain, md);
                    return Ok(Output::Nothing);
                }
                let mut last = Output::Nothing;
                for (r, _, _) in self.load_file(file) {
                    last = r?;
                }
                Ok(last)
            }
            "help" => Ok(Output::Text(crate::help::help(arg))),
            _ => Err(format!("unknown command {}", c)),
        }
    }

    /// load(RSA): defines RSA100 .. RSA2048, and RSA100p, RSA100q etc. for the factored ones
    fn load_rsa(&mut self) -> (String, String) {
        use crate::rsa_data::{FACTORED_2026, RSA_NUMBERS};
        let int = |s: &str| {
            Expr::Num(Number::from_bigint(
                num_bigint::BigInt::parse_bytes(s.as_bytes(), 10).expect("RSA digits"),
            ))
        };
        let (mut done, mut open) = (vec![], vec![]);
        for (name, n, f) in RSA_NUMBERS {
            self.vars.insert(name.to_string(), int(n));
            if let Some((p, q)) = f {
                self.vars.insert(format!("{}p", name), int(p));
                self.vars.insert(format!("{}q", name), int(q));
                done.push(*name);
            } else if FACTORED_2026.contains(name) {
                open.push(format!("{} (factored in 2026, factors not included)", name));
            } else {
                open.push(name.to_string());
            }
        }
        let head = format!(
            "Loaded {} RSA challenge numbers, named by decimal digits (RSA100 .. RSA617) or by bits (RSA576 .. RSA2048).",
            RSA_NUMBERS.len()
        );
        let plain = format!(
            "{}\nFactored, with factors as RSA...p and RSA...q: {}\nNot factored here: {}",
            head,
            done.join(", "),
            open.join(", ")
        );
        let md = format!(
            "{}\n\n* **Factored**, with factors as `RSA...p` and `RSA...q`: {}\n* **Not factored here:** {}",
            head,
            done.join(", "),
            open.join(", ")
        );
        (plain, md)
    }

    pub(crate) fn matrix_arg(&mut self, n: &Node, f: &str) -> R<Mat> {
        match self.eval(n)? {
            Expr::Matrix(m) => Ok(m),
            other => Err(format!("{} needs a matrix, got {}", f, show(&other))),
        }
    }

    /// Whether a statement typed at the prompt keeps its value as typed
    /// (calc = "off"); loops and function bodies always compute
    pub(crate) fn holding(&self) -> bool {
        self.calc_mode() == "off" && self.in_loop == 0 && self.in_proc == 0
    }

    /// The value of a statement kept as typed: arithmetic on exact numbers and
    /// symbols, and elementary functions, stay held; variables are replaced by
    /// their values, float arithmetic runs, and commands compute
    pub fn eval_held(&mut self, n: &Node) -> R<Expr> {
        use crate::expr::Hop;
        match n {
            Node::Ident(name) if !name.contains('.') => Ok(self.lookup(name)),
            Node::Neg(a) => {
                let x = self.eval_held(a)?;
                // a negative number is a number: [1 -1] is data, not held
                if float_data(&x)
                    || matches!(x, Expr::Num(_))
                    || crate::tensor::as_tensor(&x).is_some()
                {
                    return arith(Op::Mul, Expr::int(-1), x);
                }
                Ok(Expr::Held(Hop::Neg, vec![x]))
            }
            Node::Bin(
                op @ (Op::Add
                | Op::Sub
                | Op::Mul
                | Op::Div
                | Op::Pow
                | Op::EMul
                | Op::EDiv
                | Op::EPow),
                a,
                b,
            ) => {
                let x = self.eval_held(a)?;
                let y = self.eval_held(b)?;
                // float arithmetic runs at once, and so does joining strings ("x = " + 3)
                if (float_data(&x) && numeric_data(&y))
                    || (float_data(&y) && numeric_data(&x))
                    || matches!(x, Expr::Str(_))
                    || matches!(y, Expr::Str(_))
                    // tensors are values, not typed expressions: their arithmetic runs
                    || crate::tensor::as_tensor(&x).is_some()
                    || crate::tensor::as_tensor(&y).is_some()
                {
                    return arith(*op, x, y);
                }
                let h = match op {
                    Op::Add => Hop::Add,
                    Op::Sub => Hop::Sub,
                    Op::Mul => Hop::Mul,
                    Op::Div => Hop::Div,
                    Op::Pow => Hop::Pow,
                    Op::EMul => Hop::EMul,
                    Op::EDiv => Hop::EDiv,
                    _ => Hop::EPow,
                };
                Ok(Expr::Held(h, vec![x, y]))
            }
            Node::Call(f, args)
                if args.len() == 1
                    && (Func::from_name(f).is_some() || matches!(f.as_str(), "sqrt" | "exp"))
                    && !self.funcs.contains_key(f)
                    && !self.procs.contains_key(f)
                    && !self.vars.contains_key(f) =>
            {
                let x = self.eval_held(&args[0])?;
                let held = Expr::Held(Hop::Fn(f.clone()), vec![x.clone()]);
                // a function of a vector or matrix (data) is worked out: abs(iterate(...))
                if float_data(&x) || matches!(x, Expr::Matrix(_)) {
                    return self.lower(&held);
                }
                Ok(held)
            }
            Node::Matrix(rows) => {
                let mut out = vec![];
                for r in rows {
                    let mut row = vec![];
                    for x in r {
                        let v = self.eval_held(x)?;
                        if !v.is_scalar() {
                            return self.eval(n);
                        }
                        row.push(v);
                    }
                    if !row.is_empty() {
                        out.push(row);
                    }
                }
                if out.iter().any(|r| r.len() != out[0].len()) {
                    return Err("not all rows have the same size".into());
                }
                Ok(if out.len() == 1 && out[0].len() == 1 {
                    out.pop().unwrap().pop().unwrap()
                } else {
                    Expr::Matrix(out)
                })
            }
            _ => self.eval(n),
        }
    }

    /// A held expression worked out: what it would have been with calc = "simplify"
    pub fn lower(&mut self, e: &Expr) -> R<Expr> {
        use crate::expr::Hop;
        if !has_held(e) {
            return Ok(e.clone());
        }
        match e {
            Expr::Held(op, v) => {
                let mut a = vec![];
                for x in v {
                    a.push(self.lower(x)?);
                }
                match op {
                    Hop::Neg => arith(Op::Mul, Expr::int(-1), a.remove(0)),
                    Hop::Fn(f) => self.call_values(f, a),
                    _ => {
                        let o = match op {
                            Hop::Add => Op::Add,
                            Hop::Sub => Op::Sub,
                            Hop::Mul => Op::Mul,
                            Hop::Div => Op::Div,
                            Hop::Pow => Op::Pow,
                            Hop::EMul => Op::EMul,
                            Hop::EDiv => Op::EDiv,
                            _ => Op::EPow,
                        };
                        let y = a.pop().unwrap();
                        let x = a.pop().unwrap();
                        arith(o, x, y)
                    }
                }
            }
            Expr::Matrix(rows) => {
                let mut out = vec![];
                for r in rows {
                    let mut row = vec![];
                    for x in r {
                        row.push(self.lower(x)?);
                    }
                    out.push(row);
                }
                Ok(Expr::Matrix(out))
            }
            other => {
                let mut err = None;
                let r = other.map_children(&mut |c| match self.lower(c) {
                    Ok(v) => v,
                    Err(m) => {
                        err.get_or_insert(m);
                        c.clone()
                    }
                });
                match err {
                    Some(m) => Err(m),
                    None => Ok(r),
                }
            }
        }
    }

    /// mod(a, b), abs(a), floor(a), ceil(a) and round(a) of exact fractions inside a loop,
    /// worked out straight away; None when the general path has to handle the call
    fn number_func_quick(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        if !crate::lang::QUICK_FUNCS.contains(&f)
            || self.vars.contains_key(f)
            || self.funcs.contains_key(f)
            || self.procs.contains_key(f)
            || args.len() != if f == "mod" { 2 } else { 1 }
            || !args.iter().all(|a| self.pure_number_node(a))
        {
            return None;
        }
        let mut xs = [(0i128, 1i128); 2];
        for (slot, a) in xs.iter_mut().zip(args) {
            match self.eval(a).ok()? {
                Expr::Num(Number::Rat(n, d)) => *slot = (n, d),
                _ => return None,
            }
        }
        let [(n, d), (m, e)] = xs;
        let r = match f {
            "mod" if d == 1 && e == 1 => {
                if m == 0 {
                    return Some(Err("mod: division by zero".into()));
                }
                Number::Rat(n.rem_euclid(m), 1)
            }
            // abs of a fraction worked out from decimals reads as a decimal: the general path
            "abs" if d == 1 || !args.iter().any(|a| self.node_has_decimal(a)) => {
                Number::Rat(n.checked_abs()?, d)
            }
            "floor" => Number::Rat(n.div_euclid(d), 1),
            "ceil" => Number::Rat(-(n.checked_neg()?.div_euclid(d)), 1),
            "round" if d == 1 => Number::Rat(n, 1),
            _ => return None,
        };
        Some(Ok(Expr::Num(r)))
    }

    /// whether an argument holds a decimal (typed, or in a variable's value)
    pub(crate) fn node_has_decimal(&self, n: &Node) -> bool {
        match n {
            Node::Num(s) => s.contains(['.', 'e', 'E']),
            Node::Ident(k) => self.vars.get(k).is_some_and(calc::has_decimal),
            Node::Neg(a) | Node::Transpose(a) => self.node_has_decimal(a),
            Node::Bin(_, a, b) => self.node_has_decimal(a) || self.node_has_decimal(b),
            Node::Call(_, v) | Node::List(v) => v.iter().any(|x| self.node_has_decimal(x)),
            Node::Matrix(m) => m.iter().flatten().any(|x| self.node_has_decimal(x)),
            _ => false,
        }
    }

    /// Calls a built-in function with values (not syntax) as its arguments
    pub(crate) fn call_values(&mut self, f: &str, vals: Vec<Expr>) -> R<Expr> {
        let names: Vec<String> = (0..vals.len()).map(|i| format!("\u{1}arg{}", i)).collect();
        let saved: Vec<Option<Expr>> = names.iter().map(|k| self.vars.get(k).cloned()).collect();
        for (k, v) in names.iter().zip(vals) {
            self.vars.insert(k.clone(), v);
        }
        let args: Vec<Node> = names.iter().map(|k| Node::Ident(k.clone())).collect();
        let r = self.call(f, &args);
        for (k, old) in names.iter().zip(saved) {
            match old {
                Some(v) => self.vars.insert(k.clone(), v),
                None => self.vars.remove(k),
            };
        }
        r
    }

    pub fn eval(&mut self, n: &Node) -> R<Expr> {
        if crate::factorlab::tick() {
            return Err("out of time (factoring lab budget)".into());
        }
        let v = match n {
            // a variable that holds a number (a loop counter, an index): its value
            Node::Ident(name)
                if self.hidden.is_empty()
                    && !name.contains('.')
                    && matches!(self.vars.get(name), Some(Expr::Num(_))) =>
            {
                return Ok(self.vars[name].clone());
            }
            Node::Num(s) => Expr::Num(Number::parse(s).ok_or_else(|| format!("bad number {}", s))?),
            Node::Str(s) => Expr::Str(s.clone()),
            Node::Ident(name)
                if name.split_once('.').is_some_and(|(b, _)| b == "const")
                    && !self.vars.contains_key("const") =>
            {
                let key = name.split_once('.').map(|(_, k)| k).unwrap_or_default();
                crate::units::constant(key).ok_or_else(|| {
                    format!(
                        "{} is not a constant; the constants are {}",
                        name,
                        crate::units::CONSTANTS
                            .iter()
                            .map(|c| c.0)
                            .collect::<Vec<_>>()
                            .join(", ")
                    )
                })?
            }
            Node::Ident(name)
                if name.split_once('.').is_some_and(|(b, _)| b == "metric")
                    && !self.vars.contains_key("metric") =>
            {
                let key = name.split_once('.').map(|(_, k)| k).unwrap_or_default();
                let m = crate::geometry::template(key).ok_or_else(|| {
                    format!(
                        "{} is not a built-in metric; they are {}",
                        name,
                        crate::geometry::TEMPLATES
                            .iter()
                            .map(|t| format!("metric.{}", t))
                            .collect::<Vec<_>>()
                            .join(", ")
                    )
                })?;
                self.note2(format!("ds^2 = {}", m.ds2_text()), m.latex());
                Expr::Obj(std::rc::Rc::new(crate::expr::Obj::Metric(m)))
            }
            Node::Ident(name) if name.contains('.') && !self.vars.contains_key(name) => {
                match self.get_field(name) {
                    Some(r) => r?,
                    None => self.lookup(name),
                }
            }
            Node::Ident(name) if name == ":" => {
                return Err("a lone : (every position) only goes inside x(...) or x[...]".into());
            }
            Node::Ident(name) if name == "version" && !self.vars.contains_key(name) => {
                Expr::Str(crate::version())
            }
            Node::Ident(name) => {
                let v = self.lookup(name);
                if has_held(&v) { self.lower(&v)? } else { v }
            }
            Node::List(items) => {
                let mut v = vec![];
                for x in items {
                    v.push(self.eval(x)?);
                }
                crate::lang::list(v)
            }
            Node::Record(fields) => {
                let mut v: Vec<(String, Expr)> = vec![];
                for (k, x) in fields {
                    let x = self.eval(x)?;
                    match v.iter_mut().find(|(n, _)| n == k) {
                        Some(slot) => slot.1 = x,
                        None => v.push((k.clone(), x)),
                    }
                }
                crate::lang::record(v)
            }
            Node::Neg(a) => {
                let a = self.eval(a)?;
                arith(Op::Mul, Expr::int(-1), a)?
            }
            Node::Bin(Op::Tilde, _, _) => {
                return Err(
                    "y ~ x is a model formula; use it inside fit(...) or anova(...)".into(),
                );
            }
            Node::Bin(op, a, b) => {
                let a = self.eval(a)?;
                // short-circuit boolean operators
                match op {
                    Op::And if !truthy(&a)? => return Ok(Expr::Bool(false)),
                    Op::Or if truthy(&a)? => return Ok(Expr::Bool(true)),
                    Op::And | Op::Or => return Ok(Expr::Bool(truthy(&self.eval(b)?)?)),
                    _ => {}
                }
                let b = self.eval(b)?;
                match op {
                    Op::Eq | Op::Ne | Op::Lt | Op::Gt | Op::Le | Op::Ge => compare(*op, a, b)?,
                    Op::EEq | Op::ENe => compare_entries(*op == Op::EEq, a, b)?,
                    Op::Solve if calc::has_decimal(&a) || calc::has_decimal(&b) => {
                        calc::decimals(&arith(*op, a, b)?)
                    }
                    _ => arith(*op, a, b)?,
                }
            }
            Node::Range(a, step, b) => {
                let a = self.eval(a)?;
                let s = match step {
                    Some(s) => self.eval(s)?,
                    None => Expr::one(),
                };
                let b = self.eval(b)?;
                range(&a, &s, &b)?
            }
            Node::Matrix(rows) => {
                let mut out: Vec<Vec<Expr>> = vec![];
                for r in rows {
                    // a row may contain row vectors / matrices that are concatenated
                    let mut parts: Vec<Mat> = vec![];
                    for x in r {
                        match self.eval(x)? {
                            Expr::Matrix(m) => parts.push(m),
                            v if v.is_scalar()
                                || matches!(v, Expr::Bool(_) | Expr::Str(_))
                                || crate::ffield::as_elem(&v).is_some()
                                || crate::rpoly::as_poly(&v).is_some()
                                || crate::qring::as_elem(&v).is_some()
                                || crate::quat::as_quat(&v).is_some() =>
                            {
                                parts.push(vec![vec![v]])
                            }
                            v => return Err(format!("{} can't be a matrix element", show(&v))),
                        }
                    }
                    // empty blocks ([]) vanish, so [a, rest] works when rest is []
                    parts.retain(|p| !p.is_empty() && !p[0].is_empty());
                    let Some(h) = parts.first().map(|p| p.len()) else {
                        continue;
                    };
                    if parts.iter().any(|p| p.len() != h) {
                        return Err("matrix blocks in a row must have the same height".into());
                    }
                    for k in 0..h {
                        out.push(parts.iter().flat_map(|p| p[k].clone()).collect());
                    }
                }
                if out.iter().any(|r| r.len() != out[0].len()) {
                    return Err("not all rows have the same size".into());
                }
                // [x] is just x
                if out.len() == 1 && out[0].len() == 1 {
                    out.pop().unwrap().pop().unwrap()
                } else if let Some(r) = crate::pmat::ring_of(&out)? {
                    // a polynomial over a ring among the entries: the numbers join that ring
                    crate::pmat::expr(&crate::pmat::lift(&out, &r)?)
                } else {
                    Expr::Matrix(out)
                }
            }
            Node::Transpose(a) => {
                if let Node::Ident(n) = &**a {
                    if !self.vars.contains_key(n)
                        && !self.hidden.contains(n)
                        && !matches!(n.as_str(), "pi" | "e" | "i" | "inf")
                    {
                        return Err(format!(
                            "{}' is the transpose of {}, which has no value; for a derivative write d({}, t) (or d({}, x), ...)",
                            n, n, n, n
                        ));
                    }
                }
                match self.eval(a)? {
                    Expr::Matrix(m) => Expr::Matrix(linalg::transpose(&linalg::map(&m, conj_expr))),
                    v => conj_expr(&v),
                }
            }
            Node::Pick(a, idx) => {
                let target = self.eval(a)?;
                let target = if has_held(&target) {
                    self.lower(&target)?
                } else {
                    target
                };
                // zmod(5)(8): a ring computed on the spot, used as R(expr)
                if let Expr::Obj(o) = &target {
                    let w = match &**o {
                        crate::expr::Obj::Ring(r) => Some(Wrap::F(r.clone())),
                        crate::expr::Obj::QRing(r) => Some(Wrap::Q(r.clone())),
                        _ => None,
                    };
                    if let Some(w) = w {
                        let [x] = idx.as_slice() else {
                            return Err(format!(
                                "{}(x) takes one argument",
                                crate::parser::source(a)
                            ));
                        };
                        return self.wrap_top(x, &w);
                    }
                }
                let what = crate::parser::source(a);
                if idx.len() > 2 {
                    return Err(format!("{}(...) takes one or two positions", what));
                }
                return self.index_value(&target, idx, false, &what);
            }
            Node::Index(a, idx) => {
                let target = self.eval(a)?;
                if matches!(target, Expr::Matrix(_) | Expr::Str(_))
                    || crate::lang::as_list(&target).is_some()
                {
                    let what = format!("{}[...]", crate::parser::source(a));
                    return self.index_value(&target, idx, true, &what);
                }
                let mut ix = vec![];
                for i in idx {
                    let v = self.eval(i)?;
                    let v = if v.num().is_some_and(|n| !n.is_exact() && n.is_integer()) {
                        Expr::int(v.num().unwrap().to_f64() as i128)
                    } else {
                        v
                    };
                    ix.push(
                        v.num()
                            .and_then(|n| n.as_int())
                            .filter(|&k| k >= 0)
                            .ok_or("indices must be non-negative integers")?
                            as usize,
                    );
                }
                let m = match target {
                    Expr::Matrix(m) => m,
                    // a component of a metric or tensor: names given values since count
                    Expr::Obj(o) => {
                        let c = crate::commands::index_obj(&o, &ix)?;
                        if matches!(c, Expr::Obj(_)) {
                            return Ok(c);
                        }
                        let r = self.resolve(&c, &mut vec![]);
                        return Ok(if r == c { c } else { calc::simplify(&r) });
                    }
                    // a scalar is a 1x1 matrix: x[0] and x[0,0] are x
                    v if v.is_scalar() && ix.iter().all(|&k| k == 0) && ix.len() <= 2 => {
                        return Ok(v);
                    }
                    v => return Err(format!("{} can't be indexed", show(&v))),
                };
                let (r, c) = linalg::dims(&m);
                let oob = || "index out of bounds".to_string();
                match ix.as_slice() {
                    [i] if r == 1 => m[0].get(*i).cloned().ok_or_else(oob)?,
                    [i] if c == 1 => m.get(*i).map(|row| row[0].clone()).ok_or_else(oob)?,
                    [i] => Expr::Matrix(vec![m.get(*i).cloned().ok_or_else(oob)?]),
                    [i, j] => m
                        .get(*i)
                        .and_then(|row| row.get(*j))
                        .cloned()
                        .ok_or_else(oob)?,
                    _ => return Err("use one or two indices".into()),
                }
            }
            Node::Call(f, args) => {
                // inside a loop: an entry v(i), or mod/abs/floor/ceil/round of exact numbers
                if self.quick() {
                    if let Some(x) = self.index_quick(f, args) {
                        return Ok(x);
                    }
                    if let Some(x) = self.number_func_quick(f, args) {
                        return x;
                    }
                }
                self.calls += 1;
                let r = self.call(f, args);
                self.calls -= 1;
                let r = r?;
                // a result worked out from decimals reads as decimals where it can
                // (min, max, sort and unique only pick or reorder: 1/3 among decimals stays 1/3)
                if !matches!(f.as_str(), "eval" | "min" | "max" | "sort" | "unique")
                    && args.iter().any(|a| self.node_has_decimal(a))
                {
                    calc::decimals(&r)
                } else {
                    r
                }
            }
        };
        check(&v)?;
        Ok(v)
    }

    fn call(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        // a variable that holds a row of names, X = [x1 y1 x2 y2], stands for those
        // names where a command wants them: odedata(f, X, t, ...), scatter(T, X)
        let spelled;
        let args: &[Node] = if !self.vars.contains_key(f)
            && !self.funcs.contains_key(f)
            && !self.procs.contains_key(f)
            && args.iter().any(|a| self.names_held(a).is_some())
        {
            spelled = args
                .iter()
                .map(|a| self.names_held(a).unwrap_or_else(|| a.clone()))
                .collect::<Vec<_>>();
            &spelled
        } else {
            args
        };
        let arity = |n: usize| -> R<()> {
            if args.len() == n {
                Ok(())
            } else {
                Err(format!(
                    "{} takes {} argument{}",
                    f,
                    n,
                    if n == 1 { "" } else { "s" }
                ))
            }
        };
        if f == "version"
            && !self.vars.contains_key(f)
            && !self.funcs.contains_key(f)
            && !self.procs.contains_key(f)
        {
            arity(0)?;
            return Ok(Expr::Str(crate::version()));
        }
        if let Some(r) = self.rpoly_call(f, args) {
            return r;
        }
        if f == "hensel"
            && !self.vars.contains_key(f)
            && !self.procs.contains_key(f)
            && !self.funcs.contains_key(f)
        {
            return self.hensel_cmd(args);
        }
        // the unknown of rsolve(a(n+1) == ..., a, n), also when a is defined already
        if self.hidden.iter().any(|h| h == f)
            && (self.vars.contains_key(f) || self.funcs.contains_key(f))
        {
            let v = args.iter().map(|a| self.eval(a)).collect::<R<Vec<_>>>()?;
            return Ok(Expr::Apply(f.into(), v));
        }
        if self.procs.contains_key(f) || self.funcs.contains_key(f) {
            let r = self.call_either(f, args);
            return match r {
                Err(e) => self.call_entrywise(f, args).unwrap_or(Err(e)),
                ok => ok,
            };
        }
        // v(k) and s.u(k) read in place, without copying the whole vector
        if !matches!(self.vars.get(f), Some(Expr::Held(..))) {
            if let Some(r) = self.index_var(f, args) {
                return r;
            }
        }
        // a field of a record indexes like its value: s.u(end), s.u(2:3)
        if let Some((base, _)) = f.split_once('.') {
            let is_record = self
                .vars
                .get(base)
                .filter(|_| !self.hidden.iter().any(|h| h == base))
                .is_some_and(|v| crate::lang::as_record(v).is_some());
            if is_record && !args.is_empty() {
                let v = self.eval(&Node::Ident(f.to_string()))?;
                if matches!(v, Expr::Matrix(_) | Expr::Str(_)) || crate::lang::as_list(&v).is_some()
                {
                    if args.len() > 2 {
                        return Err(format!("{}(...) takes one or two positions", f));
                    }
                    return self.index_value(&v, args, false, f);
                }
            }
        }
        // a variable kept as typed is worked out before it is indexed: w = A*v; w(1)
        let var = match self
            .vars
            .get(f)
            .filter(|_| !self.hidden.iter().any(|h| h == f))
            .cloned()
        {
            Some(v) if has_held(&v) => Some(self.lower(&v)?),
            v => v,
        };
        // a number is a 1 by 1 matrix: v = [5]; v(1) is 5
        if let Some(v @ Expr::Num(_)) = &var {
            if (1..=2).contains(&args.len()) {
                for a in args {
                    let k = self.eval(a)?;
                    if !k.is_one() {
                        return Err(format!(
                            "{}({}): {} has one entry, so its only position is 1",
                            f,
                            show(&k),
                            f
                        ));
                    }
                }
                return Ok(v.clone());
            }
        }
        if let Some(v) = var.filter(|v| {
            matches!(v, Expr::Matrix(_) | Expr::Str(_)) || crate::lang::as_list(v).is_some()
        }) {
            if args.is_empty() || args.len() > 2 {
                return Err(format!("{}(...) takes one or two positions", f));
            }
            return self.index_value(&v, args, false, f);
        }
        // a result with explanations indexes like the value it shows
        if let Some(Expr::Obj(o)) = self
            .vars
            .get(f)
            .filter(|_| !self.hidden.iter().any(|h| h == f))
            .cloned()
        {
            if let crate::expr::Obj::Ring(r) = &*o {
                if args.len() != 1 {
                    return Err(format!("{}(x) takes one argument", f));
                }
                return self.wrap_top(&args[0], &Wrap::F(r.clone()));
            }
            if let crate::expr::Obj::QRing(r) = &*o {
                if args.len() != 1 {
                    return Err(format!("{}(x) takes one argument", f));
                }
                return self.wrap_top(&args[0], &Wrap::Q(r.clone()));
            }
            if let crate::expr::Obj::Report(r) = &*o {
                if let Some(m @ Expr::Matrix(_)) = r.shown_value() {
                    return self.index_value(&m, args, false, f);
                }
            }
        }
        if let Some(r) = self.tensor_cmd(f, args) {
            return r;
        }
        if f == "piecewise" {
            return self.eval(&piecewise_node(args)?);
        }
        if f == "if" {
            if args.len() != 3 {
                return Err("usage: if(condition, value if true, value if false)".into());
            }
            let c = self.eval(&args[0])?;
            return match c {
                Expr::Bool(b) => self.eval(&args[if b { 1 } else { 2 }]),
                Expr::Num(n) => self.eval(&args[if n.is_zero() { 2 } else { 1 }]),
                // a comparison waiting for numbers: the if waits too
                Expr::Apply(ref op, ref v)
                    if crate::special::is_held_logic(op, v.len()) && op != "max" && op != "min" =>
                {
                    let a = self.eval(&args[1])?;
                    let b = self.eval(&args[2])?;
                    Ok(crate::special::apply("if", vec![c.clone(), a, b]))
                }
                other => Err(format!(
                    "if: can't tell whether {} is true or false",
                    show(&other)
                )),
            };
        }
        // reciprocal functions are written with the six basic ones
        let recip = match f {
            "sec" => Some(Func::Cos),
            "csc" => Some(Func::Sin),
            "cot" => Some(Func::Tan),
            "sech" => Some(Func::Cosh),
            "csch" => Some(Func::Sinh),
            "coth" => Some(Func::Tanh),
            _ => None,
        };
        if let Some(func) = recip {
            arity(1)?;
            let a = self.eval(&args[0])?;
            return elementwise(&a, &|x| {
                if let Some(v) = &x.num().and_then(|n| n.decimal()) {
                    return Expr::float(1.0 / func.apply(*v));
                }
                calc::simplify(&build::div(Expr::one(), build::func(func, x.clone())))
            });
        }
        // logarithms to a base: log(x, b), log10(x), log2(x)
        if (f == "log" && args.len() == 2)
            || ((f == "log10" || f == "log2") && !self.funcs.contains_key(f))
        {
            let (x, b) = match (f, args) {
                ("log", [x, b]) => (self.eval(x)?, self.eval(b)?),
                ("log10", [x]) => (self.eval(x)?, Expr::int(10)),
                ("log2", [x]) => (self.eval(x)?, Expr::int(2)),
                _ => {
                    return Err(format!(
                        "usage: {}",
                        if f == "log" {
                            "log(x, b)"
                        } else if f == "log10" {
                            "log10(x)"
                        } else {
                            "log2(x)"
                        }
                    ));
                }
            };
            return Ok(log_base(&x, &b));
        }
        if let Some(func) = Func::from_name(f) {
            arity(1)?;
            let a = self.eval(&args[0])?;
            let a = if func == Func::Abs || !crate::units::has_units(&a) {
                a
            } else {
                crate::units::plain_arg(f, &a)?
            };
            fn apply1(func: Func, x: &Expr) -> Expr {
                // decimals directly (fast for large arrays); outside the real domain
                // (log(-1.0)) the symbolic rules give the complex value
                if let Some(v) = &x.num().and_then(|n| n.decimal()) {
                    let y = func.apply(*v);
                    if y.is_finite() {
                        return Expr::float(y);
                    }
                }
                // |a + bi| = sqrt(a^2 + b^2) for a complex argument
                if func == Func::Abs && crate::extra_cmd::has_i(x) {
                    if let Ok((re, im)) = crate::extra_cmd::parts(x) {
                        let r = calc::simplify(&build::sqrt(build::add2(
                            build::pow(re, Expr::int(2)),
                            build::pow(im, Expr::int(2)),
                        )));
                        if !crate::extra_cmd::has_i(&r) {
                            return r;
                        }
                    }
                }
                build::func(func, x.clone())
            }
            return elementwise(&a, &|x| {
                // |(3 - 4i) V| = 5 V: the size of the number, with its units
                if func == Func::Abs && crate::units::has_units(x) {
                    if let Some((c, u)) = crate::units::split(x)
                        .filter(|(c, u)| !u.is_empty() && !crate::units::has_units(c))
                    {
                        return build::mul2(apply1(func, &c), crate::units::expr_of(&u));
                    }
                }
                apply1(func, x)
            });
        }
        match f {
            "exp" | "sqrt" => {
                arity(1)?;
                let a = self.eval(&args[0])?;
                if crate::units::has_units(&a) && !matches!(a, Expr::Matrix(_)) {
                    if f == "sqrt" {
                        return arith(Op::Pow, a, Expr::Num(Number::rat(1, 2).unwrap()));
                    }
                    let a = crate::units::plain_arg(f, &a)?;
                    return Ok(build::exp(a));
                }
                let g = if f == "exp" { build::exp } else { build::sqrt };
                elementwise(&a, &|x| {
                    if let Some(v) = &x.num().and_then(|n| n.decimal()) {
                        if f == "exp" || *v >= 0.0 {
                            let y = if f == "exp" { v.exp() } else { v.sqrt() };
                            if y.is_finite() {
                                return Expr::float(y);
                            }
                        }
                    }
                    g(x.clone())
                })
            }
            "d" => self.d_call(args),
            "deriv" | "diff" => {
                arity(2)?;
                let x = match &args[1] {
                    Node::Ident(n) => n.clone(),
                    _ => return Err("deriv(y, x): x must be a variable name".into()),
                };
                let y = self.eval_hidden(&args[0], std::slice::from_ref(&x))?;
                let r = calc::deriv(&y, &x);
                self.teach_diff(&y, &x, &r);
                Ok(r)
            }
            "simplify" | "expand" | "factor" | "eval" | "complexity" | "info" => {
                if args.is_empty() || args.len() > 2 {
                    return Err(format!("{} takes 1 argument", f));
                }
                if f == "eval" {
                    // eval(sum(...)): a series with no closed form, or many terms, numerically
                    if let Node::Call(g, sargs) = &args[0] {
                        if g == "sum" && sargs.len() == 4 {
                            let d = match args.get(1) {
                                Some(d) => self
                                    .eval(d)?
                                    .num()
                                    .and_then(|n| n.as_int())
                                    .filter(|&k| (1..=100_000).contains(&k))
                                    .map(|k| k as u32),
                                None => Some(crate::num::FLOAT_DIGITS),
                            };
                            if let Some(d) = d {
                                let dd = d.max(crate::num::FLOAT_DIGITS);
                                // many terms: added numerically; a series: its closed form
                                // first, when there is one that evaluates
                                let v = match self.sum_digits(sargs, d, false)? {
                                    Some(v) => Some(v),
                                    None => match self
                                        .eval(&args[0])
                                        .ok()
                                        .filter(|v| {
                                            v.symbols().is_empty() && !show(v).contains('.')
                                        })
                                        .and_then(|v| crate::prec::eval_digits(&v, dd).ok())
                                    {
                                        Some(v) => Some(v),
                                        // many digits; with float digits, the float extrapolation of
                                        // sum itself is a second chance
                                        None => match self.sum_digits(sargs, dd, true) {
                                            Ok(v) => v,
                                            Err(e)
                                                if d >= crate::num::FLOAT_DIGITS
                                                    || e.contains("diverges") =>
                                            {
                                                return Err(e);
                                            }
                                            Err(_) => None,
                                        },
                                    },
                                };
                                if let Some(v) = v {
                                    return Ok(if args.len() == 2 {
                                        shown_digits(&v, d)
                                    } else {
                                        eval_num(&v)
                                    });
                                }
                            }
                        }
                    }
                }
                if f == "eval" {
                    self.in_eval += 1;
                }
                let a = self.eval(&args[0]);
                if f == "eval" {
                    self.in_eval -= 1;
                }
                let a = a?;
                if f == "eval" && args.len() == 2 {
                    let d = self.eval(&args[1])?;
                    let d = d
                        .num()
                        .and_then(|n| n.as_int())
                        .filter(|&k| (1..=100_000).contains(&k))
                        .ok_or("eval(x, digits): digits is a whole number from 1 to 100000")?;
                    // a quantity: its number to that many digits, with its units
                    let quantity = |a: &Expr| -> Option<R<Expr>> {
                        if !crate::units::has_units(a) {
                            return None;
                        }
                        let (c, u) =
                            crate::units::split(a).filter(|(c, _)| !crate::units::has_units(c))?;
                        Some(match &c {
                            // [755.03, 652.4] Hz: each number, the units once
                            Expr::Matrix(m) => m
                                .iter()
                                .map(|r| {
                                    r.iter()
                                        .map(|x| {
                                            crate::prec::eval_digits(
                                                x,
                                                (d as u32).max(crate::num::FLOAT_DIGITS),
                                            )
                                            .map(|v| shown_digits(&v, d as u32))
                                        })
                                        .collect::<R<Vec<_>>>()
                                })
                                .collect::<R<Vec<_>>>()
                                .map(|m| build::mul2(Expr::Matrix(m), crate::units::expr_of(&u))),
                            _ => crate::prec::eval_digits(
                                &c,
                                (d as u32).max(crate::num::FLOAT_DIGITS),
                            )
                            .map(|c| {
                                build::mul2(shown_digits(&c, d as u32), crate::units::expr_of(&u))
                            }),
                        })
                    };
                    if let Expr::Matrix(m) = &a {
                        if m.iter().flatten().any(crate::units::has_units) {
                            let mut out = vec![];
                            for r in m {
                                let mut row = vec![];
                                for x in r {
                                    row.push(match quantity(x) {
                                        Some(v) => v?,
                                        None => shown_digits(
                                            &crate::prec::eval_digits(
                                                x,
                                                (d as u32).max(crate::num::FLOAT_DIGITS),
                                            )?,
                                            d as u32,
                                        ),
                                    });
                                }
                                out.push(row);
                            }
                            return Ok(Expr::Matrix(out));
                        }
                    } else if let Some(v) = quantity(&a) {
                        return v;
                    }
                    let v = crate::prec::eval_digits(&a, (d as u32).max(crate::num::FLOAT_DIGITS))?;
                    return Ok(shown_digits(&v, d as u32));
                }
                // simplify(e, [r1, r2]): your own rules as one more step
                if f == "simplify" && args.len() == 2 {
                    let rv = self.eval(&args[1])?;
                    return match (&args[1], crate::rules::rules_of(&rv)) {
                        (Node::Matrix(_), Some(rules)) => crate::rules::simplify_with(&a, &rules),
                        (_, Some(_)) => Err(format!("simplify(e, [{}]): the rules go in a list, also a single one", crate::parser::source(&args[1]))),
                        _ => Err("simplify(e, [r1, r2]): the second argument is a list of rules made with rule(pattern, replacement, [letters])".into()),
                    };
                }
                if f == "factor" && args.len() == 2 {
                    let field = self.eval(&args[1])?;
                    return self.factor_over(&a, &field);
                }
                if self.teaching()
                    && matches!(f, "simplify" | "expand")
                    && !matches!(a, Expr::Matrix(_))
                {
                    let r = if f == "simplify" {
                        calc::simplify_target(&a)
                    } else {
                        calc::expand(&a)
                    };
                    let md = if f == "simplify" {
                        crate::teach_algebra::simplify_note(&a, &r)
                    } else {
                        crate::teach_algebra::expand_note(&a, &r)
                    };
                    self.note2(crate::teach::plain(&md), md);
                    return Ok(r);
                }
                Ok(match f {
                    "simplify" => calc::simplify_target(&a),
                    "expand" => calc::expand(&a),
                    "factor" => match a.num().and_then(|n| n.as_bigint()) {
                        // factor(360) = [2, 3; 3, 2; 5, 1] (primes and exponents);
                        // a^n ± b^n splits algebraically first
                        Some(n) if n.bits() > 1 => {
                            let (m, t) = self
                                .factor_integer(&args[0], &n)
                                .map_err(|e| format!("factor: {}", e))?;
                            self.note(&format!("{} = {}\n\n`factor` of a whole number gives one row per prime: the prime and its exponent. Numbers like a^n ± b^n are first cut along their algebraic factors; then trial division, Pollard's rho and the elliptic curve method split the rest, and each factor is checked to be prime (Miller–Rabin). A part written C*k* (k digits) is composite but did not split in reasonable time; its row holds the whole composite number.", n, t.replace('\n', "\n\n")));
                            m
                        }
                        _ if crate::extra_cmd::is_huge(&a) => {
                            return Err(crate::extra_cmd::not_whole(&a, "factor"));
                        }
                        _ => {
                            let r = crate::factor_cmd::factor_poly(&a)
                                .or_else(|| crate::cas::factor_poly(&a))
                                .unwrap_or_else(|| calc::factor(&a));
                            if self.teaching() && !a.symbols().is_empty() {
                                let md = crate::teach_algebra::factor_poly_note(&a, &r);
                                self.note2(crate::teach::plain(&md), md);
                            }
                            r
                        }
                    },
                    "eval" => eval_num(&a),
                    "complexity" => Expr::int(a.size() as i128),
                    _ => Expr::Str(structure(&a)),
                })
            }
            "subs" => {
                arity(3)?;
                let e = self.eval(&args[0])?;
                let v = self.eval(&args[2])?;
                // subs(f, [x, y], [1, 2]): all at once, so subs(f, [x, y], [y, x]) swaps
                if let Node::Matrix(rows) = &args[1] {
                    let names: Vec<&Node> = rows.iter().flatten().collect();
                    let vals: Vec<Expr> = match &v {
                        Expr::Matrix(m) => m.iter().flatten().cloned().collect(),
                        other => vec![other.clone()],
                    };
                    if vals.len() != names.len() {
                        return Err(format!(
                            "subs(expr, [x, y, ...], [a, b, ...]): {} names but {} values",
                            names.len(),
                            vals.len()
                        ));
                    }
                    let mut r = e;
                    let mut held = vec![];
                    for (k, n) in names.iter().enumerate() {
                        let target = match n {
                            Node::Ident(x) => Expr::Sym(x.clone()),
                            other => self.eval(other)?,
                        };
                        let tmp = Expr::Sym(format!("\u{1}subs{}", k));
                        r = match &target {
                            Expr::Sym(x) => calc::subst(&r, x, &tmp),
                            Expr::Num(_) | Expr::Matrix(_) | Expr::Obj(_) | Expr::Str(_) | Expr::Bool(_) => {
                                return Err("subs(expr, [x, y], [a, b]): each x must be a variable name or an expression such as d(y, t)".into())
                            }
                            t => calc::subst_expr(&r, t, &tmp),
                        };
                        held.push(format!("\u{1}subs{}", k));
                    }
                    for (x, val) in held.iter().zip(&vals) {
                        r = calc::subst(&r, x, val);
                    }
                    return Ok(r);
                }
                let x = match &args[1] {
                    // subs(w, i, m): the imaginary unit is a constant, not a name
                    Node::Ident(n)
                        if n == "i" && self.lookup("i") == Expr::Const(crate::expr::Const::I) =>
                    {
                        // w = re + im*i (symbols count as real), then i -> value
                        let (re, im) = crate::extra_cmd::tidy_parts(&e)?;
                        return Ok(calc::simplify(&build::add2(re, build::mul2(im, v))));
                    }
                    Node::Ident(n) => n.clone(),
                    // subs(E, d(x, t), 3), subs(f, y(t), 1), subs(f, sin(x), s): replace a subexpression
                    other => {
                        let target = self.eval(other)?;
                        if let Expr::Sym(n) = &target {
                            n.clone()
                        } else {
                            if matches!(
                                target,
                                Expr::Num(_)
                                    | Expr::Matrix(_)
                                    | Expr::Obj(_)
                                    | Expr::Str(_)
                                    | Expr::Bool(_)
                            ) {
                                return Err("subs(expr, x, value): x must be a variable name or an expression such as d(y, t)".into());
                            }
                            if let (Expr::Matrix(m), false) = (&v, matches!(e, Expr::Matrix(_))) {
                                return Ok(Expr::Matrix(
                                    m.iter()
                                        .map(|row| {
                                            row.iter()
                                                .map(|val| {
                                                    calc::simplify(&calc::subst_expr(
                                                        &e, &target, val,
                                                    ))
                                                })
                                                .collect()
                                        })
                                        .collect(),
                                ));
                            }
                            return Ok(calc::subst_expr(&e, &target, &v));
                        }
                    }
                };
                // a list of values into a scalar expression: one result per value
                if let (Expr::Matrix(m), false) = (&v, matches!(e, Expr::Matrix(_))) {
                    return Ok(Expr::Matrix(
                        m.iter()
                            .map(|row| {
                                row.iter()
                                    .map(|val| calc::simplify(&calc::subst(&e, &x, val)))
                                    .collect()
                            })
                            .collect(),
                    ));
                }
                Ok(calc::subst(&e, &x, &v))
            }
            "and" | "or" | "xor" => {
                arity(2)?;
                let a = truthy(&self.eval(&args[0])?)?;
                let b = truthy(&self.eval(&args[1])?)?;
                Ok(Expr::Bool(match f {
                    "and" => a && b,
                    "or" => a || b,
                    _ => a ^ b,
                }))
            }
            "not" => {
                arity(1)?;
                Ok(Expr::Bool(!truthy(&self.eval(&args[0])?)?))
            }
            "inv" => {
                arity(1)?;
                match self.eval(&args[0])? {
                    Expr::Matrix(m) if crate::pmat::ring_of(&m)?.is_some() => {
                        let r = crate::pmat::ring_of(&m)?.unwrap();
                        let a = crate::pmat::lift(&m, &r)?;
                        Ok(crate::pmat::expr(&crate::pmat::inverse(&a, &r)?))
                    }
                    Expr::Matrix(m) if crate::fmat::ring_of(&m)?.is_some() => {
                        let r = crate::fmat::ring_of(&m)?.unwrap();
                        let a = crate::fmat::lift(&m, &r)?;
                        Ok(crate::fmat::expr(&crate::fmat::inverse(&a, &r)?))
                    }
                    Expr::Matrix(m) => {
                        let inv = linalg::inverse(&m)?;
                        let inv: Vec<Vec<Expr>> = inv
                            .iter()
                            .map(|r| r.iter().map(crate::ratfun::tidy).collect())
                            .collect();
                        if self.teaching() {
                            let md = crate::teach_algebra::inv_note(&m, &inv);
                            self.note2(crate::teach::plain(&md), md);
                        }
                        Ok(Expr::Matrix(inv))
                    }
                    v if v.is_scalar() => arith(Op::Pow, v, Expr::int(-1)),
                    _ => Err("inv needs a matrix".into()),
                }
            }
            "det" => {
                arity(1)?;
                // the determinant of a metric's components g_ab
                if let Expr::Obj(o) = self.eval(&args[0])? {
                    if let crate::expr::Obj::Metric(g) = &*o {
                        self.note("det of a metric: the determinant of its components g_ab; sqrt(abs(det(g))) is the volume factor.");
                        return Ok(calc::simplify(&linalg::det(&g.g)?));
                    }
                }
                let m = self.matrix_arg(&args[0], "det")?;
                if let Some(r) = crate::pmat::ring_of(&m)? {
                    let a = crate::pmat::lift(&m, &r)?;
                    return Ok(crate::rpoly::value(crate::pmat::det(&a, &r)?));
                }
                if let Some(r) = crate::fmat::ring_of(&m)? {
                    let a = crate::fmat::lift(&m, &r)?;
                    return Ok(crate::ffield::value(crate::fmat::det(&a, &r)?));
                }
                let d = linalg::det(&m)?;
                if self.teaching() {
                    let md = crate::teach_algebra::det_note(&m, &calc::simplify(&d));
                    self.note2(crate::teach::plain(&md), md);
                }
                Ok(d)
            }
            "transpose" => {
                arity(1)?;
                let m = self.matrix_arg(&args[0], "transpose")?;
                Ok(Expr::Matrix(linalg::transpose(&m)))
            }
            "lu" => Err("use [L,U] = lu(A) or [L,U,P] = lu(A)".into()),
            "norm" => {
                let m = match self.eval(args.first().ok_or("norm takes a matrix")?)? {
                    Expr::Matrix(m) => m,
                    v if crate::qring::as_elem(&v).is_some() && args.len() == 1 => {
                        self.note("The field norm: the determinant of multiplication by the element (the product of its conjugates).");
                        return Ok(crate::qring::qnum(
                            crate::qring::as_elem(&v).unwrap().norm(),
                        ));
                    }
                    v if crate::quat::as_quat(&v).is_some() && args.len() == 1 => {
                        self.note("|q| = sqrt(a^2 + b^2 + c^2 + d^2); it is multiplicative: |p q| = |p| |q|.");
                        return Ok(crate::quat::as_quat(&v).unwrap().norm());
                    }
                    other => return Err(format!("norm needs a matrix, got {}", show(&other))),
                };
                let p = match args.get(1) {
                    None => "2".to_string(),
                    Some(Node::Ident(s)) => s.clone(),
                    Some(Node::Str(s)) => s.clone(),
                    Some(n) => show(&self.eval(n)?),
                };
                // a vector's length, exact: norm([1 1]) = sqrt(2). Each entry is
                // squared through abs, because a symbol may stand for a complex
                // number: norm([a b]) is sqrt(abs(a)^2 + abs(b)^2), which becomes
                // sqrt(a^2 + b^2) once a and b are known real.
                let (r, c) = linalg::dims(&m);
                if (r == 1 || c == 1) && p == "2" {
                    let sq = m
                        .iter()
                        .flatten()
                        .map(|x| {
                            build::pow(build::func(crate::expr::Func::Abs, x.clone()), Expr::int(2))
                        })
                        .collect();
                    return Ok(calc::simplify(&build::sqrt(calc::simplify(&build::add(
                        sq,
                    )))));
                }
                linalg::norm(&m, &p)
            }
            "eye" | "ones" | "zeros" | "rand" => {
                if args.is_empty() {
                    return Ok(match f {
                        "zeros" => Expr::zero(),
                        "rand" => Expr::float(rand_f64()),
                        _ => Expr::one(),
                    });
                }
                let n = self.size_arg(&args[0])?;
                let m = match args.get(1) {
                    Some(a) => self.size_arg(a)?,
                    None => n,
                };
                Ok(Expr::Matrix(match f {
                    "eye" => linalg::identity(n, m),
                    "ones" => linalg::filled(n, m, Expr::one()),
                    "zeros" => linalg::filled(n, m, Expr::zero()),
                    _ => (0..n)
                        .map(|_| (0..m).map(|_| Expr::float(rand_f64())).collect())
                        .collect(),
                }))
            }
            "linspace" | "logspace" => {
                if args.len() < 2 || args.len() > 3 {
                    return Err(format!("{}(a, b[, n])", f));
                }
                let a = self.eval(&args[0])?;
                let b = self.eval(&args[1])?;
                let n = match args.get(2) {
                    Some(x) => self.size_arg(x)?,
                    None => {
                        if f == "linspace" {
                            100
                        } else {
                            50
                        }
                    }
                };
                let (a, b) = (calc::evalf(&a), calc::evalf(&b));
                let (Some(a), Some(b)) = (a.num(), b.num()) else {
                    return Err(format!("{} needs numbers", f));
                };
                let (a, b) = (a.to_f64(), b.to_f64());
                let row: Vec<Expr> = (0..n)
                    .map(|k| {
                        let t = if n > 1 {
                            a + (b - a) * k as f64 / (n - 1) as f64
                        } else {
                            a
                        };
                        Expr::float(if f == "linspace" { t } else { 10f64.powf(t) })
                    })
                    .collect();
                Ok(Expr::Matrix(vec![row]))
            }
            "max" | "min" => {
                let mut vals = vec![];
                for a in args {
                    match self.eval(a)? {
                        Expr::Matrix(m) => vals.extend(m.into_iter().flatten()),
                        v => vals.push(v),
                    }
                }
                // a letter among scalars: held until numbers come in (plots, ODEs)
                if !vals.is_empty()
                    && vals.iter().all(|v| v.is_scalar())
                    && vals
                        .iter()
                        .any(|v| calc::evalf(v).num().is_none() && !v.symbols().is_empty())
                {
                    return Ok(crate::special::apply(f, vals));
                }
                let mut best: Option<(f64, Expr)> = None;
                for v in vals {
                    let x = calc::evalf(&v)
                        .num()
                        .ok_or_else(|| format!("{} needs numbers", f))?
                        .to_f64();
                    if best
                        .as_ref()
                        .is_none_or(|(b, _)| if f == "max" { x > *b } else { x < *b })
                    {
                        best = Some((x, v));
                    }
                }
                best.map(|b| b.1)
                    .ok_or_else(|| format!("{} needs arguments", f))
            }
            _ => match self.lang_call(f, args) {
                Some(r) => r,
                None => self.command_call(f, args),
            },
        }
    }

    /// f(a, b) for a user-defined f: the body evaluated with the parameters bound
    /// [x1 y1 ...] as a node when `a` is a variable that holds a row (or column) of
    /// two or more names that have no value
    fn names_held(&self, a: &Node) -> Option<Node> {
        let Node::Ident(v) = a else { return None };
        if self.hidden.iter().any(|h| h == v) {
            return None;
        }
        let Some(Expr::Matrix(m)) = self.vars.get(v) else {
            return None;
        };
        let items: Vec<&Expr> = m.iter().flatten().collect();
        if items.len() < 2 || !(m.len() == 1 || m.iter().all(|r| r.len() == 1)) {
            return None;
        }
        let names: Option<Vec<Node>> = items
            .iter()
            .map(|x| match x {
                Expr::Sym(n) if !self.vars.contains_key(n) => Some(Node::Ident(n.clone())),
                _ => None,
            })
            .collect();
        Some(Node::Matrix(vec![names?]))
    }

    fn call_either(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        if self.procs.contains_key(f) {
            return self
                .call_proc(f, args)?
                .ok_or_else(|| format!("{} gives no value", f));
        }
        self.call_user(f, args)
    }

    /// A user function that fails on a row or a column (f(x) := x^2 on
    /// [1 2 3]) is applied entry by entry: one result per entry, in the same
    /// shape. None when no argument is such a vector.
    fn call_entrywise(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        let mut vals = vec![];
        for a in args {
            vals.push(self.eval(a).ok()?);
        }
        let shape = |v: &Expr| match v {
            Expr::Matrix(m) if m.len() == 1 && m[0].len() > 1 => Some((true, m[0].len())),
            Expr::Matrix(m) if m.len() > 1 && m.iter().all(|r| r.len() == 1) => {
                Some((false, m.len()))
            }
            _ => None,
        };
        let shapes: Vec<Option<(bool, usize)>> = vals.iter().map(shape).collect();
        let (row, n) = shapes.iter().flatten().next().copied()?;
        if shapes.iter().flatten().any(|s| s.1 != n) {
            return None;
        }
        let mut out = vec![];
        for k in 0..n {
            let mut nodes = vec![];
            for (v, s) in vals.iter().zip(&shapes) {
                let x = match (v, s) {
                    (Expr::Matrix(m), Some((true, _))) => m[0][k].clone(),
                    (Expr::Matrix(m), Some((false, _))) => m[k][0].clone(),
                    _ => v.clone(),
                };
                nodes.push(match expr_node(&x) {
                    Ok(n) => n,
                    Err(e) => return Some(Err(e)),
                });
            }
            match self.call_either(f, &nodes) {
                Ok(y) => out.push(y),
                Err(_) => return None,
            }
        }
        Some(Ok(Expr::Matrix(if row {
            vec![out]
        } else {
            out.into_iter().map(|y| vec![y]).collect()
        })))
    }

    fn call_user(&mut self, f: &str, args: &[Node]) -> R<Expr> {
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
        self.depth += 1;
        let r = self.run_user(f.to_string(), vals);
        self.depth -= 1;
        r
    }

    /// Runs a user function. A call in tail position (the whole body, or a
    /// branch of an if that is the whole body) does not nest: the loop just
    /// rebinds the parameters, so f(n, k) := if(..., k, f(n, k + 1)) can run
    /// millions of steps.
    fn run_user(&mut self, mut f: String, mut vals: Vec<Expr>) -> R<Expr> {
        let mut steps: u64 = 0;
        loop {
            let (params, body) = self.funcs.get(&f).cloned().unwrap();
            if params.len() != vals.len() {
                return Err(format!(
                    "{} takes {} argument{}",
                    f,
                    params.len(),
                    if params.len() == 1 { "" } else { "s" }
                ));
            }
            let saved: Vec<Option<Expr>> =
                params.iter().map(|p| self.vars.get(p).cloned()).collect();
            let hidden = self.hidden.clone();
            self.hidden.retain(|h| !params.contains(h));
            let settled = self.settled.len();
            self.settled.extend(params.iter().cloned());
            for (p, v) in params.iter().zip(vals) {
                self.vars.insert(p.clone(), v);
            }
            let r = self.tail(&body);
            self.settled.truncate(settled);
            self.hidden = hidden;
            for (p, v) in params.iter().zip(saved) {
                match v {
                    Some(v) => self.vars.insert(p.clone(), v),
                    None => self.vars.remove(p),
                };
            }
            match r? {
                Tail::Value(e) => return Ok(e),
                Tail::Call(g, v) => {
                    steps += 1;
                    if steps > 10_000_000 {
                        return Err(format!(
                            "{}: still running after 10 million steps (does the recursion stop?)",
                            g
                        ));
                    }
                    f = g;
                    vals = v;
                }
            }
        }
    }

    fn tail(&mut self, node: &Node) -> R<Tail> {
        if let Node::Call(name, args) = node {
            if self.funcs.contains_key(name) {
                let mut vals = vec![];
                for a in args {
                    vals.push(self.eval(a)?);
                }
                return Ok(Tail::Call(name.clone(), vals));
            }
            if name == "piecewise" && !self.funcs.contains_key(name) {
                return self.tail(&piecewise_node(args)?);
            }
            if name == "if" && args.len() == 3 {
                let c = self.eval(&args[0])?;
                let pick = match c {
                    Expr::Bool(b) => b,
                    Expr::Num(n) => !n.is_zero(),
                    Expr::Apply(ref op, ref v)
                        if crate::special::is_held_logic(op, v.len())
                            && op != "max"
                            && op != "min" =>
                    {
                        let a = self.eval(&args[1])?;
                        let b = self.eval(&args[2])?;
                        return Ok(Tail::Value(crate::special::apply(
                            "if",
                            vec![c.clone(), a, b],
                        )));
                    }
                    other => {
                        return Err(format!(
                            "if: can't tell whether {} is true or false",
                            show(&other)
                        ));
                    }
                };
                return self.tail(&args[if pick { 1 } else { 2 }]);
            }
        }
        Ok(Tail::Value(self.eval(node)?))
    }

    /// d(y, t), d(y, t, 2): the derivative of a function y at t (an unknown
    /// one stays symbolic), or d(expr, x[, k]) the k-th derivative of expr
    fn d_call(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: d(y, t) or d(y, t, k): the (k-th) derivative of the function y at t (y may be unknown); d(expr, x[, k]) differentiates expr with respect to x";
        if args.len() != 2 && args.len() != 3 {
            return Err(usage.into());
        }
        let k = match args.get(2) {
            None => 1,
            Some(n) => match self.eval(n)?.num().and_then(|v| v.as_int()) {
                Some(k) if (1..=50).contains(&k) => k as usize,
                _ => return Err("d(y, t, k): k is a whole number from 1 to 50".into()),
            },
        };
        if let Node::Ident(y) = &args[0] {
            let bound = self.vars.contains_key(y) || self.hidden.contains(y);
            if let Some((params, body)) = self.funcs.get(y).cloned() {
                if params.len() != 1 {
                    return Err(format!(
                        "d({}, ...): {} takes {} arguments; write d({}(...), x) for a partial derivative",
                        y,
                        y,
                        params.len(),
                        y
                    ));
                }
                let p = &params[0];
                let mut e = self.eval_hidden(&body, std::slice::from_ref(p))?;
                for _ in 0..k {
                    e = calc::deriv(&e, p);
                }
                let v = self.eval(&args[1])?;
                return Ok(calc::subst(&e, p, &v));
            }
            let same = matches!(&args[1], Node::Ident(t) if t == y);
            if !bound && !same && !matches!(y.as_str(), "pi" | "e" | "i" | "inf") {
                let at = self.eval(&args[1])?;
                return Ok(Expr::Apply(format!("{}{}", y, "'".repeat(k)), vec![at]));
            }
        }
        let x = match &args[1] {
            Node::Ident(n) => n.clone(),
            _ => return Err("d(expr, x): x must be a variable name".into()),
        };
        let e0 = self.eval_hidden(&args[0], std::slice::from_ref(&x))?;
        let mut e = e0.clone();
        for _ in 0..k {
            e = calc::deriv(&e, &x);
        }
        // f(x) dirac(x - a) = f(a) dirac(x - a): (x - 2)^2 dirac(x - 2) is 0
        if crate::steps::has_steps(&e, Some(&x)) {
            e = crate::steps::macaulay(&calc::simplify(&crate::steps::sift(&e)));
        }
        if k == 1 {
            self.teach_diff(&e0, &x, &e);
        }
        Ok(e)
    }

    /// explain = "teach": the derivative rule by rule
    fn teach_diff(&mut self, y: &Expr, x: &str, r: &Expr) {
        if self.teaching() && self.calls <= 1 && !matches!(y, Expr::Matrix(_)) {
            let shown = calc::simplify(r);
            let md = crate::calculus::diff_teach(y, x, &shown);
            self.note2(crate::teach::plain(&md), md);
        }
    }

    /// Value of a variable; stored expressions pick up values assigned later
    /// (K = gausscurvature(t); R = 2; K uses R = 2)
    pub(crate) fn lookup(&self, name: &str) -> Expr {
        if self.hidden.iter().any(|h| h == name) {
            return Expr::Sym(name.to_string());
        }
        match self.vars.get(name) {
            None => Expr::Sym(name.to_string()),
            Some(v @ (Expr::Obj(_) | Expr::Bool(_) | Expr::Str(_) | Expr::Num(_))) => v.clone(),
            Some(v) if self.settled.iter().any(|p| p == name) => v.clone(),
            Some(v) => self.resolve(v, &mut vec![name.to_string()]),
        }
    }

    /// Substitute the values of bound symbols (but not hidden ones, nor the
    /// names in `stack`, which guards against x = x + 1 loops)
    pub(crate) fn resolve(&self, e: &Expr, stack: &mut Vec<String>) -> Expr {
        match e {
            Expr::Sym(s) => {
                if stack.contains(s) || self.hidden.contains(s) || self.sealed.contains(s) {
                    return e.clone();
                }
                match self.vars.get(s) {
                    Some(v) if v.is_scalar() && self.settled.contains(s) => v.clone(),
                    Some(v) if v.is_scalar() && v != e => {
                        stack.push(s.clone());
                        let r = self.resolve(v, stack);
                        stack.pop();
                        r
                    }
                    _ => e.clone(),
                }
            }
            // a rule's letters are its own: rule(f(a + b), f(a)*f(b), [a, b]) keeps a and b
            Expr::Apply(f, _) if f == "rule" => e.clone(),
            Expr::Num(_) | Expr::Const(_) | Expr::Bool(_) | Expr::Str(_) | Expr::Obj(_) => {
                e.clone()
            }
            // a matrix of plain numbers (fast for large arrays)
            Expr::Matrix(m)
                if m.iter().flatten().all(|x| {
                    matches!(
                        x,
                        Expr::Num(_) | Expr::Const(_) | Expr::Bool(_) | Expr::Str(_)
                    )
                }) =>
            {
                e.clone()
            }
            _ => {
                if e.symbols().iter().all(|s| {
                    !self.vars.contains_key(s) || self.hidden.contains(s) || stack.contains(s)
                }) {
                    return e.clone();
                }
                e.map_children(&mut |c| self.resolve(c, stack))
            }
        }
    }

    /// Evaluate with some names temporarily unbound
    /// a stored variable used in n that holds Euler's number e, when e is one of
    /// the unknowns: the stored e was meant as that unknown, but it was taken as
    /// the constant when it was stored
    fn frozen_e(&self, n: &Node, names: &[String]) -> Option<String> {
        if !names.iter().any(|x| x == "e") || self.vars.get("e") != Some(&Expr::Const(Const::E)) {
            return None;
        }
        fn bare_e(v: &Expr) -> bool {
            match v {
                Expr::Const(Const::E) => true,
                // e^2 written for the unknown e; exp(-k*t) is fine
                Expr::Pow(b, x) if **b == Expr::Const(Const::E) => x.is_number(),
                Expr::Pow(a, b) => bare_e(a) || bare_e(b),
                Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) | Expr::Held(_, v) => {
                    v.iter().any(bare_e)
                }
                Expr::Func(_, a) => bare_e(a),
                Expr::Matrix(m) => m.iter().flatten().any(bare_e),
                _ => false,
            }
        }
        let mut ids = vec![];
        all_idents(n, &mut ids);
        ids.into_iter()
            .filter(|id| id != "e" && !names.contains(id))
            .find(|id| self.vars.get(id).is_some_and(bare_e))
    }

    /// true for the error of a loop stopped by grow_limit: the caller can then
    /// run the expression at each point instead (plot, fsolve)
    pub(crate) fn grew(e: &str) -> bool {
        e.contains(GROWS)
    }

    pub(crate) fn eval_hidden(&mut self, n: &Node, names: &[String]) -> R<Expr> {
        if let Some(stored) = self.frozen_e(n, names) {
            return Err(format!(
                "e is an unknown here, but {s} was stored when e meant Euler's number (2.718...), so the e in {s} stays that number. Call the unknown something else, such as E or e1, and store {s} again with that name",
                s = stored
            ));
        }
        let k = self.hidden.len();
        self.hidden.extend(names.iter().cloned());
        let limit = self.grow_limit.replace(GROW_LIMIT);
        let r = self.eval(n);
        self.grow_limit = limit;
        self.hidden.truncate(k);
        r
    }

    fn size_arg(&mut self, n: &Node) -> R<usize> {
        let v = self.eval(n)?;
        v.num()
            .filter(|n| n.is_integer() && !n.is_negative())
            .map(|n| n.to_f64() as usize)
            .ok_or_else(|| format!("{} is not a valid size", show(&v)))
    }
}

/// terms a loop's variable may have inside eval_hidden
const GROW_LIMIT: usize = 20000;
pub(crate) const GROWS: &str = "builds an ever larger formula";

fn type_name(v: &Expr) -> String {
    match v {
        Expr::Num(_) => "Scalar".into(),
        Expr::Bool(_) => "Boolean".into(),
        Expr::Matrix(m) => format!(
            "Matrix:{}(r),{}(c)",
            m.len(),
            m.first().map_or(0, |r| r.len())
        ),
        Expr::Sym(_) => "Variable".into(),
        Expr::Str(_) => "String".into(),
        Expr::Obj(o) => o.kind().into(),
        _ => "Expression".into(),
    }
}

thread_local!(static RAND_STATE: std::cell::Cell<u64> = const { std::cell::Cell::new(0) });

/// Seed the generator behind rand(); hosts without a clock (WebAssembly) call this
pub fn seed_random(seed: u64) {
    RAND_STATE.with(|s| s.set(seed | 1));
}

fn clock_seed() -> u64 {
    #[cfg(target_arch = "wasm32")]
    {
        0x9e37_79b9_7f4a_7c15
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map_or(1, |d| d.as_nanos() as u64)
            | 1
    }
}

pub(crate) fn rand_f64() -> f64 {
    RAND_STATE.with(|s| {
        let mut x = s.get();
        if x == 0 {
            x = clock_seed();
        }
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        s.set(x);
        (x >> 11) as f64 / (1u64 << 53) as f64
    })
}

pub(crate) fn truthy(e: &Expr) -> R<bool> {
    match e {
        Expr::Bool(b) => Ok(*b),
        Expr::Num(n) => Ok(!n.is_zero()),
        // a matrix is true when every entry is
        Expr::Matrix(m) if !m.is_empty() => {
            for x in m.iter().flatten() {
                if !truthy(x)? {
                    return Ok(false);
                }
            }
            Ok(true)
        }
        other => Err(format!("{} is not a boolean", show(other))),
    }
}

enum Tail {
    Value(Expr),
    Call(String, Vec<Expr>),
}

fn elementwise(a: &Expr, f: &dyn Fn(&Expr) -> Expr) -> R<Expr> {
    match a {
        Expr::Matrix(m) => Ok(Expr::Matrix(linalg::map(m, f))),
        v if v.is_scalar() => Ok(f(v)),
        v => Err(format!("can't apply a function to {}", show(v))),
    }
}

/// +1 or -1 for inf, -inf, 3*inf or a float infinity; None for anything else
fn inf_sign(e: &Expr) -> Option<i8> {
    let sign = |n: &crate::num::Number| if n.is_negative() { -1 } else { 1 };
    match e {
        Expr::Sym(s) if s == "inf" => Some(1),
        Expr::Num(n) if !n.is_exact() && n.to_f64().is_infinite() => Some(sign(n)),
        Expr::Mul(f) if f.len() == 2 && matches!(&f[1], Expr::Sym(s) if s == "inf") => {
            match &f[0] {
                Expr::Num(n) if !n.is_zero() => Some(sign(n)),
                _ => None,
            }
        }
        _ => None,
    }
}

/// NaN for the forms with no value: 0/0, inf - inf, inf/inf and 0*inf
/// (simplifying would give 0 or 1 for them, which hides the problem)
fn undefined(op: Op, a: &Expr, b: &Expr) -> Option<Expr> {
    let zero = |e: &Expr| matches!(e, Expr::Num(n) if n.is_zero());
    let nan = match op {
        Op::Add => matches!((inf_sign(a), inf_sign(b)), (Some(p), Some(q)) if p != q),
        Op::Sub => matches!((inf_sign(a), inf_sign(b)), (Some(p), Some(q)) if p == q),
        Op::Mul => (zero(a) && inf_sign(b).is_some()) || (inf_sign(a).is_some() && zero(b)),
        Op::Div => (zero(a) && zero(b)) || (inf_sign(a).is_some() && inf_sign(b).is_some()),
        _ => false,
    };
    nan.then(|| Expr::float(f64::NAN))
}

/// Arithmetic on scalars and matrices
/// piecewise(c1, a1, c2, a2, ..., otherwise) is if(c1, a1, if(c2, a2, ... otherwise))
fn piecewise_node(args: &[Node]) -> R<Node> {
    if args.len() < 3 || args.len() % 2 == 0 {
        return Err("usage: piecewise(condition1, value1, condition2, value2, ..., otherwise): the value of the first condition that holds, and the last value when none does".into());
    }
    let mut node = args[args.len() - 1].clone();
    for pair in args[..args.len() - 1].chunks(2).rev() {
        node = Node::Call("if".into(), vec![pair[0].clone(), pair[1].clone(), node]);
    }
    Ok(node)
}

/// true is 1 and false is 0, also inside a matrix
fn bool_as_number(e: Expr) -> Expr {
    match e {
        Expr::Bool(t) => Expr::int(t as i128),
        Expr::Matrix(ref rows) if rows.iter().flatten().any(|x| matches!(x, Expr::Bool(_))) => e
            .map_children(&mut |x| match x {
                Expr::Bool(t) => Expr::int(*t as i128),
                other => other.clone(),
            }),
        other => other,
    }
}

pub fn arith(op: Op, a: Expr, b: Expr) -> R<Expr> {
    use Expr::Matrix as M;
    // two exact fractions: straight to the number rules (a loop over indices and counts)
    if let (Expr::Num(x @ Number::Rat(..)), Expr::Num(y @ Number::Rat(..))) = (&a, &b) {
        match op {
            Op::Add => return Ok(Expr::Num(x.add(y))),
            Op::Sub => return Ok(Expr::Num(x.sub(y))),
            Op::Mul => return Ok(Expr::Num(x.mul(y))),
            Op::Pow | Op::EPow if matches!(y, Number::Rat(1..=64, 1)) => {
                if let Some(p) = x.pow(y) {
                    return Ok(Expr::Num(p));
                }
            }
            _ => {}
        }
    }
    // "x = " + 3 joins text
    if op == Op::Add && (matches!(a, Expr::Str(_)) || matches!(b, Expr::Str(_))) {
        return Ok(Expr::Str(format!(
            "{}{}",
            crate::print::show(&a),
            crate::print::show(&b)
        )));
    }
    // in arithmetic a truth value counts as 1 (true) or 0 (false), as entry-by-entry
    // comparisons already give: (x > 0)*x, sum of conditions, a count in a loop
    let (a, b) = (bool_as_number(a), bool_as_number(b));
    if crate::tensor::as_tensor(&a).is_some() || crate::tensor::as_tensor(&b).is_some() {
        return crate::tensor::arith(op, &a, &b);
    }
    // matrices over a finite ring: exact arithmetic in the ring
    if matches!(
        op,
        Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Solve | Op::Pow
    ) && (matches!(a, M(_)) || matches!(b, M(_)))
    {
        let pr = match crate::pmat::ring_of_expr(&a)? {
            Some(r) => Some(r),
            None => crate::pmat::ring_of_expr(&b)?,
        };
        // a polynomial over a ring times a matrix over that ring
        let pr = pr.or_else(|| match (&a, &b) {
            (M(_), p) | (p, M(_)) => crate::rpoly::as_poly(p).map(|q| q.ring.clone()),
            _ => None,
        });
        if let Some(r) = pr {
            return crate::pmat::arith(op, &a, &b, &r);
        }
        let r = match crate::fmat::ring_of_expr(&a)? {
            Some(r) => Some(r),
            None => crate::fmat::ring_of_expr(&b)?,
        };
        if let Some(r) = r {
            return crate::fmat::arith(op, &a, &b, &r);
        }
    }
    // elementwise .* ./ .^
    if matches!(op, Op::EMul | Op::EDiv | Op::EPow) {
        let scalar = match op {
            Op::EMul => Op::Mul,
            Op::EDiv => Op::Div,
            _ => Op::Pow,
        };
        // two numbers: straight to the number rules (fast for large arrays)
        let one = |p: Expr, q: Expr| -> R<Expr> {
            match (scalar, &p, &q) {
                (Op::Mul, Expr::Num(_), Expr::Num(_)) => Ok(mul2(p, q)),
                // an exact number to a small whole power: V.^4 over a long vector
                (
                    Op::Pow,
                    Expr::Num(x @ Number::Rat(..)),
                    Expr::Num(y @ Number::Rat(1..=64, 1)),
                ) => match x.pow(y) {
                    Some(r) => Ok(Expr::Num(r)),
                    None => arith(scalar, p, q),
                },
                (Op::Div, Expr::Num(_), Expr::Num(y)) if !y.is_zero() => Ok(div(p, q)),
                _ => arith(scalar, p, q),
            }
        };
        return match (a, b) {
            (M(x), M(y)) => {
                let (dx, dy) = (linalg::dims(&x), linalg::dims(&y));
                if dx != dy {
                    return Err(format!(
                        "elementwise {}: sizes differ ({}x{} and {}x{})",
                        match op {
                            Op::EMul => ".*",
                            Op::EDiv => "./",
                            _ => ".^",
                        },
                        dx.0,
                        dx.1,
                        dy.0,
                        dy.1
                    ));
                }
                let mut out = vec![];
                for (rx, ry) in x.into_iter().zip(y) {
                    let mut row = vec![];
                    for (p, q) in rx.into_iter().zip(ry) {
                        row.push(one(p, q)?);
                    }
                    out.push(row);
                }
                Ok(M(out))
            }
            (M(x), s) => {
                let mut out = vec![];
                for r in x {
                    let mut row = vec![];
                    for p in r {
                        row.push(one(p, s.clone())?);
                    }
                    out.push(row);
                }
                Ok(M(out))
            }
            (s, M(x)) => {
                let mut out = vec![];
                for r in x {
                    let mut row = vec![];
                    for p in r {
                        row.push(one(s.clone(), p)?);
                    }
                    out.push(row);
                }
                Ok(M(out))
            }
            (x, y) => arith(scalar, x, y),
        };
    }
    if (crate::quat::as_quat(&a).is_some() || crate::quat::as_quat(&b).is_some())
        && !matches!(&a, M(_))
        && !matches!(&b, M(_))
    {
        return crate::quat::arith(op, &a, &b);
    }
    if (crate::qring::as_elem(&a).is_some() || crate::qring::as_elem(&b).is_some())
        && !matches!(&a, M(_))
        && !matches!(&b, M(_))
    {
        return crate::qring::arith(op, &a, &b);
    }
    if crate::rpoly::claims(&a, &b) {
        return crate::rpoly::arith(op, &a, &b);
    }
    if crate::ffield::as_elem(&a).is_some() || crate::ffield::as_elem(&b).is_some() {
        if !matches!(&a, M(_)) && !matches!(&b, M(_)) {
            return crate::ffield::arith(op, &a, &b);
        }
    }
    for v in [&a, &b] {
        if matches!(v, Expr::Str(_)) {
            return Err(format!("can't do arithmetic with {}", show(v)));
        }
    }
    // quantities with units: dimension checks, conversions, cancelling
    if !matches!(&a, M(_))
        && !matches!(&b, M(_))
        && (crate::units::has_units(&a) || crate::units::has_units(&b))
    {
        match op {
            Op::Add | Op::Sub => {
                if let Some(r) = crate::units::add(&a, &b, op == Op::Sub)? {
                    return Ok(r);
                }
            }
            Op::Pow => {
                if let Some(r) = crate::units::pow(&a, &b) {
                    return Ok(crate::units::tidy(r));
                }
                if crate::units::has_units(&b) {
                    return Err(format!(
                        "{}^{}: an exponent can't have units",
                        show(&a),
                        show(&b)
                    ));
                }
            }
            Op::Mul => return Ok(crate::units::tidy(mul2(a, b))),
            Op::Div => return Ok(crate::units::tidy(div(a, b))),
            _ => {}
        }
    }
    Ok(match (op, a, b) {
        (Op::Tilde, _, _) => {
            return Err("y ~ x is a model formula; use it inside fit(...) or anova(...)".into());
        }
        (Op::Add, M(x), M(y)) => M(linalg::zip(&x, &y, "sum", |p, q| {
            undefined(Op::Add, p, q).unwrap_or_else(|| add2(p.clone(), q.clone()))
        })?),
        (Op::Sub, M(x), M(y)) => M(linalg::zip(&x, &y, "difference", |p, q| {
            undefined(Op::Sub, p, q).unwrap_or_else(|| sub(p.clone(), q.clone()))
        })?),
        (Op::Add, M(x), s) | (Op::Add, s, M(x)) => M(linalg::map(&x, |p| {
            undefined(Op::Add, p, &s).unwrap_or_else(|| add2(p.clone(), s.clone()))
        })),
        (Op::Sub, M(x), s) => M(linalg::map(&x, |p| {
            undefined(Op::Sub, p, &s).unwrap_or_else(|| sub(p.clone(), s.clone()))
        })),
        (Op::Sub, s, M(x)) => M(linalg::map(&x, |p| {
            undefined(Op::Sub, &s, p).unwrap_or_else(|| sub(s.clone(), p.clone()))
        })),
        (Op::Mul, M(x), M(y)) => {
            let r = linalg::matmul(&x, &y)?;
            // a row times a column is a number (the dot product)
            if x.len() == 1 && x[0].len() > 1 && r.len() == 1 && r[0].len() == 1 {
                r[0][0].clone()
            } else {
                M(r)
            }
        }
        (Op::Mul, M(x), s) => M(linalg::map(&x, |p| {
            undefined(Op::Mul, p, &s).unwrap_or_else(|| mul2(p.clone(), s.clone()))
        })),
        (Op::Mul, s, M(x)) => M(linalg::map(&x, |p| {
            undefined(Op::Mul, &s, p).unwrap_or_else(|| mul2(s.clone(), p.clone()))
        })),
        (Op::Div, M(x), M(y)) => M(linalg::matmul(&x, &linalg::inverse(&y)?)?),
        (Op::Div, M(x), s) => M(linalg::map(&x, |p| {
            undefined(Op::Div, p, &s).unwrap_or_else(|| div(p.clone(), s.clone()))
        })),
        (Op::Div, _, M(_)) => return Err("can't divide by a matrix; use inv(A)".into()),
        (Op::Solve, M(x), M(y))
            if (x.iter().chain(&y).flatten().any(crate::vcalc::has_float))
                && x.iter().chain(&y).flatten().all(|e| e.symbols().is_empty()) =>
        {
            // decimals: solve with the exact fractions they stand for (no rounding
            // noise), then give decimals back
            let ex = |m: &linalg::Mat| linalg::map(m, crate::vcalc::exactify);
            let (xe, ye) = (ex(&x), ex(&y));
            // a float with no short decimal form (1e-9, 1/3.0) stays a float: solve those numerically
            // (asking arith again would come straight back here)
            if xe.iter().chain(&ye).flatten().any(crate::vcalc::has_float) {
                return Ok(M(linalg::map(&linalg::solve(&x, &y)?, calc::evalf)));
            }
            let r = arith(Op::Solve, M(xe), M(ye))?;
            match r {
                M(m) => M(linalg::map(&m, calc::evalf)),
                o => o,
            }
        }
        (Op::Solve, M(x), M(y)) if linalg::dims(&x).0 > linalg::dims(&x).1 => {
            // more equations than unknowns: least squares, A^T A x = A^T b
            let xt = linalg::transpose(&x);
            let n = linalg::matmul(&xt, &x)?;
            let r = linalg::matmul(&xt, &y)?;
            M(linalg::solve(&n, &r).map_err(|_| {
                "A\\b: the columns of A are dependent, so the least squares solution is not unique".to_string()
            })?)
        }
        (Op::Solve, M(x), M(y)) => M(linalg::solve(&x, &y)?),
        (Op::Solve, ..) => return Err("A\\b needs two matrices".into()),
        (Op::Pow, M(x), s) => {
            let n = s
                .num()
                .and_then(|n| n.as_int())
                .ok_or("matrix powers must be integers")?;
            let base = if n < 0 {
                linalg::inverse(&x)?
            } else {
                x.clone()
            };
            let (r, c) = linalg::dims(&x);
            if r != c {
                return Err("only square matrices have powers".into());
            }
            let mut acc = linalg::identity(r, r);
            for _ in 0..n.abs() {
                acc = linalg::matmul(&acc, &base)?;
            }
            M(acc)
        }
        (Op::Pow, _, M(_)) => return Err("matrix exponents are not supported".into()),
        (op @ (Op::Add | Op::Sub | Op::Mul | Op::Div), x, y) if undefined(op, &x, &y).is_some() => {
            Expr::float(f64::NAN)
        }
        (Op::Add, x, y) => add2(x, y),
        (Op::Sub, x, y) => sub(x, y),
        (Op::Mul, x, y) => mul2(x, y),
        (Op::Div, x, y) => div(x, y),
        (Op::Pow, x, y) => pow(x, y),
        (Op::EMul | Op::EDiv | Op::EPow, ..) => unreachable!(),
        (
            Op::And
            | Op::Or
            | Op::Eq
            | Op::Ne
            | Op::EEq
            | Op::ENe
            | Op::Lt
            | Op::Gt
            | Op::Le
            | Op::Ge,
            ..,
        ) => {
            return Err("comparisons are not arithmetic".into());
        }
    })
}

/// whether an expression is built only of numbers, names, sums, products and powers, so
/// that two copies of it are equal whatever the names stand for
fn same_is_equal(e: &Expr) -> bool {
    match e {
        Expr::Num(n) => n.is_exact() || n.to_f64().is_finite(),
        Expr::Sym(_) => true,
        Expr::Add(v) | Expr::Mul(v) => v.iter().all(same_is_equal),
        Expr::Pow(b, p) => same_is_equal(b) && same_is_equal(p),
        _ => false,
    }
}

/// a == b, a < b, ...: true or false when that can be decided; a symbolic
/// a == b stays an equation (for solve, dsolve and implicitplot)
pub fn compare(op: Op, a: Expr, b: Expr) -> R<Expr> {
    // a list and one value compare entry by entry, as a vector and a number do:
    // a.type == "closed" is 1 for each closed airport
    if matches!(op, Op::Eq | Op::Ne) {
        let one = |e: &Expr| crate::lang::as_list(e).is_none() && !matches!(e, Expr::Matrix(_));
        if (crate::lang::as_list(&a).is_some() && one(&b))
            || (crate::lang::as_list(&b).is_some() && one(&a))
        {
            return compare_entries(op == Op::Eq, a, b);
        }
    }
    // NaN (a missing value) is equal to nothing, itself included, and in no order
    let nan = |e: &Expr| matches!(e, Expr::Num(n) if !n.is_exact() && n.to_f64().is_nan());
    if nan(&a) || nan(&b) {
        if !matches!(a, Expr::Matrix(_)) && !matches!(b, Expr::Matrix(_)) {
            return Ok(Expr::Bool(op == Op::Ne));
        }
    }
    // 3 m > 200 cm: compare the difference with 0
    if !matches!(a, Expr::Matrix(_))
        && !matches!(b, Expr::Matrix(_))
        && (crate::units::has_units(&a) || crate::units::has_units(&b))
    {
        let (a0, b0) = (a.clone(), b.clone());
        let d = arith(Op::Sub, a, b)?;
        let c = match crate::units::split(&d) {
            Some((c, _)) if !crate::units::has_units(&c) => c,
            // an equation with unknowns, 2 kN*x == 10 kN*m: kept for solve
            _ if op == Op::Eq
                && d.symbols()
                    .iter()
                    .any(|s| crate::units::unit_name(s).is_none()) =>
            {
                return Ok(Expr::Apply("==".into(), vec![a0, b0]));
            }
            _ => return Err(format!("can't compare quantities with units {}", show(&d))),
        };
        return compare(op, c, Expr::int(0));
    }
    if crate::rpoly::as_poly(&a).is_some() || crate::rpoly::as_poly(&b).is_some() {
        let eq = crate::rpoly::equal(&a, &b)?;
        return match op {
            Op::Eq => Ok(Expr::Bool(eq)),
            Op::Ne => Ok(Expr::Bool(!eq)),
            _ => Err("polynomials over a finite ring can't be ordered".into()),
        };
    }
    if crate::ffield::as_elem(&a).is_some() || crate::ffield::as_elem(&b).is_some() {
        let eq = crate::ffield::equal(&a, &b)?;
        return match op {
            Op::Eq => Ok(Expr::Bool(eq)),
            Op::Ne => Ok(Expr::Bool(!eq)),
            _ => Err("elements of a finite ring can't be ordered".into()),
        };
    }
    if crate::quat::as_quat(&a).is_some() || crate::quat::as_quat(&b).is_some() {
        let eq = crate::quat::equal(&a, &b)?;
        return match op {
            Op::Eq => Ok(Expr::Bool(eq)),
            Op::Ne => Ok(Expr::Bool(!eq)),
            _ => Err("quaternions can't be ordered".into()),
        };
    }
    if crate::qring::as_elem(&a).is_some() || crate::qring::as_elem(&b).is_some() {
        let eq = crate::qring::equal(&a, &b)?;
        return match op {
            Op::Eq => Ok(Expr::Bool(eq)),
            Op::Ne => Ok(Expr::Bool(!eq)),
            _ => Err("elements of a finite ring can't be ordered".into()),
        };
    }
    if let (Expr::Bool(_), _) | (_, Expr::Bool(_)) | (Expr::Str(_), _) | (_, Expr::Str(_)) =
        (&a, &b)
    {
        return match op {
            Op::Eq => Ok(Expr::Bool(a == b)),
            Op::Ne => Ok(Expr::Bool(a != b)),
            _ => Err("only numbers can be ordered".into()),
        };
    }
    // a matrix and a number compare entry by entry: [1 3 2 3] == 3 gives [0, 1, 0, 1]
    if matches!(op, Op::Eq | Op::Ne) && (a.is_matrix() != b.is_matrix()) {
        let as01 = |r: R<Expr>| -> R<Expr> {
            match r? {
                Expr::Bool(t) => Ok(Expr::int(t as i128)),
                // letters in an entry: the entry stays a relation, x >= 0 for a vector x of
                // names gives one relation per entry (constraints for minimize)
                r @ Expr::Apply(..) => Ok(r),
                _ => Err("comparisons in a matrix need numbers".into()),
            }
        };
        let (m, y, flip) = match (&a, &b) {
            (Expr::Matrix(m), y) => (m, y, false),
            (y, Expr::Matrix(m)) => (m, y, true),
            _ => unreachable!(),
        };
        let rows: Vec<Vec<Expr>> = m
            .iter()
            .map(|r| {
                r.iter()
                    .map(|x| {
                        let (p, q) = if flip {
                            (y.clone(), x.clone())
                        } else {
                            (x.clone(), y.clone())
                        };
                        as01(compare(op, p, q))
                    })
                    .collect::<R<_>>()
            })
            .collect::<R<_>>()?;
        return Ok(Expr::Matrix(rows));
    }
    // elementwise order comparisons: [1 2 3] < 2 gives [1, 0, 0]
    if matches!(op, Op::Lt | Op::Gt | Op::Le | Op::Ge) {
        let as01 = |r: R<Expr>| -> R<Expr> {
            match r? {
                Expr::Bool(t) => Ok(Expr::int(t as i128)),
                // letters in an entry: the entry stays a relation, x >= 0 for a vector x of
                // names gives one relation per entry (constraints for minimize)
                r @ Expr::Apply(..) => Ok(r),
                _ => Err("comparisons in a matrix need numbers".into()),
            }
        };
        match (&a, &b) {
            (Expr::Matrix(m), Expr::Matrix(n)) => {
                if m.len() != n.len() || m.iter().zip(n).any(|(r, s)| r.len() != s.len()) {
                    return Err("compared matrices must have the same size".into());
                }
                let rows: Vec<Vec<Expr>> = m
                    .iter()
                    .zip(n)
                    .map(|(r, s)| {
                        r.iter()
                            .zip(s)
                            .map(|(x, y)| as01(compare(op, x.clone(), y.clone())))
                            .collect::<R<_>>()
                    })
                    .collect::<R<_>>()?;
                return Ok(Expr::Matrix(rows));
            }
            (Expr::Matrix(m), y) => {
                let rows: Vec<Vec<Expr>> = m
                    .iter()
                    .map(|r| {
                        r.iter()
                            .map(|x| as01(compare(op, x.clone(), y.clone())))
                            .collect::<R<_>>()
                    })
                    .collect::<R<_>>()?;
                return Ok(Expr::Matrix(rows));
            }
            (x, Expr::Matrix(n)) => {
                let rows: Vec<Vec<Expr>> = n
                    .iter()
                    .map(|r| {
                        r.iter()
                            .map(|y| as01(compare(op, x.clone(), y.clone())))
                            .collect::<R<_>>()
                    })
                    .collect::<R<_>>()?;
                return Ok(Expr::Matrix(rows));
            }
            _ => {}
        }
    }
    if let (Expr::Matrix(_), _) | (_, Expr::Matrix(_)) = (&a, &b) {
        // equal matrices: same shape and entries that simplify to the same value
        let same = || -> bool {
            match (&a, &b) {
                (Expr::Matrix(x), Expr::Matrix(y)) => {
                    x.len() == y.len()
                        && x.iter().zip(y).all(|(r, s)| {
                            r.len() == s.len()
                                && r.iter().zip(s).all(|(p, q)| {
                                    p == q
                                        || matches!(
                                            compare(Op::Eq, p.clone(), q.clone()),
                                            Ok(Expr::Bool(true))
                                        )
                                })
                        })
                }
                _ => false,
            }
        };
        return match op {
            Op::Eq => Ok(Expr::Bool(same())),
            Op::Ne => Ok(Expr::Bool(!same())),
            _ => Err("matrices can't be ordered".into()),
        };
    }
    let num = |e: &Expr| calc::evalf(e).num().map(|n| n.to_f64());
    // a float is a binary number: it equals another number only when the two floats are the
    // same, with no tolerance (0.1 + 0.2 in floats is not 0.3 in floats, as in the hardware)
    if matches!(op, Op::Eq | Op::Ne)
        && (crate::vcalc::has_float(&a) || crate::vcalc::has_float(&b))
        && a.symbols().is_empty()
        && b.symbols().is_empty()
        && !a.contains_const_i()
        && !b.contains_const_i()
    {
        if let (Some(x), Some(y)) = (num(&a), num(&b)) {
            return Ok(Expr::Bool((x == y) == (op == Op::Eq)));
        }
    }
    // the same expression on both sides is equal without working out a - b, which for
    // two sums of 100,000 terms simplifies each term (floats were compared above, and
    // infinities take the path below, as they did)
    if matches!(op, Op::Eq | Op::Ne) && a == b && same_is_equal(&a) {
        return Ok(Expr::Bool(op == Op::Eq));
    }
    let d = calc::simplify(&sub(a.clone(), b.clone()));
    match op {
        Op::Eq | Op::Ne => {
            let same = if d.is_zero() {
                Some(true)
            } else if d.symbols().is_empty() && !d.contains_sym("i") {
                num(&d).map(|v| v.abs() < 1e-12 * (1.0 + num(&a).unwrap_or(0.0).abs()))
            } else {
                None
            };
            match (same, op) {
                (Some(s), Op::Eq) => Ok(Expr::Bool(s)),
                (Some(s), _) => Ok(Expr::Bool(!s)),
                (None, Op::Eq) => Ok(Expr::Apply("==".into(), vec![a, b])),
                (None, _) => Err(format!("can't decide whether {} ~= {}", show(&a), show(&b))),
            }
        }
        _ => {
            let (Some(x), Some(y)) = (num(&a), num(&b)) else {
                // letters on a side: the comparison waits for numbers (if in a plot or an ODE)
                if (!a.symbols().is_empty() || !b.symbols().is_empty())
                    && a.is_scalar()
                    && b.is_scalar()
                    && !a.contains_const_i()
                    && !b.contains_const_i()
                {
                    let name = match op {
                        Op::Lt => "<",
                        Op::Gt => ">",
                        Op::Le => "<=",
                        _ => ">=",
                    };
                    return Ok(Expr::Apply(name.into(), vec![a, b]));
                }
                return Err(format!(
                    "can't compare {} and {}: they must be numbers",
                    show(&a),
                    show(&b)
                ));
            };
            Ok(Expr::Bool(match op {
                Op::Lt => x < y,
                Op::Gt => x > y,
                Op::Le => x <= y,
                _ => x >= y,
            }))
        }
    }
}

/// a .== b, a .~= b: 1 or 0 for each entry. Two vectors (or lists) of the same size
/// are compared entry with entry; a vector or list and one value, each entry with that value
pub fn compare_entries(eq: bool, a: Expr, b: Expr) -> R<Expr> {
    let op = if eq { Op::Eq } else { Op::Ne };
    let bit = |x: Expr, y: Expr| -> R<Expr> {
        match compare(op, x.clone(), y.clone())? {
            Expr::Bool(t) => Ok(Expr::int(t as i128)),
            _ => Err(format!(
                "{} {} {}: can't tell whether they are equal",
                show(&x),
                if eq { ".==" } else { ".~=" },
                show(&y)
            )),
        }
    };
    // the entries and the shape to give back: (rows, list?)
    fn parts(e: &Expr) -> Option<(Vec<Vec<Expr>>, bool)> {
        if let Some(l) = crate::lang::as_list(e) {
            return Some((vec![l.clone()], true));
        }
        match e {
            Expr::Matrix(m) => Some((m.clone(), false)),
            _ => None,
        }
    }
    match (parts(&a), parts(&b)) {
        (Some((m, _)), Some((n, _))) => {
            if m.len() != n.len() || m.iter().zip(&n).any(|(r, s)| r.len() != s.len()) {
                // a row and a list of the same length still pair up
                let (fa, fb): (Vec<Expr>, Vec<Expr>) = (
                    m.into_iter().flatten().collect(),
                    n.into_iter().flatten().collect(),
                );
                if fa.len() != fb.len() {
                    return Err(format!(
                        "entry-by-entry comparison needs the same size on both sides ({} and {} entries)",
                        fa.len(),
                        fb.len()
                    ));
                }
                let row: Vec<Expr> = fa
                    .into_iter()
                    .zip(fb)
                    .map(|(x, y)| bit(x, y))
                    .collect::<R<_>>()?;
                return Ok(Expr::Matrix(vec![row]));
            }
            let rows = m
                .into_iter()
                .zip(n)
                .map(|(r, s)| {
                    r.into_iter()
                        .zip(s)
                        .map(|(x, y)| bit(x, y))
                        .collect::<R<Vec<_>>>()
                })
                .collect::<R<_>>()?;
            Ok(Expr::Matrix(rows))
        }
        (Some((m, _)), None) => Ok(Expr::Matrix(
            m.into_iter()
                .map(|r| {
                    r.into_iter()
                        .map(|x| bit(x, b.clone()))
                        .collect::<R<Vec<_>>>()
                })
                .collect::<R<_>>()?,
        )),
        (None, Some((n, _))) => Ok(Expr::Matrix(
            n.into_iter()
                .map(|r| {
                    r.into_iter()
                        .map(|y| bit(a.clone(), y))
                        .collect::<R<Vec<_>>>()
                })
                .collect::<R<_>>()?,
        )),
        (None, None) => compare(op, a, b),
    }
}

/// An equation a == b as the expression a - b (other expressions unchanged)
pub fn equation_lhs(e: &Expr) -> Expr {
    match e {
        Expr::Apply(f, v) if f == "==" && v.len() == 2 => sub(v[0].clone(), v[1].clone()),
        other => other.clone(),
    }
}

/// Reject division by an exact zero anywhere in the result
fn check(e: &Expr) -> R<()> {
    match e {
        Expr::Pow(b, p)
            if b.is_zero()
                && b.num().unwrap().is_exact()
                && p.num().is_some_and(|n| n.is_negative()) =>
        {
            Err("division by zero".into())
        }
        Expr::Add(v) | Expr::Mul(v) => v.iter().try_for_each(check),
        Expr::Pow(a, b) => check(a).and(check(b)),
        Expr::Func(_, a) => check(a),
        Expr::Matrix(m) => m.iter().flatten().try_for_each(check),
        _ => Ok(()),
    }
}

/// an expression as source code again, so it can go into a function body
fn expr_node(v: &Expr) -> R<Node> {
    match v {
        Expr::Matrix(m) => Ok(Node::Matrix(
            m.iter()
                .map(|r| r.iter().map(expr_node).collect::<R<_>>())
                .collect::<R<_>>()?,
        )),
        Expr::Str(s) => Ok(Node::Str(s.clone())),
        e => match crate::parser::parse(&show(e)) {
            Ok(mut st) if st.len() == 1 => match st.pop() {
                Some(crate::parser::Stmt::Expr(n)) => Ok(n),
                _ => Err(format!("cannot use {} in a function body", show(e))),
            },
            _ => Err(format!("cannot use {} in a function body", show(e))),
        },
    }
}

/// every name used in n
fn all_idents(n: &Node, out: &mut Vec<String>) {
    let mut a = |m: &Node| all_idents(m, out);
    match n {
        Node::Ident(s) => out.push(s.clone()),
        Node::Neg(x) | Node::Transpose(x) => a(x),
        Node::Bin(_, x, y) => {
            a(x);
            a(y)
        }
        Node::Range(x, s, y) => {
            a(x);
            if let Some(s) = s {
                a(s)
            }
            a(y)
        }
        Node::Call(_, args) | Node::List(args) => args.iter().for_each(a),
        Node::Index(x, args) | Node::Pick(x, args) => {
            a(x);
            args.iter().for_each(a)
        }
        Node::Matrix(m) => m.iter().flatten().for_each(a),
        _ => {}
    }
}

fn uses_ident(n: &Node, name: &str) -> bool {
    let u = |m: &Node| uses_ident(m, name);
    match n {
        Node::Ident(s) => s == name,
        Node::Neg(a) | Node::Transpose(a) => u(a),
        Node::Bin(_, a, b) => u(a) || u(b),
        Node::Range(a, s, b) => u(a) || s.as_deref().is_some_and(u) || u(b),
        Node::Call(_, args) => args.iter().any(u),
        Node::Index(a, args) | Node::Pick(a, args) => u(a) || args.iter().any(u),
        Node::Matrix(m) => m.iter().flatten().any(u),
        _ => false,
    }
}

/// body with every use of the name replaced by node
fn replace_ident(body: &Node, name: &str, node: &Node) -> Node {
    let r = |n: &Node| replace_ident(n, name, node);
    let rb = |n: &Box<Node>| Box::new(replace_ident(n, name, node));
    match body {
        Node::Ident(s) if s == name => node.clone(),
        Node::Neg(a) => Node::Neg(rb(a)),
        Node::Bin(op, a, b) => Node::Bin(*op, rb(a), rb(b)),
        Node::Range(a, s, b) => Node::Range(rb(a), s.as_ref().map(rb), rb(b)),
        Node::Call(f, args) => Node::Call(f.clone(), args.iter().map(r).collect()),
        Node::Index(a, args) => Node::Index(rb(a), args.iter().map(r).collect()),
        Node::Pick(a, args) => Node::Pick(rb(a), args.iter().map(r).collect()),
        Node::Matrix(m) => Node::Matrix(m.iter().map(|row| row.iter().map(r).collect()).collect()),
        Node::Transpose(a) => Node::Transpose(rb(a)),
        other => other.clone(),
    }
}

/// a:step:b as a row vector; exact when the inputs are exact
fn range(a: &Expr, s: &Expr, b: &Expr) -> R<Expr> {
    let (Some(an), Some(sn), Some(bn)) = (a.num(), s.num(), b.num()) else {
        return Err("ranges need numbers".into());
    };
    if sn.is_zero() {
        return Err("range step can't be zero".into());
    }
    let count = (bn.sub(&an).to_f64() / sn.to_f64() + 1e-10).floor();
    if count < 0.0 {
        return Ok(Expr::Matrix(vec![vec![]]));
    }
    if count > 1e7 {
        return Err("range is too long".into());
    }
    // decimal steps like 0:0.1:0.5 give 0.3, not 0.30000000000000004
    let decimals = |n: &Number| -> Option<u32> {
        let s = format!("{}", n.to_f64());
        if s.contains('e') {
            None
        } else {
            Some(s.split('.').nth(1).map_or(0, |f| f.len()) as u32)
        }
    };
    let scale = match (an.is_exact() && sn.is_exact(), decimals(&an), decimals(&sn)) {
        (false, Some(x), Some(y)) if x.max(y) <= 12 => Some(10f64.powi(x.max(y) as i32)),
        _ => None,
    };
    let row = (0..=count as i128)
        .map(|k| match scale {
            Some(sc) => {
                let v = ((an.to_f64() * sc).round() + k as f64 * (sn.to_f64() * sc).round()) / sc;
                Expr::float(v)
            }
            None => Expr::Num(an.add(sn.mul(Number::int(k)))),
        })
        .collect();
    Ok(Expr::Matrix(vec![row]))
}

/// whether an expression holds a part kept as typed
pub fn has_held(e: &Expr) -> bool {
    match e {
        Expr::Held(..) => true,
        Expr::Add(v) | Expr::Mul(v) | Expr::Apply(_, v) => v.iter().any(has_held),
        Expr::Pow(a, b) => has_held(a) || has_held(b),
        Expr::Func(_, a) => has_held(a),
        Expr::Matrix(m) => m.iter().flatten().any(has_held),
        _ => false,
    }
}

/// a float, or a matrix of numbers with a float among them: arithmetic on
/// these runs at once, since a float is already a computed value
fn float_data(e: &Expr) -> bool {
    match e {
        Expr::Num(n) => !n.is_exact(),
        Expr::Matrix(m) => {
            m.iter().flatten().all(|x| x.is_number())
                && m.iter()
                    .flatten()
                    .any(|x| matches!(x, Expr::Num(n) if !n.is_exact()))
        }
        _ => false,
    }
}

/// a number or a matrix of numbers
fn numeric_data(e: &Expr) -> bool {
    match e {
        Expr::Num(_) => true,
        Expr::Matrix(m) => m.iter().flatten().all(|x| x.is_number()),
        _ => false,
    }
}

/// info(e): the expression tree
fn structure(e: &Expr) -> String {
    use Expr::*;
    let list = |v: &[Expr]| v.iter().map(structure).collect::<Vec<_>>().join(", ");
    match e {
        Num(n) => format!("Number({})", n),
        Sym(s) => format!("Symbol({})", s),
        Const(_) => format!("Constant({})", show(e)),
        Add(v) => format!("Add({})", list(v)),
        Mul(v) => format!("Mul({})", list(v)),
        Pow(a, b) => format!("Pow({}, {})", structure(a), structure(b)),
        Func(f, a) => format!("{}({})", f.name(), structure(a)),
        Matrix(m) => format!("Matrix({}x{})", m.len(), m.first().map_or(0, |r| r.len())),
        Bool(b) => format!("Bool({})", b),
        Str(s) => format!("String({})", s),
        Apply(f, v) => format!("Function {}({})", f, list(v)),
        Obj(o) => o.kind().to_string(),
        Held(op, v) => format!("Held {:?}({})", op, list(v)),
    }
}

/// The script a statement loads: load(file), but not load(RSA)
fn script_file(s: &Stmt) -> Option<&str> {
    match s {
        Stmt::Command(c, Some(f)) if c == "load" && !unquote(f).eq_ignore_ascii_case("rsa") => {
            Some(f.as_str())
        }
        _ => None,
    }
}

/// A file name without surrounding quotes: load("my file.gg")
fn unquote(s: &str) -> &str {
    let t = s.trim();
    for q in ['"', '\''] {
        if t.len() >= 2 && t.starts_with(q) && t.ends_with(q) {
            return &t[1..t.len() - 1];
        }
    }
    t
}

#[cfg(test)]
mod tests {
    use super::*;
    fn run(s: &str) -> String {
        Session::tidy().run_values(s)
    }
    #[test]
    fn basics() {
        assert_eq!(run("1+10+u+1"), "u+12");
        assert_eq!(run("8*y*u*y*u*y^5*y*u*u^6*r*y*7*y"), "56*r*u^9*y^10");
        assert_eq!(run("4*va-5*va"), "-va");
        assert_eq!(run("1/3+2/6"), "2/3");
        assert_eq!(run("a=1;b=2;c=a+b"), "1\n2\n3");
        assert_eq!(run("j^3"), "-i");
        assert_eq!(run("log(e^5*e^4)"), "9");
        assert_eq!(run("1/0"), "Error: division by zero");
        assert_eq!(run("(1&&0)||true"), "true");
        assert_eq!(
            run("A=[4 5 6;6 5 4;7 8 7];norm(inv(A)*A-eye(3),1)")
                .lines()
                .last()
                .unwrap(),
            "0"
        );
        assert_eq!(run("deriv(x^3,x)"), "3*x^2");
        assert_eq!(run("0.1:0.1:0.3").split(", ").count(), 3);
        assert_eq!(run("1:3"), "[1, 2, 3]");
    }
    #[test]
    fn explain_levels() {
        let notes = |src: &str| -> String {
            let mut s = Session::tidy();
            s.run_notes(src)
                .into_iter()
                .last()
                .map(|(_, _, n)| markdown_notes(&n))
                .unwrap_or_default()
        };
        // brief: the log; teach: a walk-through with this run's numbers; off: nothing
        let brief = notes("gnfs(2^128 + 1)");
        assert!(brief.contains("5. Square roots"));
        let teach = notes("explain = \"teach\"; gnfs(2^128 + 1)");
        for part in [
            "**Step 1",
            "2 · N",
            "**Step 3",
            "(a, b) = (-100, 1)",
            "**Step 6",
            "X² − Y² mod N = 0",
            "gcd(X − Y, N) = 5704689200685129054721",
        ] {
            assert!(teach.contains(part), "missing {}: {}", part, teach);
        }
        let split = notes("explain = \"teach\"; gnfs(2^78 + 1, x^4 + 4, 2^20)");
        assert!(split.contains("**It factors.**") && split.contains("1099509530626"));
        let poly = notes("explain = \"teach\"; nfspoly(2^128 + 1)");
        assert!(poly.contains("The degree is a balance") && poly.contains("0 mod 7"));
        assert_eq!(notes("explain = \"off\"; gnfs(2^128 + 1)"), "");
        assert!(notes("explain = \"brief\"; gnfs(2^128 + 1)").len() > 0);
        let mut s = Session::tidy();
        let e = s.run_to_string("explain = true");
        assert!(e.contains("explain = \"brief\""), "{}", e);
        assert!(
            s.run_to_string("explain = false")
                .contains("explain = \"off\"")
        );
        assert!(
            s.run_to_string("explain = \"loud\"")
                .contains("\"off\", \"brief\" or \"teach\"")
        );
        assert_eq!(s.explain_level(), "brief");
        // commands without a teaching note give their whole help text
        assert!(notes("explain = \"teach\"; mod(7, 3)").contains("greatest common divisor"));
    }
    #[test]
    fn tail_calls_and_big_integers() {
        let out = run("count(n, k) := if(k == n, k, count(n, k + 1)); count(100000, 0)");
        assert_eq!(out.lines().last().unwrap(), "100000");
        assert_eq!(
            run("fact(n) := if(n == 0, 1, n*fact(n-1)); fact(20)")
                .lines()
                .last()
                .unwrap(),
            "2432902008176640000"
        );
        assert_eq!(run("gcd(2^60-1, 2^40-1)"), "1048575");
        assert_eq!(run("mod([3 6 9], 7)"), "[3, 6, 2]");
        assert_eq!(
            run("tf(n) := if(n == 1, [], [2, tf(n/2)]); tf(8)")
                .lines()
                .last()
                .unwrap(),
            "[2, 2, 2]"
        );
        assert_eq!(run("[1 true]"), "[1, true]");
        assert_eq!(run("rows([1 2; 3 4; 5 6])"), "3");
        // rows [prime, exponent]; the 156-digit part that does not split
        // has a row of its own
        let f = run("factor(10^300 + 1)");
        let rows: Vec<&str> = f
            .lines()
            .map(|l| l.trim_matches(|c| " [];".contains(c)))
            .collect();
        assert_eq!(&rows[..3], &["73, 1", "137, 1", "401, 1"]);
        assert!(
            rows.iter()
                .any(|r| r.split(", ").next().unwrap().len() == 156)
        );
        assert_eq!(run("factor(expand((a*x+b)*(c*x+d)))"), "(a*x+b)*(c*x+d)");
        assert_eq!(run("factor(x^2 + 1, i)"), "(x+i)*(x-i)");
        assert_eq!(run("factor(x^4 + 1, 17)"), "(x+2)*(x+8)*(x+9)*(x+15)");
        assert_eq!(run("factor(x^2 + y^2, i)"), "(x-i*y)*(x+i*y)");
        assert!(
            Session::tidy()
                .run_to_string("N = (2^1062 + 1)/5; algfactor(N)")
                .contains("divides 2^1062 + 1")
        );
        assert!(
            Session::tidy()
                .run_to_string("N = 7^50 + 3^50; algfactor(N)")
                .contains("All 7 prime factors found")
        );
        assert!(
            Session::tidy()
                .run_to_string("N = 31415926^5 + 31415926 + 1; algfactor(N)")
                .contains("x^5 + x + 1 with x = 31415926")
        );
        assert!(
            Session::tidy()
                .run_to_string("N = 98765^4 + 4*7^4; algfactor(N)")
                .contains("x^4 + 9604 with x = 98765")
        );
        assert!(
            run("isprime(2^(2^2281 - 1) - 1)")
                .contains("too large to compute: it would have about 10^686 digits")
        );
        assert!(
            run("isprime(eval(2^(2^2281 - 1) - 1))").contains("decimal too large to represent")
        );
        assert!(run("factor(2^(10^9) + 1)").contains("about 301029996 digits"));
        assert!(run("mod(2^(10^7), 7)").contains("too large to compute"));
        let out = run("f(x) := 8 + 3*x^2 + 9*x; deriv(f(x), x); d(x) := ans; deriv(d(x), x); d(3)");
        assert_eq!(out.lines().last().unwrap(), "27");
        assert!(out.contains("d(x) := 6*x+9"));
        assert!(run("m = [1 2; 3 4]; m*2; g(k) := k*ans; g(2)").ends_with("[ 4,  8;\n 12, 16]"));
        assert_eq!(run("h(ans) := ans + 1; h(1)").lines().last().unwrap(), "2");
        assert_eq!(
            run("p = plot(x, x, 0, 1); q(x) := x + 1; q(1)")
                .lines()
                .last()
                .unwrap(),
            "2"
        );
        assert_eq!(
            run("2^200"),
            "1606938044258990275541962092341162602522202993782792835301376"
        );
        assert_eq!(run("mod(3^100, 7)"), "4");
        assert_eq!(run("isprime(2^521 - 1)"), "true");
        assert_eq!(
            run("factor(2^127 - 3)"),
            "[                            5, 2;\n                     213156431, 1;\n 31927947500766558008599290859, 1]"
        );
        assert_eq!(
            run("decode(encode(\"a message longer than fifteen characters\"))"),
            "\"a message longer than fifteen characters\""
        );
        assert_eq!(
            run("floor(10^40/7)"),
            "1428571428571428571428571428571428571428"
        );
        assert_eq!(run("1/(2^200) * 2^201"), "2");
        assert_eq!(
            run("170141183460469231731687303715884105728 - 1"),
            "170141183460469231731687303715884105727"
        );
        assert_eq!(run("rank([1 2 3; 4 5 6; 7 8 9])"), "2");
        assert_eq!(run("null([1 2 3; 4 5 6; 7 8 9])"), "[ 1;\n -2;\n  1]");
        assert_eq!(run("eigvec([2 1; 1 2])"), "[-1, 1;\n  1, 1]");
        assert_eq!(run("v = [3 5 7]; v(2)").lines().last().unwrap(), "5");
        assert_eq!(run("A = [1 2; 3 4]; A(2, 1)").lines().last().unwrap(), "3");
        assert_eq!(
            run("A = [1 2; 3 4]; A(2)").lines().last().unwrap(),
            "[3, 4]"
        );
    }
}

/// eval of something like exp(-2*i/3) or polylog(2, i): the complex number
/// whether a statement is arithmetic that calc = "simplify" works out:
/// operators, matrices written out, and elementary functions, not commands
fn is_arithmetic(n: &Node, s: &Session) -> bool {
    match n {
        Node::Bin(
            Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Pow | Op::EMul | Op::EDiv | Op::EPow,
            _,
            _,
        ) => true,
        Node::Neg(_) => true,
        Node::Matrix(_) => true,
        Node::Call(f, args) => {
            args.len() == 1
                && (Func::from_name(f).is_some() || matches!(f.as_str(), "sqrt" | "exp"))
                && !s.funcs.contains_key(f)
                && !s.procs.contains_key(f)
                && !s.vars.contains_key(f)
        }
        _ => false,
    }
}

/// whether a result has fractions, roots, constants or functions that eval
/// turns into digits (whole numbers stay whole)
/// a root, a constant such as pi or a function value in an exact number
/// (not i, not a decimal): sqrt(3), pi^2/3
fn irrational(e: &Expr) -> bool {
    match e {
        Expr::Const(c) => *c != crate::expr::Const::I,
        Expr::Func(..) => true,
        Expr::Pow(b, p) => !p.num().is_some_and(|n| n.is_integer()) || irrational(b),
        Expr::Add(v) | Expr::Mul(v) => v.iter().any(irrational),
        Expr::Apply(f, v) => crate::special::is_special(f, v.len()) || v.iter().any(irrational),
        _ => false,
    }
}

pub(crate) fn needs_digits(e: &Expr) -> bool {
    match e {
        Expr::Num(n) => n.is_exact() && !n.is_integer(),
        Expr::Const(_) => true,
        Expr::Func(..) => true,
        Expr::Pow(b, p) => !p.num().is_some_and(|n| n.is_integer()) || needs_digits(b),
        Expr::Add(v) | Expr::Mul(v) => v.iter().any(needs_digits),
        Expr::Apply(f, v) => crate::special::is_special(f, v.len()) || v.iter().any(needs_digits),
        Expr::Matrix(m) => m.iter().flatten().any(needs_digits),
        Expr::Held(..) => true,
        _ => false,
    }
}

/// eval: digits for an expression. An exact number (no variables, no floats) is
/// first put in simplify's exact form, so cancellation happens before rounding:
/// ((1 - sqrt(3)*i)/2)^2027 + ... works out exactly instead of overflowing.
pub(crate) fn eval_num(e: &Expr) -> Expr {
    fn exact_number(e: &Expr) -> bool {
        match e {
            Expr::Num(n) => n.is_exact(),
            Expr::Const(_) => true,
            Expr::Add(v) | Expr::Mul(v) => v.iter().all(exact_number),
            Expr::Pow(a, b) => exact_number(a) && exact_number(b),
            Expr::Func(_, a) => exact_number(a),
            _ => false,
        }
    }
    if let Expr::Matrix(m) = e {
        return Expr::Matrix(m.iter().map(|r| r.iter().map(eval_num).collect()).collect());
    }
    let exact = if !matches!(e, Expr::Num(_)) && exact_number(e) {
        crate::ratfun::normal_form(e)
    } else {
        None
    };
    complex_evalf(&calc::evalf(exact.as_ref().unwrap_or(e)))
}

fn complex_evalf(e: &Expr) -> Expr {
    match e {
        Expr::Matrix(m) => Expr::Matrix(
            m.iter()
                .map(|r| r.iter().map(complex_evalf).collect())
                .collect(),
        ),
        Expr::Num(_) => e.clone(),
        _ if e.symbols().is_empty() => match crate::cnum::ceval(e, &[]) {
            Some(c) if c.re.is_finite() && c.im.is_finite() => {
                let re = Expr::float(c.re);
                if c.im == 0.0 {
                    re
                } else {
                    let im = mul2(Expr::float(c.im), Expr::Const(crate::expr::Const::I));
                    if c.re == 0.0 { im } else { add2(re, im) }
                }
            }
            _ => e.clone(),
        },
        _ => e.clone(),
    }
}

/// Complex conjugate of a matrix entry (for A', bras, norm): a letter is complex, so its
/// conjugate stays conj(x) unless it is assumed real; i becomes -i
pub(crate) fn conj_expr(e: &Expr) -> Expr {
    // elements of finite rings and polynomials over them have no complex part
    if crate::rpoly::ring_of(e).is_some() || crate::qring::as_elem(e).is_some() {
        return e.clone();
    }
    crate::calc::simplify(&crate::extra_cmd::conjugate(e))
}

/// eval(x, n): the many-digit decimals in v (computed to at least float
/// precision) shown with n digits; below float precision only the display is
/// rounded
fn shown_digits(v: &Expr, digits: u32) -> Expr {
    match v {
        Expr::Num(n) => match n.rational() {
            Some(r) if n.digits().is_some() => Expr::Num(crate::num::dec_shown(r, digits)),
            _ => v.clone(),
        },
        _ => v.map_children(&mut |c| shown_digits(c, digits)),
    }
}

/// log of x to base b: an exact exponent when x is a rational power of b
/// (log(1000, 10) is 3, log10(0.01) is -2), else log(x)/log(b)
pub(crate) fn log_base(x: &Expr, b: &Expr) -> Expr {
    if let Expr::Matrix(m) = x {
        return Expr::Matrix(
            m.iter()
                .map(|r| r.iter().map(|e| log_base(e, b)).collect())
                .collect(),
        );
    }
    if let (Some(xn), Some(bn)) = (x.num(), b.num()) {
        if !xn.is_exact() || !bn.is_exact() {
            let v = xn.to_f64().ln() / bn.to_f64().ln();
            return Expr::float(v);
        }
        let (xv, bv) = (xn.to_f64(), bn.to_f64());
        if xv > 0.0 && bv > 0.0 && bv != 1.0 {
            let k = (xv.ln() / bv.ln()).round();
            if k.abs() <= 4000.0 {
                let p = calc::simplify(&build::pow(b.clone(), Expr::int(k as i128)));
                if calc::simplify(&build::sub(p, x.clone())).is_zero() {
                    return Expr::int(k as i128);
                }
            }
        }
    }
    calc::simplify(&build::div(
        build::func(Func::Log, x.clone()),
        build::func(Func::Log, b.clone()),
    ))
}

/// An error message with long values cut short: a vector or list of thousands of
/// entries inside a message is shown by its first entries and its length, and whatever
/// else is very long by its beginning and its end (commands that print an expression in
/// an error cut it themselves, with `print::brief`; this catches the rest)
pub fn shorten_error(e: &str) -> String {
    const LONG: usize = 160;
    if e.len() <= 400 {
        return e.to_string();
    }
    let c: Vec<char> = e.chars().collect();
    let mut out = String::new();
    let mut i = 0;
    while i < c.len() {
        if c[i] == '[' || c[i] == '{' {
            // the matching bracket
            let (open, close) = (c[i], if c[i] == '[' { ']' } else { '}' });
            let mut depth = 0;
            let mut j = i;
            let mut commas = 0;
            while j < c.len() {
                if c[j] == open {
                    depth += 1;
                } else if c[j] == close {
                    depth -= 1;
                    if depth == 0 {
                        break;
                    }
                } else if (c[j] == ',' || c[j] == ';') && depth == 1 {
                    commas += 1;
                }
                j += 1;
            }
            if j < c.len() && j - i > LONG {
                // keep the first entries, up to about 60 characters
                let mut k = i + 1;
                let mut d = 0;
                while k < j && (k - i < 60 || d > 0 || (c[k] != ',' && c[k] != ';')) {
                    if c[k] == '[' || c[k] == '{' || c[k] == '(' {
                        d += 1;
                    } else if c[k] == ']' || c[k] == '}' || c[k] == ')' {
                        d -= 1;
                    }
                    k += 1;
                }
                out.extend(&c[i..k]);
                out.push_str(", …");
                out.push(close);
                out.push_str(&format!(" ({} entries)", commas + 1));
                i = j + 1;
                continue;
            }
        }
        out.push(c[i]);
        i += 1;
    }
    middle_out(out)
}

/// A message that is still very long (it prints a huge expression that is not a list)
/// keeps its beginning and its end, where the command and the reason stand, and says how
/// much was left out between them.
fn middle_out(e: String) -> String {
    const MAX: usize = 2000;
    const HEAD: usize = 800;
    const TAIL: usize = 600;
    if e.len() <= MAX {
        return e;
    }
    let c: Vec<char> = e.chars().collect();
    if c.len() <= MAX {
        return e;
    }
    let head: String = c[..HEAD].iter().collect();
    let tail: String = c[c.len() - TAIL..].iter().collect();
    format!(
        "{} … ({} characters left out) … {}",
        head,
        c.len() - HEAD - TAIL,
        tail
    )
}

/// the entries of a row, a column or a list, for [a, b] = ... and [m, k] = max(v)
/// [a, b] = a fit: names that are the fit's parameters get their own values, in any
/// order; other names take the coefficients in the order the fit's note lists them
fn fit_values(names: &[String], named: Vec<(String, Expr)>) -> Result<Vec<Expr>, String> {
    let by_name: Option<Vec<Expr>> = names
        .iter()
        .map(|k| named.iter().find(|(n, _)| n == k).map(|(_, v)| v.clone()))
        .collect();
    let c = match by_name {
        Some(c) => c,
        None => named.into_iter().map(|(_, v)| v).collect(),
    };
    if c.len() != names.len() {
        return Err(format!(
            "{} names on the left, but the fit has {} coefficients",
            names.len(),
            c.len()
        ));
    }
    Ok(c)
}

fn unpack_items(v: &Expr) -> Option<Vec<Expr>> {
    if let Some(l) = crate::lang::as_list(v) {
        return Some(l.clone());
    }
    match v {
        Expr::Matrix(m) if m.len() == 1 => Some(m[0].clone()),
        Expr::Matrix(m) if m.iter().all(|r| r.len() == 1) => {
            Some(m.iter().map(|r| r[0].clone()).collect())
        }
        _ => None,
    }
}

/// The ring of a wrap form R(expr)
pub(crate) enum Wrap {
    F(std::rc::Rc<crate::ffield::Ring>),
    Q(std::rc::Rc<crate::qring::QRing>),
}

impl Wrap {
    fn name(&self) -> String {
        match self {
            Wrap::F(r) => r.name(),
            Wrap::Q(r) => r.name(),
        }
    }
    /// the letter that names the ring's generator inside the wrap
    fn letter(&self) -> Option<String> {
        match self {
            Wrap::F(r) if r.k > 1 => Some("a".into()),
            Wrap::F(_) => None,
            Wrap::Q(r) => Some(r.var.clone()),
        }
    }
    /// a plain value brought into the ring
    fn leaf(&self, v: &Expr) -> R<Expr> {
        match self {
            Wrap::F(r) => crate::rpoly::to_ring(r, v),
            Wrap::Q(r) => {
                if matches!(v, Expr::Matrix(_)) {
                    return Err(format!(
                        "{}: matrices over this ring are not supported",
                        r.name()
                    ));
                }
                crate::qring::to_ring(r, v).map(crate::qring::value)
            }
        }
    }
}

impl Session {
    /// R(expr): the typed expression worked out in the ring R. Numbers become
    /// ring elements, + - * / are the ring's operations (a division multiplies
    /// by an inverse), exponents stay whole numbers, and anything else (a
    /// variable, a call, an index) is worked out as usual first, then brought in.
    pub(crate) fn wrap_top(&mut self, n: &Node, w: &Wrap) -> R<Expr> {
        let mut steps = vec![];
        let v = self.wrap(n, w, &mut steps)?;
        // a note when the ring did something a reader might not expect: a
        // division (an inverse) or a power (by repeated squaring)
        if self.explaining() && (self.teaching() || !steps.is_empty()) {
            let name = w.name();
            let mut md = format!(
                "Worked out in {}: sums, products and powers are reduced there, and dividing means multiplying by an inverse; exponents stay whole numbers.",
                name
            );
            if self.teaching() && !steps.is_empty() {
                md.push_str("\n\n");
                md.push_str(&steps.join("\n"));
            }
            self.note(md);
        }
        Ok(v)
    }

    fn wrap(&mut self, n: &Node, w: &Wrap, steps: &mut Vec<String>) -> R<Expr> {
        let hidden: Vec<String> = w.letter().into_iter().collect();
        match n {
            Node::Bin(
                op @ (Op::Add | Op::Sub | Op::Mul | Op::Div | Op::EMul | Op::EDiv | Op::Solve),
                a,
                b,
            ) => {
                let x = self.wrap(a, w, steps)?;
                let y = self.wrap(b, w, steps)?;
                if matches!(op, Op::Div | Op::EDiv) {
                    if let Some(d) = crate::ffield::as_elem(&y).filter(|d| d.ring.k == 1) {
                        if let Ok(inv) = d.inv() {
                            let (dv, iv, m) = (d.lift(), inv.lift(), d.ring.n.clone());
                            let (dv, iv) = (
                                dv.num().and_then(|n| n.as_bigint()).unwrap_or_default(),
                                iv.num().and_then(|n| n.as_bigint()).unwrap_or_default(),
                            );
                            let prod = &dv * &iv;
                            let line = format!(
                                "- Dividing by {} multiplies by its inverse {}, because {}*{} = {} = {}*{} + 1.",
                                dv,
                                iv,
                                dv,
                                iv,
                                prod,
                                &prod / &m,
                                m
                            );
                            if !steps.contains(&line) {
                                steps.push(line);
                            }
                        }
                    }
                }
                arith(*op, x, y)
            }
            Node::Bin(Op::Pow | Op::EPow, a, b) => {
                let x = self.wrap(a, w, steps)?;
                let k = self.eval_hidden(b, &hidden)?;
                if let (Some(e), Some(kk)) = (
                    crate::ffield::as_elem(&x),
                    k.num().and_then(|n| n.as_bigint()),
                ) {
                    if kk > num_bigint::BigInt::from(3) {
                        let line = format!(
                            "- {}^{} is found by repeated squaring, reducing after every step; the exponent {} counts repetitions, so it is never reduced in the ring.",
                            show(&e.lift()),
                            kk,
                            kk
                        );
                        if !steps.contains(&line) {
                            steps.push(line);
                        }
                    }
                }
                arith(Op::Pow, x, k)
            }
            Node::Bin(op @ (Op::Eq | Op::Ne), a, b) => {
                let x = self.wrap(a, w, steps)?;
                let y = self.wrap(b, w, steps)?;
                compare(*op, x, y)
            }
            Node::Neg(a) => {
                let x = self.wrap(a, w, steps)?;
                arith(Op::Mul, Expr::int(-1), x)
            }
            Node::Matrix(rows) => {
                let mut out = vec![];
                for row in rows {
                    let mut r = vec![];
                    for x in row {
                        r.push(self.wrap(x, w, steps)?);
                    }
                    out.push(r);
                }
                w.leaf(&Expr::Matrix(out))
            }
            Node::Ident(s) if hidden.contains(s) => w.leaf(&Expr::Sym(s.clone())),
            _ => {
                let v = self.eval_hidden(n, &hidden)?;
                w.leaf(&v)
            }
        }
    }
}
