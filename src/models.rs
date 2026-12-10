//! Statistical models written as formulas: fit(y ~ x1 + x2, d) for least
//! squares (exact for exact data), logistic regression, nonlinear least
//! squares, and anova for analysis of variance.
//!
//! A formula's left side is the response; the right side is a sum of terms.
//! A term is a column of the data (a record of columns, as read("file.csv")
//! gives, or vectors in the session when no data is named) or any
//! expression in the columns (x^2, log(x), x1*x2). A column of text is a
//! factor: it is coded as one 0/1 column per level after the first. Names
//! on the right that are neither columns nor variables are parameters, and
//! make the fit nonlinear.

use crate::build::*;
use crate::eval::Session;
use crate::expr::{Expr, Obj};
use crate::num::Number;
use crate::parser::{Node, Op};
use crate::print::show;
use crate::stats;

type R<T> = Result<T, String>;

#[derive(Clone)]
enum Col {
    Num(Vec<Expr>),
    Text(Vec<String>),
}

impl Col {
    fn len(&self) -> usize {
        match self {
            Col::Num(v) => v.len(),
            Col::Text(v) => v.len(),
        }
    }
}

fn column(e: &Expr) -> Option<Col> {
    let text = |v: &[Expr]| -> Option<Vec<String>> {
        v.iter()
            .map(|x| {
                if let Expr::Str(s) = x {
                    Some(s.clone())
                } else {
                    None
                }
            })
            .collect()
    };
    if let Expr::Matrix(m) = e {
        let flat: Vec<Expr> = m.iter().flatten().cloned().collect();
        if (m.len() == 1 || m.iter().all(|r| r.len() == 1)) && !flat.is_empty() {
            if let Some(t) = text(&flat) {
                return Some(Col::Text(t));
            }
        }
    }
    match e {
        Expr::Matrix(m) if m.len() == 1 => Some(Col::Num(m[0].clone())),
        Expr::Matrix(m) if !m.is_empty() && m.iter().all(|r| r.len() == 1) => {
            Some(Col::Num(m.iter().map(|r| r[0].clone()).collect()))
        }
        Expr::Obj(o) => match &**o {
            Obj::List(v) if v.iter().all(|x| matches!(x, Expr::Str(_))) => Some(Col::Text(
                v.iter()
                    .map(|x| {
                        if let Expr::Str(s) = x {
                            s.clone()
                        } else {
                            unreachable!()
                        }
                    })
                    .collect(),
            )),
            Obj::List(v) if v.iter().all(|x| x.num().is_some()) => Some(Col::Num(v.clone())),
            _ => None,
        },
        _ => None,
    }
}

/// the terms of a sum: a + b - c -> [a, b, -c]; and whether "- 1" or "+ 0" drops the intercept
fn split_terms(n: &Node, out: &mut Vec<Node>, intercept: &mut bool) {
    match n {
        Node::Bin(Op::Add, a, b) => {
            split_terms(a, out, intercept);
            split_terms(b, out, intercept);
        }
        Node::Bin(Op::Sub, a, b) if matches!(&**b, Node::Num(s) if s == "1") => {
            split_terms(a, out, intercept);
            *intercept = false;
        }
        Node::Num(s) if s == "0" => *intercept = false,
        Node::Num(s) if s == "1" => {}
        other => out.push(other.clone()),
    }
}

fn idents(n: &Node, out: &mut Vec<String>) {
    match n {
        Node::Ident(s) => {
            if !out.contains(s) {
                out.push(s.clone())
            }
        }
        Node::Neg(a) | Node::Transpose(a) => idents(a, out),
        Node::Bin(_, a, b) => {
            idents(a, out);
            idents(b, out);
        }
        Node::Call(_, a) => a.iter().for_each(|x| idents(x, out)),
        Node::Index(a, b) | Node::Pick(a, b) => {
            idents(a, out);
            b.iter().for_each(|x| idents(x, out));
        }
        _ => {}
    }
}

fn exact_of(e: &Expr) -> Option<Number> {
    e.num().filter(|n| n.is_exact())
}

fn f64_of(e: &Expr) -> f64 {
    e.num().map(|n| n.to_f64()).unwrap_or(f64::NAN)
}

/// exact Gaussian elimination
fn solve_exact(mut m: Vec<Vec<Number>>, mut b: Vec<Number>) -> Option<Vec<Number>> {
    let n = b.len();
    for c in 0..n {
        let p = (c..n).find(|&r| !m[r][c].is_zero())?;
        m.swap(c, p);
        b.swap(c, p);
        for r in 0..n {
            if r != c && !m[r][c].is_zero() {
                let f = m[r][c].div(&m[c][c]).unwrap();
                for k in c..n {
                    let v = m[c][k].mul(&f);
                    m[r][k] = m[r][k].sub(v);
                }
                let v = b[c].mul(&f);
                b[r] = b[r].sub(v);
            }
        }
    }
    Some((0..n).map(|i| b[i].div(&m[i][i]).unwrap()).collect())
}

/// (X'X)^-1 in floats, by Gauss-Jordan; None when singular
fn inverse(a: &[Vec<f64>]) -> Option<Vec<Vec<f64>>> {
    let n = a.len();
    let mut m: Vec<Vec<f64>> = a.iter().cloned().collect();
    let mut inv: Vec<Vec<f64>> = (0..n)
        .map(|i| (0..n).map(|j| if i == j { 1.0 } else { 0.0 }).collect())
        .collect();
    let scale = a
        .iter()
        .flatten()
        .fold(0.0f64, |s, v| s.max(v.abs()))
        .max(1e-300);
    for c in 0..n {
        let p = (c..n).max_by(|&x, &y| m[x][c].abs().partial_cmp(&m[y][c].abs()).unwrap())?;
        if m[p][c].abs() <= 1e-13 * scale {
            return None;
        }
        m.swap(c, p);
        inv.swap(c, p);
        let d = m[c][c];
        for k in 0..n {
            m[c][k] /= d;
            inv[c][k] /= d;
        }
        for r in 0..n {
            if r != c && m[r][c] != 0.0 {
                let f = m[r][c];
                for k in 0..n {
                    m[r][k] -= f * m[c][k];
                    inv[r][k] -= f * inv[c][k];
                }
            }
        }
    }
    Some(inv)
}

fn xtx(x: &[Vec<f64>]) -> Vec<Vec<f64>> {
    let p = x[0].len();
    let mut out = vec![vec![0.0; p]; p];
    for row in x {
        for i in 0..p {
            for j in 0..p {
                out[i][j] += row[i] * row[j];
            }
        }
    }
    out
}

/// least squares in floats: coefficients by Householder QR
fn ols_f64(x: &[Vec<f64>], y: &[f64]) -> Option<Vec<f64>> {
    let (n, p) = (x.len(), x[0].len());
    let mut a: Vec<Vec<f64>> = x.to_vec();
    let mut b = y.to_vec();
    for k in 0..p {
        let norm: f64 = (k..n).map(|i| a[i][k] * a[i][k]).sum::<f64>().sqrt();
        if norm == 0.0 {
            return None;
        }
        let alpha = if a[k][k] > 0.0 { -norm } else { norm };
        let mut v: Vec<f64> = (0..n).map(|i| if i < k { 0.0 } else { a[i][k] }).collect();
        v[k] -= alpha;
        let vv: f64 = v.iter().map(|t| t * t).sum();
        if vv == 0.0 {
            continue;
        }
        for j in k..p {
            let s: f64 = (k..n).map(|i| v[i] * a[i][j]).sum::<f64>() * 2.0 / vv;
            for i in k..n {
                a[i][j] -= s * v[i];
            }
        }
        let s: f64 = (k..n).map(|i| v[i] * b[i]).sum::<f64>() * 2.0 / vv;
        for i in k..n {
            b[i] -= s * v[i];
        }
    }
    let scale = (0..p).fold(0.0f64, |s, i| s.max(a[i][i].abs()));
    let mut c = vec![0.0; p];
    for i in (0..p).rev() {
        if a[i][i].abs() <= 1e-12 * scale {
            return None;
        }
        let s: f64 = (i + 1..p).map(|j| a[i][j] * c[j]).sum();
        c[i] = (b[i] - s) / a[i][i];
    }
    Some(c)
}

fn f_sf(f: f64, d1: f64, d2: f64) -> f64 {
    stats::f_sf(f, d1, d2)
}

fn t_two_sided(t: f64, df: f64) -> f64 {
    stats::t_two_sided(t, df)
}

fn fmt(v: f64) -> String {
    if v == 0.0 {
        return "0".into();
    }
    if v.abs() >= 1e-4 && v.abs() < 1e7 {
        let s = format!("{:.6}", v);
        let s = s.trim_end_matches('0').trim_end_matches('.').to_string();
        // keep about 6 significant digits
        let digits = s.chars().filter(|c| c.is_ascii_digit()).count();
        if digits > 7 {
            return format!("{:.6e}", v)
                .replace("e", "e")
                .to_string()
                .parse::<f64>()
                .map(|x| format!("{}", x))
                .unwrap_or(s);
        }
        s
    } else {
        format!("{:.4e}", v)
    }
}

fn fmt_p(p: f64) -> String {
    if p <= 0.0 { "< 1e-300".into() } else { fmt(p) }
}

/// one design column per term, with its name and its symbolic form
struct Design {
    names: Vec<String>,
    exprs: Vec<Expr>,
    cols: Vec<Vec<Expr>>,
    /// which term (index into the formula terms) each column comes from; None for the intercept
    term_of: Vec<Option<usize>>,
    term_names: Vec<String>,
    y: Vec<Expr>,
    factor: bool,
}

enum Kind {
    Linear,
    Logistic,
}

impl Session {
    pub(crate) fn models_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        Some(match f {
            "fit" => {
                self.fit_coefs.clear();
                let r = self.fit_cmd(args);
                // remember the coefficients of this fitted formula, so [a, b] = f unpacks them later
                if let Ok(v) = &r {
                    if !self.fit_coefs.is_empty() {
                        self.fits.retain(|(e, _)| e != v);
                        self.fits.push((v.clone(), self.fit_coefs.clone()));
                        if self.fits.len() > 64 {
                            self.fits.remove(0);
                        }
                    }
                }
                r
            }
            "anova" => self.anova_cmd(args),
            "survival" => self.survival_cmd(args),
            _ => return None,
        })
    }

    /// the data: the record given, or the session's vectors
    fn model_data(
        &mut self,
        formula: &Node,
        data: Option<&Node>,
    ) -> R<(Vec<(String, Col)>, Node, Node)> {
        let Node::Bin(Op::Tilde, lhs, rhs) = formula else {
            return Err(
                "fit and anova take a model formula first, such as y ~ x or y ~ x1 + x2".into(),
            );
        };
        let mut cols: Vec<(String, Col)> = vec![];
        match data {
            Some(d) => {
                let dv = self.eval(d)?;
                let Some(Obj::Record(fields)) = (match &dv {
                    Expr::Obj(o) => Some((**o).clone()),
                    _ => None,
                }) else {
                    return Err("the data must be a record of columns, as read(\"file.csv\") gives: {x: [...], y: [...]}".into());
                };
                for (k, v) in fields {
                    if let Some(c) = column(&v) {
                        cols.push((k, c));
                    }
                }
            }
            None => {
                let mut names = vec![];
                idents(formula, &mut names);
                for nm in names {
                    if let Some(v) = self.vars.get(&nm) {
                        if let Some(c) = column(v) {
                            cols.push((nm, c));
                        }
                    }
                }
            }
        }
        if cols.is_empty() {
            return Err(
                "no data columns found: name the data, fit(y ~ x, d), or define the vectors first"
                    .into(),
            );
        }
        let n = cols[0].1.len();
        if cols.iter().any(|(_, c)| c.len() != n) {
            return Err("the columns of the data must all have the same length".into());
        }
        Ok((cols, (**lhs).clone(), (**rhs).clone()))
    }

    /// evaluate a term on every row, with each numeric column bound to that row's value
    fn per_row(&mut self, term: &Node, cols: &[(String, Col)]) -> R<Vec<Expr>> {
        let n = cols[0].1.len();
        let saved: Vec<(String, Option<Expr>)> = cols
            .iter()
            .map(|(k, _)| (k.clone(), self.vars.get(k).cloned()))
            .collect();
        let mut out = vec![];
        let mut err = None;
        for i in 0..n {
            for (k, c) in cols {
                match c {
                    Col::Num(v) => {
                        self.vars.insert(k.clone(), v[i].clone());
                    }
                    Col::Text(v) => {
                        self.vars.insert(k.clone(), Expr::Str(v[i].clone()));
                    }
                }
            }
            match self.eval(term) {
                Ok(v) if v.num().is_some() => out.push(v),
                Ok(v) => {
                    err = Some(format!(
                        "the term {} is not a number on row {} (it is {})",
                        crate::parser::source(term),
                        i + 1,
                        show(&v)
                    ));
                    break;
                }
                Err(e) => {
                    err = Some(e);
                    break;
                }
            }
        }
        for (k, v) in saved {
            match v {
                Some(v) => {
                    self.vars.insert(k, v);
                }
                None => {
                    self.vars.remove(&k);
                }
            }
        }
        match err {
            Some(e) => Err(e),
            None => Ok(out),
        }
    }

    fn design(&mut self, formula: &Node, data: Option<&Node>) -> R<(Design, Vec<(String, Col)>)> {
        let (cols, lhs, rhs) = self.model_data(formula, data)?;
        let mut terms = vec![];
        let mut intercept = true;
        split_terms(&rhs, &mut terms, &mut intercept);
        let y = self.per_row(&lhs, &cols)?;
        let n = y.len();
        let mut d = Design {
            names: vec![],
            exprs: vec![],
            cols: vec![],
            term_of: vec![],
            term_names: vec![],
            y,
            factor: false,
        };
        if intercept {
            d.names.push("intercept".into());
            d.exprs.push(Expr::one());
            d.cols.push(vec![Expr::one(); n]);
            d.term_of.push(None);
        }
        let col_names: Vec<String> = cols.iter().map(|(k, _)| k.clone()).collect();
        for (ti, t) in terms.iter().enumerate() {
            let tname = crate::parser::source(t);
            d.term_names.push(tname.clone());
            // a text column: a factor
            if let Node::Ident(k) = t {
                if let Some((_, Col::Text(v))) = cols.iter().find(|(c, _)| c == k) {
                    let mut levels: Vec<String> = v.clone();
                    levels.sort();
                    levels.dedup();
                    if levels.len() < 2 {
                        return Err(format!("the factor {} has only one level", k));
                    }
                    for lv in levels.iter().skip(if intercept { 1 } else { 0 }) {
                        d.names.push(format!("{}_{}", k, level_name(lv)));
                        d.exprs
                            .push(Expr::sym(&format!("{}_{}", k, level_name(lv))));
                        d.cols.push(
                            v.iter()
                                .map(|s| if s == lv { Expr::one() } else { Expr::zero() })
                                .collect(),
                        );
                        d.term_of.push(Some(ti));
                    }
                    d.factor = true;
                    continue;
                }
            }
            let vals = self.per_row(t, &cols)?;
            let sym = self.eval_hidden(t, &col_names)?;
            d.names.push(tname);
            d.exprs.push(sym);
            d.cols.push(vals);
            d.term_of.push(Some(ti));
        }
        if d.cols.is_empty() {
            return Err("the model has no terms".into());
        }
        Ok((d, cols))
    }

    fn fit_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: fit(y ~ x1 + x2, d), fit(y ~ x, d, \"logistic\"), or fit(y ~ a*exp(b*x), d, {a: 1, b: 0.1}) for a nonlinear model with start values";
        let (formula, rest) = match args.split_first() {
            Some(x) => x,
            None => return Err(usage.into()),
        };
        // fit(formula), fit(formula, d), fit(formula, d, "logistic" | start record)
        let mut data = None;
        let mut kind = Kind::Linear;
        let mut start = None;
        for a in rest {
            match a {
                Node::Str(s) if s == "logistic" => kind = Kind::Logistic,
                Node::Str(s) if s == "linear" => kind = Kind::Linear,
                Node::Str(s) => {
                    return Err(format!(
                        "fit: unknown model \"{}\" (\"linear\" or \"logistic\")",
                        s
                    ));
                }
                // a record of columns is the data ({x: [1 2 3], y: [...]}); a record of numbers, start values
                Node::Record(_) if data.is_some() || !self.is_data_record(a)? => {
                    start = Some(a.clone())
                }
                other if data.is_none() => data = Some(other.clone()),
                _ => return Err(usage.into()),
            }
        }
        // nonlinear when the right side has names that are neither columns nor variables
        let (cols, _, rhs) = self.model_data(formula, data.as_ref())?;
        let mut names = vec![];
        idents(&rhs, &mut names);
        // a name with a start value is a parameter, even when a variable has that name
        let started: Vec<String> = match &start {
            Some(Node::Record(f)) => f.iter().map(|(k, _)| k.clone()).collect(),
            _ => vec![],
        };
        let is_const = |nm: &str| matches!(nm, "pi" | "e" | "i" | "j" | "inf" | "NaN");
        let params: Vec<String> = names
            .iter()
            .filter(|nm| {
                !cols.iter().any(|(c, _)| c == *nm)
                    && (started.contains(nm) || !self.vars.contains_key(*nm))
                    && !is_const(nm)
            })
            .cloned()
            .collect();
        // a variable of the session in the formula enters as the fixed number it holds: say so,
        // since a name like a or k often means a parameter to fit
        let fixed: Vec<String> = names
            .iter()
            .filter(|nm| {
                !cols.iter().any(|(c, _)| c == *nm)
                    && !started.contains(nm)
                    && !is_const(nm)
                    && self.vars.contains_key(*nm)
            })
            .filter(|nm| self.vars.get(*nm).is_some_and(|v| v.is_number()))
            .map(|nm| format!("{} = {}", nm, show(&self.vars[nm])))
            .collect();
        let fixed_note = if fixed.is_empty() {
            None
        } else {
            Some(format!(
                "Fixed by your variables: {}. These names enter the model as those numbers, not as parameters to fit; to fit one, give it a start value, as in fit(y ~ a*exp(b*x), d, {{a: 1, b: 0.1}}), or clear it first.",
                fixed.join(", ")
            ))
        };
        let r = if !params.is_empty() || start.is_some() {
            self.nonlinear_fit(formula, data.as_ref(), &params, start.as_ref())
        } else {
            let (d, _) = self.design(formula, data.as_ref())?;
            match kind {
                Kind::Linear => self.linear_fit(&d),
                Kind::Logistic => self.logistic_fit(&d),
            }
        };
        if let (Ok(_), Some(n)) = (&r, fixed_note) {
            self.note(n);
        }
        r
    }

    /// whether a record written in fit(...) holds columns (the data) rather than start values
    fn is_data_record(&mut self, n: &Node) -> R<bool> {
        let v = self.eval(n)?;
        Ok(crate::lang::as_record(&v).is_some_and(|f| {
            f.iter()
                .any(|(_, c)| column(c).is_some_and(|c| c.len() > 1))
        }))
    }

    fn linear_fit(&mut self, d: &Design) -> R<Expr> {
        let n = d.y.len();
        let p = d.cols.len();
        if n <= p {
            return Err(format!(
                "fit: {} rows are too few for {} coefficients",
                n, p
            ));
        }
        // exact data: exact normal equations; decimals come back as decimals
        let all: Vec<&Expr> = d.cols.iter().flatten().chain(d.y.iter()).collect();
        let exact = all.iter().all(|e| exact_of(e).is_some());
        let xf: Vec<Vec<f64>> = (0..n)
            .map(|i| d.cols.iter().map(|c| f64_of(&c[i])).collect())
            .collect();
        let yf: Vec<f64> = d.y.iter().map(f64_of).collect();
        let coefs: Vec<Expr> = if exact {
            let x: Vec<Vec<Number>> = (0..n)
                .map(|i| d.cols.iter().map(|c| exact_of(&c[i]).unwrap()).collect())
                .collect();
            let y: Vec<Number> = d.y.iter().map(|e| exact_of(e).unwrap()).collect();
            let mut m = vec![vec![Number::zero(); p]; p];
            let mut b = vec![Number::zero(); p];
            for (row, yi) in x.iter().zip(&y) {
                for a in 0..p {
                    b[a] = b[a].add(row[a].mul(yi));
                    for c in 0..p {
                        m[a][c] = m[a][c].add(row[a].mul(&row[c]));
                    }
                }
            }
            let sol = solve_exact(m, b).ok_or(
                "fit: the terms are linearly dependent (one is a combination of the others)",
            )?;
            // with calc = "eval" fitted coefficients come out in digits, as other results do
            let digits = self.calc_mode() == "eval";
            sol.into_iter()
                .map(|c| {
                    if digits && !c.is_integer() {
                        Expr::float(c.to_f64())
                    } else {
                        Expr::Num(c)
                    }
                })
                .collect()
        } else {
            let c = ols_f64(&xf, &yf).ok_or(
                "fit: the terms are linearly dependent (one is a combination of the others)",
            )?;
            c.into_iter().map(Expr::float).collect()
        };
        self.fit_coefs = d.names.iter().cloned().zip(coefs.iter().cloned()).collect();
        let cf: Vec<f64> = coefs.iter().map(f64_of).collect();
        // statistics in floats
        let fitted: Vec<f64> = xf
            .iter()
            .map(|r| r.iter().zip(&cf).map(|(a, b)| a * b).sum())
            .collect();
        let sse: f64 = yf.iter().zip(&fitted).map(|(y, f)| (y - f).powi(2)).sum();
        let has_icpt = d.term_of.first() == Some(&None);
        let ybar = yf.iter().sum::<f64>() / n as f64;
        let sst: f64 = if has_icpt {
            yf.iter().map(|y| (y - ybar).powi(2)).sum()
        } else {
            yf.iter().map(|y| y * y).sum()
        };
        let df = (n - p) as f64;
        let s2 = sse / df;
        let inv = inverse(&xtx(&xf));
        let mut lines = vec![
            format!("Least squares, {} rows, {} coefficients.", n, p),
            String::new(),
            "term | estimate | std. error | t | p".into(),
            "--- | --- | --- | --- | ---".into(),
        ];
        for j in 0..p {
            let (se, t, pv) = match &inv {
                Some(iv) if s2 > 0.0 => {
                    let se = (s2 * iv[j][j]).sqrt();
                    let t = cf[j] / se;
                    (fmt(se), fmt(t), fmt_p(t_two_sided(t, df)))
                }
                _ => ("0".into(), "-".into(), "-".into()),
            };
            lines.push(format!(
                "{} | {} | {} | {} | {}",
                d.names[j],
                show(&coefs[j]),
                se,
                t,
                pv
            ));
        }
        let r2 = if sst > 0.0 { 1.0 - sse / sst } else { 1.0 };
        let k = if has_icpt { p - 1 } else { p };
        let adj = 1.0 - (1.0 - r2) * ((n as f64) - if has_icpt { 1.0 } else { 0.0 }) / df;
        let mut summary = format!(
            "R² = {}, adjusted R² = {}, residual standard error {} on {} degrees of freedom.",
            fmt(r2),
            fmt(adj),
            fmt(s2.sqrt()),
            n - p
        );
        if k > 0 && s2 > 0.0 {
            let f = ((sst - sse) / k as f64) / s2;
            summary += &format!(
                " F = {} on {} and {} degrees of freedom, p = {}.",
                fmt(f),
                k,
                n - p,
                fmt_p(f_sf(f, k as f64, df))
            );
        }
        lines.push(String::new());
        lines.push(summary);
        lines.push(String::new());
        lines.push("p is the chance of an estimate this far from 0 if the true coefficient were 0 (a t test); R² is the fraction of the variance of the response that the model explains.".into());
        let md = lines.join("\n");
        self.note2(crate::teach::plain(&md), md);
        if d.factor {
            // factor columns have no single formula: the coefficients as a record
            return Ok(crate::lang::record(
                d.names.iter().cloned().zip(coefs).collect(),
            ));
        }
        Ok(simplify_model(add(d
            .exprs
            .iter()
            .zip(coefs)
            .map(|(e, c)| mul2(c, e.clone()))
            .collect())))
    }

    fn logistic_fit(&mut self, d: &Design) -> R<Expr> {
        let n = d.y.len();
        let p = d.cols.len();
        let x: Vec<Vec<f64>> = (0..n)
            .map(|i| d.cols.iter().map(|c| f64_of(&c[i])).collect())
            .collect();
        let y: Vec<f64> = d.y.iter().map(f64_of).collect();
        if y.iter().any(|v| *v != 0.0 && *v != 1.0) {
            return Err("fit(..., \"logistic\"): the response must be 0 or 1 on every row".into());
        }
        // iteratively reweighted least squares (Newton's method on the log-likelihood)
        let mut b = vec![0.0; p];
        let mut converged = false;
        let mut iters = 0;
        for it in 0..100 {
            iters = it + 1;
            let eta: Vec<f64> = x
                .iter()
                .map(|r| r.iter().zip(&b).map(|(a, c)| a * c).sum())
                .collect();
            let mu: Vec<f64> = eta.iter().map(|e| 1.0 / (1.0 + (-e).exp())).collect();
            let mut h = vec![vec![0.0; p]; p];
            let mut g = vec![0.0; p];
            for i in 0..n {
                let w = (mu[i] * (1.0 - mu[i])).max(1e-12);
                for a in 0..p {
                    g[a] += x[i][a] * (y[i] - mu[i]);
                    for c in 0..p {
                        h[a][c] += w * x[i][a] * x[i][c];
                    }
                }
            }
            let hi = inverse(&h).ok_or("fit: the logistic model is singular (a term is constant or the classes are separated perfectly)")?;
            let step: Vec<f64> = (0..p)
                .map(|a| (0..p).map(|c| hi[a][c] * g[c]).sum())
                .collect();
            for a in 0..p {
                b[a] += step[a];
            }
            if b.iter().any(|v| v.abs() > 1e6) {
                return Err("fit: the coefficients grow without bound: the two classes are separated perfectly by the terms".into());
            }
            if step.iter().map(|s| s.abs()).fold(0.0, f64::max) < 1e-10 {
                converged = true;
                break;
            }
        }
        if !converged {
            return Err("fit: the logistic fit did not converge in 100 steps".into());
        }
        let eta: Vec<f64> = x
            .iter()
            .map(|r| r.iter().zip(&b).map(|(a, c)| a * c).sum())
            .collect();
        let mu: Vec<f64> = eta.iter().map(|e| 1.0 / (1.0 + (-e).exp())).collect();
        let mut h = vec![vec![0.0; p]; p];
        for i in 0..n {
            let w = mu[i] * (1.0 - mu[i]);
            for a in 0..p {
                for c in 0..p {
                    h[a][c] += w * x[i][a] * x[i][c];
                }
            }
        }
        let cov = inverse(&h).unwrap_or(vec![vec![f64::NAN; p]; p]);
        let ll = |m: &[f64]| -> f64 {
            y.iter()
                .zip(m)
                .map(|(y, m)| {
                    if *y == 1.0 {
                        m.max(1e-300).ln()
                    } else {
                        (1.0 - m).max(1e-300).ln()
                    }
                })
                .sum()
        };
        let dev = -2.0 * ll(&mu);
        let ybar = y.iter().sum::<f64>() / n as f64;
        let null_dev = -2.0 * ll(&vec![ybar; n]);
        let mut lines = vec![
            format!(
                "Logistic regression, {} rows: P(y = 1) = 1/(1 + e^(−η)) with η linear in the terms, fitted by maximum likelihood ({} Newton steps).",
                n, iters
            ),
            String::new(),
            "term | estimate | std. error | z | p | odds ratio e^estimate".into(),
            "--- | --- | --- | --- | --- | ---".into(),
        ];
        for j in 0..p {
            let se = cov[j][j].sqrt();
            let z = b[j] / se;
            let pv = crate::special::erfc(z.abs() / std::f64::consts::SQRT_2);
            lines.push(format!(
                "{} | {} | {} | {} | {} | {}",
                d.names[j],
                fmt(b[j]),
                fmt(se),
                fmt(z),
                fmt_p(pv),
                fmt(b[j].exp())
            ));
        }
        let k = (p - 1) as f64;
        let chi = null_dev - dev;
        lines.push(String::new());
        lines.push(format!(
            "Deviance {} against {} for the intercept-only model; the drop {} is χ² with {} degrees of freedom, p = {}. AIC = {}.",
            fmt(dev), fmt(null_dev), fmt(chi), p - 1, fmt_p(stats::chi2_sf(chi, k)), fmt(dev + 2.0 * p as f64)
        ));
        let md = lines.join("\n");
        self.note2(crate::teach::plain(&md), md);
        let coefs: Vec<Expr> = b.iter().map(|v| Expr::float(*v)).collect();
        self.fit_coefs = d.names.iter().cloned().zip(coefs.iter().cloned()).collect();
        if d.factor {
            return Ok(crate::lang::record(
                d.names.iter().cloned().zip(coefs).collect(),
            ));
        }
        // 1/(1 + exp(-eta)), with the signs of -eta written into its coefficients
        let neg_eta = add(d
            .exprs
            .iter()
            .zip(b.iter())
            .map(|(e, c)| mul2(Expr::float(-*c), e.clone()))
            .collect());
        Ok(div(Expr::one(), add2(Expr::one(), exp(neg_eta))))
    }

    fn nonlinear_fit(
        &mut self,
        formula: &Node,
        data: Option<&Node>,
        params: &[String],
        start: Option<&Node>,
    ) -> R<Expr> {
        let (cols, lhs, rhs) = self.model_data(formula, data)?;
        let col_names: Vec<String> = cols.iter().map(|(k, _)| k.clone()).collect();
        if cols.iter().any(|(_, c)| matches!(c, Col::Text(_))) {
            // text columns cannot enter a formula; drop them from the bindings
        }
        let num_cols: Vec<(String, Vec<f64>)> = cols
            .iter()
            .filter_map(|(k, c)| match c {
                Col::Num(v) => Some((k.clone(), v.iter().map(f64_of).collect())),
                _ => None,
            })
            .collect();
        let mut hidden = col_names.clone();
        hidden.extend(params.iter().cloned());
        let model = self.eval_hidden(&rhs, &hidden)?;
        let resp = self.eval_hidden(&lhs, &hidden)?;
        // start values
        let mut b: Vec<f64> = vec![1.0; params.len()];
        let mut names: Vec<String> = params.to_vec();
        if let Some(Node::Record(fields)) = start {
            for (k, v) in fields {
                let val = crate::numeric::value(&self.eval(v)?);
                match names.iter().position(|p| p == k) {
                    Some(j) => b[j] = val,
                    None => {
                        names.push(k.clone());
                        b.push(val);
                    }
                }
            }
        }
        if names.is_empty() {
            return Err("fit: the model has no parameters to fit".into());
        }
        let mut all: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
        all.extend(num_cols.iter().map(|(k, _)| k.as_str()));
        let fcode = crate::numeric::compile(&model, &all);
        let ycode = crate::numeric::compile(&resp, &all);
        let jcode: Vec<_> = names
            .iter()
            .map(|p| crate::numeric::compile(&crate::calc::deriv(&model, p), &all))
            .collect();
        let n = num_cols
            .first()
            .map(|c| c.1.len())
            .ok_or("fit: no numeric columns")?;
        let row_args = |b: &[f64], i: usize| -> Vec<f64> {
            let mut v = b.to_vec();
            v.extend(num_cols.iter().map(|(_, c)| c[i]));
            v
        };
        let ys: Vec<f64> = (0..n)
            .map(|i| crate::numeric::run(&ycode, &row_args(&b, i)))
            .collect();
        let resid = |b: &[f64]| -> Vec<f64> {
            (0..n)
                .map(|i| ys[i] - crate::numeric::run(&fcode, &row_args(b, i)))
                .collect()
        };
        let sse = |r: &[f64]| r.iter().map(|v| v * v).sum::<f64>();
        let p = names.len();
        if n <= p {
            return Err(format!("fit: {} rows are too few for {} parameters", n, p));
        }
        // Levenberg-Marquardt
        let mut lambda = 1e-3;
        let mut r = resid(&b);
        let mut s = sse(&r);
        if !s.is_finite() {
            return Err("fit: the model is not finite at the start values; give others, as in fit(y ~ a*exp(b*x), d, {a: 1, b: 0.1})".into());
        }
        let mut iters = 0;
        let mut converged = false;
        for it in 0..500 {
            iters = it + 1;
            let jac: Vec<Vec<f64>> = (0..n)
                .map(|i| {
                    jcode
                        .iter()
                        .map(|c| crate::numeric::run(c, &row_args(&b, i)))
                        .collect()
                })
                .collect();
            let mut a = xtx(&jac);
            let g: Vec<f64> = (0..p)
                .map(|k| (0..n).map(|i| jac[i][k] * r[i]).sum())
                .collect();
            let mut improved = false;
            for _ in 0..30 {
                let mut aa = a.clone();
                for k in 0..p {
                    aa[k][k] += lambda * a[k][k].max(1e-12);
                }
                let Some(inv) = inverse(&aa) else {
                    lambda *= 10.0;
                    continue;
                };
                let step: Vec<f64> = (0..p)
                    .map(|k| (0..p).map(|c| inv[k][c] * g[c]).sum())
                    .collect();
                let nb: Vec<f64> = b.iter().zip(&step).map(|(x, d)| x + d).collect();
                let nr = resid(&nb);
                let ns = sse(&nr);
                if ns.is_finite() && ns <= s {
                    let rel = (s - ns) / s.max(1e-300);
                    let small = step
                        .iter()
                        .zip(&b)
                        .all(|(d, x)| d.abs() <= 1e-10 * (x.abs() + 1e-10));
                    b = nb;
                    r = nr;
                    s = ns;
                    lambda = (lambda / 10.0).max(1e-15);
                    improved = true;
                    if rel < 1e-14 || small {
                        converged = true;
                    }
                    break;
                }
                lambda *= 10.0;
            }
            a.clear();
            if converged || !improved {
                converged = true;
                break;
            }
        }
        if !converged {
            return Err(
                "fit: the nonlinear fit did not converge in 500 steps; try other start values"
                    .into(),
            );
        }
        let jac: Vec<Vec<f64>> = (0..n)
            .map(|i| {
                jcode
                    .iter()
                    .map(|c| crate::numeric::run(c, &row_args(&b, i)))
                    .collect()
            })
            .collect();
        let df = (n - p) as f64;
        let s2 = s / df;
        let cov = inverse(&xtx(&jac));
        let mut lines = vec![
            format!(
                "Nonlinear least squares (Levenberg–Marquardt), {} rows, {} parameters, {} steps.",
                n, p, iters
            ),
            String::new(),
            "parameter | estimate | std. error | t | p".into(),
            "--- | --- | --- | --- | ---".into(),
        ];
        for k in 0..p {
            let (se, t, pv) = match &cov {
                Some(c) => {
                    let se = (s2 * c[k][k]).sqrt();
                    let t = b[k] / se;
                    (fmt(se), fmt(t), fmt_p(t_two_sided(t, df)))
                }
                None => ("-".into(), "-".into(), "-".into()),
            };
            lines.push(format!(
                "{} | {} | {} | {} | {}",
                names[k],
                fmt(b[k]),
                se,
                t,
                pv
            ));
        }
        lines.push(String::new());
        lines.push(format!("Residual standard error {} on {} degrees of freedom. The standard errors come from the linearized model at the estimate; another start can find another local minimum.", fmt(s2.sqrt()), n - p));
        let md = lines.join("\n");
        self.note2(crate::teach::plain(&md), md);
        self.fit_coefs = names
            .iter()
            .cloned()
            .zip(b.iter().map(|v| Expr::float(*v)))
            .collect();
        let mut out = model;
        for (k, v) in names.iter().zip(&b) {
            out = crate::calc::subst(&out, k, &Expr::float(*v));
        }
        Ok(crate::calc::simplify(&out))
    }

    fn anova_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let (formula, data) = match args {
            [f] => (f, None),
            [f, d] => (f, Some(d)),
            _ => return Err("usage: anova(y ~ group, d) or anova(y ~ a + b, d)".into()),
        };
        let (d, _) = self.design(formula, data)?;
        let n = d.y.len();
        if d.term_of.first() != Some(&None) {
            return Err("anova: the model needs its intercept".into());
        }
        // exact data gives exact sums of squares; any float makes them floats
        let exact: Option<(Vec<Number>, Vec<Vec<Number>>)> =
            d.y.iter()
                .map(exact_of)
                .collect::<Option<Vec<_>>>()
                .and_then(|y| {
                    let x: Option<Vec<Vec<Number>>> = (0..n)
                        .map(|i| d.cols.iter().map(|c| exact_of(&c[i])).collect())
                        .collect();
                    x.map(|x| (y, x))
                });
        let y: Vec<f64> = d.y.iter().map(f64_of).collect();
        let x: Vec<Vec<f64>> = (0..n)
            .map(|i| d.cols.iter().map(|c| f64_of(&c[i])).collect())
            .collect();
        let sse_of = |cols: &[usize]| -> R<Number> {
            if let Some((ye, xe)) = &exact {
                let xs: Vec<Vec<Number>> = xe
                    .iter()
                    .map(|r| cols.iter().map(|&j| r[j].clone()).collect())
                    .collect();
                let k = cols.len();
                let mut m = vec![vec![Number::zero(); k]; k];
                let mut b = vec![Number::zero(); k];
                for (r, yi) in xs.iter().zip(ye) {
                    for a in 0..k {
                        b[a] = b[a].add(r[a].mul(yi));
                        for c in 0..k {
                            m[a][c] = m[a][c].add(r[a].mul(&r[c]));
                        }
                    }
                }
                let c = solve_exact(m, b).ok_or("anova: the terms are linearly dependent")?;
                let mut sse = Number::zero();
                for (r, yi) in xs.iter().zip(ye) {
                    let mut fit = Number::zero();
                    for (a, ca) in r.iter().zip(&c) {
                        fit = fit.add(a.mul(ca));
                    }
                    let e = yi.sub(fit);
                    sse = sse.add(e.mul(&e));
                }
                return Ok(sse);
            }
            let xs: Vec<Vec<f64>> = x
                .iter()
                .map(|r| cols.iter().map(|&j| r[j]).collect())
                .collect();
            let c = ols_f64(&xs, &y).ok_or("anova: the terms are linearly dependent")?;
            Ok(Number::Float(
                xs.iter()
                    .zip(&y)
                    .map(|(r, yi)| (yi - r.iter().zip(&c).map(|(a, b)| a * b).sum::<f64>()).powi(2))
                    .sum(),
            ))
        };
        // sequential sums of squares: add the terms one at a time
        let nterms = d.term_names.len();
        let mut used = vec![0usize];
        let mut prev = sse_of(&used)?;
        let mut rows: Vec<(String, usize, Number)> = vec![];
        for t in 0..nterms {
            let cols: Vec<usize> = (0..d.cols.len())
                .filter(|&j| d.term_of[j] == Some(t))
                .collect();
            used.extend(&cols);
            let now = sse_of(&used)?;
            rows.push((d.term_names[t].clone(), cols.len(), prev.sub(&now)));
            prev = now;
        }
        let dfr = n - used.len();
        if dfr == 0 {
            return Err("anova: no degrees of freedom are left for the residuals".into());
        }
        let over = |a: &Number, k: usize| a.div(&Number::int(k as i128)).unwrap();
        let msr = over(&prev, dfr);
        let mut md = vec![
            "Analysis of variance (sequential sums of squares: each term after the ones before it).".to_string(),
            String::new(),
            "term | df | sum of squares | mean square | F | p".into(),
            "--- | --- | --- | --- | --- | ---".into(),
        ];
        let (mut dfs, mut sss, mut mss, mut fs, mut ps) = (vec![], vec![], vec![], vec![], vec![]);
        for (name, df, ss) in &rows {
            let ms = over(ss, *df);
            let f = if msr.is_zero() {
                Number::Float(f64::INFINITY)
            } else {
                ms.div(&msr).unwrap()
            };
            let p = if f.to_f64().is_infinite() {
                0.0
            } else {
                f_sf(f.to_f64(), *df as f64, dfr as f64)
            };
            md.push(format!(
                "{} | {} | {} | {} | {} | {}",
                name,
                df,
                fmt(ss.to_f64()),
                fmt(ms.to_f64()),
                fmt(f.to_f64()),
                fmt_p(p)
            ));
            dfs.push(Expr::int(*df as i128));
            sss.push(Expr::Num(ss.clone()));
            mss.push(Expr::Num(ms));
            fs.push(Expr::Num(f));
            ps.push(Expr::float(p));
        }
        md.push(format!(
            "residuals | {} | {} | {} | | ",
            dfr,
            fmt(prev.to_f64()),
            fmt(msr.to_f64())
        ));
        md.push(String::new());
        md.push("F compares the variation a term explains with the variation left over; p is the chance of an F this large if the term had no effect.".into());
        let md = md.join("\n");
        self.note2(crate::teach::plain(&md), md);
        // with calc = "eval": the table in digits
        let decimals = self.calc_mode() == "eval";
        if decimals {
            for v in [&mut sss, &mut mss, &mut fs] {
                for e in v.iter_mut() {
                    *e = Expr::float(f64_of(e));
                }
            }
        }
        let mut terms: Vec<Expr> = rows.iter().map(|(n, _, _)| Expr::Str(n.clone())).collect();
        terms.push(Expr::Str("residuals".into()));
        dfs.push(Expr::int(dfr as i128));
        sss.push(if decimals {
            Expr::float(prev.to_f64())
        } else {
            Expr::Num(prev)
        });
        mss.push(if decimals {
            Expr::float(msr.to_f64())
        } else {
            Expr::Num(msr)
        });
        let rowv = |v: Vec<Expr>| Expr::Matrix(vec![v]);
        Ok(crate::lang::record(vec![
            ("term".into(), crate::lang::list(terms)),
            ("df".into(), rowv(dfs)),
            ("ss".into(), rowv(sss)),
            ("ms".into(), rowv(mss)),
            ("f".into(), rowv(fs)),
            ("p".into(), rowv(ps)),
        ]))
    }
}

fn simplify_model(e: Expr) -> Expr {
    crate::calc::simplify(&e)
}

/// a factor level as part of a coefficient name: letters, digits and _ only
fn level_name(s: &str) -> String {
    s.chars()
        .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
        .collect()
}

/// one Kaplan-Meier curve: the distinct event times, the number at risk and
/// the events there, and the survival estimate just after each, exact for exact times
struct Curve {
    t: Vec<Number>,
    n: Vec<i128>,
    d: Vec<i128>,
    s: Vec<Number>,
    se: Vec<f64>,
}

fn km_curve(times: &[Number], events: &[bool]) -> Curve {
    let mut ev: Vec<Number> = times
        .iter()
        .zip(events)
        .filter(|(_, e)| **e)
        .map(|(t, _)| t.clone())
        .collect();
    ev.sort_by(|a, b| a.cmp_value(b));
    ev.dedup_by(|a, b| a.cmp_value(&*b) == std::cmp::Ordering::Equal);
    let mut c = Curve {
        t: vec![],
        n: vec![],
        d: vec![],
        s: vec![],
        se: vec![],
    };
    let mut surv = Number::one();
    let mut green = 0.0;
    for tk in ev {
        let n = times
            .iter()
            .filter(|t| t.cmp_value(&tk) != std::cmp::Ordering::Less)
            .count() as i128;
        let d = times
            .iter()
            .zip(events)
            .filter(|(t, e)| **e && t.cmp_value(&tk) == std::cmp::Ordering::Equal)
            .count() as i128;
        surv = surv.mul(Number::one().sub(Number::rat(d, n).unwrap()));
        if n > d {
            green += d as f64 / (n as f64 * (n - d) as f64);
        }
        let sv = surv.to_f64();
        c.se.push(if n > d { sv * green.sqrt() } else { 0.0 });
        c.t.push(tk);
        c.n.push(n);
        c.d.push(d);
        c.s.push(surv.clone());
    }
    c
}

fn curve_record(c: &Curve) -> Expr {
    let rowv = |v: Vec<Expr>| Expr::Matrix(vec![v]);
    crate::lang::record(vec![
        (
            "t".into(),
            rowv(c.t.iter().cloned().map(Expr::Num).collect()),
        ),
        (
            "s".into(),
            rowv(c.s.iter().cloned().map(Expr::Num).collect()),
        ),
        (
            "n".into(),
            rowv(c.n.iter().map(|v| Expr::int(*v)).collect()),
        ),
        (
            "d".into(),
            rowv(c.d.iter().map(|v| Expr::int(*v)).collect()),
        ),
    ])
}

fn curve_table(c: &Curve) -> Vec<String> {
    let mut md = vec![
        "time | at risk | events | survival | std. error".to_string(),
        "--- | --- | --- | --- | ---".into(),
    ];
    for k in 0..c.t.len() {
        md.push(format!(
            "{} | {} | {} | {} | {}",
            show(&Expr::Num(c.t[k].clone())),
            c.n[k],
            c.d[k],
            show(&Expr::Num(c.s[k].clone())),
            fmt(c.se[k])
        ));
    }
    let half = Number::rat(1, 2).unwrap();
    let median =
        c.t.iter()
            .zip(&c.s)
            .find(|(_, s)| s.cmp_value(&half) != std::cmp::Ordering::Greater)
            .map(|(t, _)| show(&Expr::Num(t.clone())));
    md.push(String::new());
    md.push(match median {
        Some(m) => format!(
            "Median survival time {} (the first time the curve is at or below 1/2).",
            m
        ),
        None => "The curve stays above 1/2, so the median survival time is not reached.".into(),
    });
    md
}

impl Session {
    fn survival_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: survival(t, event) or survival(t, event, group): t the times, event 1 for an event and 0 for censored";
        if args.len() < 2 || args.len() > 3 {
            return Err(usage.into());
        }
        let vals: Vec<Expr> = args.iter().map(|a| self.eval(a)).collect::<R<_>>()?;
        let Some(Col::Num(tv)) = column(&vals[0]) else {
            return Err(format!(
                "survival: the times must be a vector of numbers; {}",
                usage
            ));
        };
        let Some(Col::Num(ev)) = column(&vals[1]) else {
            return Err(format!(
                "survival: the events must be a vector of 0s and 1s; {}",
                usage
            ));
        };
        if tv.len() != ev.len() {
            return Err("survival: the times and the events must have the same length".into());
        }
        let times: Vec<Number> = tv
            .iter()
            .map(|t| {
                t.num()
                    .ok_or_else(|| "survival: the times must be numbers".to_string())
            })
            .collect::<R<_>>()?;
        let events: Vec<bool> = ev
            .iter()
            .map(|e| match e.num().and_then(|n| n.as_int()) {
                Some(0) => Ok(false),
                Some(1) => Ok(true),
                _ => Err(
                    "survival: each event must be 1 (the event happened) or 0 (censored)"
                        .to_string(),
                ),
            })
            .collect::<R<_>>()?;
        if args.len() == 2 {
            let c = km_curve(&times, &events);
            let mut md = vec!["Kaplan-Meier estimate: at each event time the survival drops by the factor 1 - events/at risk; censored times only leave the risk set.".to_string(), String::new()];
            md.extend(curve_table(&c));
            md.push("The standard errors are Greenwood's.".into());
            let md = md.join("\n");
            self.note2(crate::teach::plain(&md), md);
            return Ok(curve_record(&c));
        }
        // groups: one curve each, and the log-rank test
        let groups: Vec<String> = match column(&vals[2]) {
            Some(Col::Text(v)) => v,
            Some(Col::Num(v)) => v.iter().map(show).collect(),
            None => {
                return Err("survival: the groups must be a vector of numbers or of text".into());
            }
        };
        if groups.len() != times.len() {
            return Err("survival: the groups must have the same length as the times".into());
        }
        let mut levels = groups.clone();
        levels.sort();
        levels.dedup();
        if levels.len() < 2 {
            return Err("survival: give at least two groups to compare".into());
        }
        let mut fields = vec![];
        let mut md = vec![];
        for lv in &levels {
            let idx: Vec<usize> = (0..times.len()).filter(|&i| groups[i] == *lv).collect();
            let c = km_curve(
                &idx.iter().map(|&i| times[i].clone()).collect::<Vec<_>>(),
                &idx.iter().map(|&i| events[i]).collect::<Vec<_>>(),
            );
            md.push(format!("Group {}:", lv));
            md.push(String::new());
            md.extend(curve_table(&c));
            md.push(String::new());
            // a field name: group 1 is g1
            let nm = level_name(lv);
            let nm = if nm.starts_with(|c: char| c.is_ascii_alphabetic()) {
                nm
            } else {
                format!("g{}", nm)
            };
            fields.push((nm, curve_record(&c)));
        }
        // log-rank: observed minus expected events per group, over the pooled event times
        let k = levels.len();
        let all = km_curve(&times, &events);
        let mut o_e = vec![0.0; k];
        let mut v = vec![vec![0.0; k]; k];
        for (j, tj) in all.t.iter().enumerate() {
            let (n, d) = (all.n[j] as f64, all.d[j] as f64);
            let ng: Vec<f64> = levels
                .iter()
                .map(|lv| {
                    (0..times.len())
                        .filter(|&i| {
                            groups[i] == *lv && times[i].cmp_value(tj) != std::cmp::Ordering::Less
                        })
                        .count() as f64
                })
                .collect();
            let dg: Vec<f64> = levels
                .iter()
                .map(|lv| {
                    (0..times.len())
                        .filter(|&i| {
                            groups[i] == *lv
                                && events[i]
                                && times[i].cmp_value(tj) == std::cmp::Ordering::Equal
                        })
                        .count() as f64
                })
                .collect();
            for a in 0..k {
                o_e[a] += dg[a] - d * ng[a] / n;
                if n > 1.0 {
                    for b in 0..k {
                        let delta = if a == b { 1.0 } else { 0.0 };
                        v[a][b] += d * (n - d) / (n - 1.0) * ng[a] / n * (delta - ng[b] / n);
                    }
                }
            }
        }
        let m = k - 1;
        let vs: Vec<Vec<f64>> = v[..m].iter().map(|r| r[..m].to_vec()).collect();
        let vi =
            inverse(&vs).ok_or("survival: the log-rank variance is singular (too few events)")?;
        let mut chi = 0.0;
        for a in 0..m {
            for b in 0..m {
                chi += o_e[a] * vi[a][b] * o_e[b];
            }
        }
        let p = stats::chi2_sf(chi, m as f64);
        md.push(format!(
            "Log-rank test: χ² = {} with {} degree{} of freedom, p = {}. p is the chance of curves this far apart if the groups had the same survival.",
            fmt(chi), m, if m == 1 { "" } else { "s" }, fmt_p(p)
        ));
        let md = md.join("\n");
        self.note2(crate::teach::plain(&md), md);
        fields.push(("chi2".into(), Expr::float(chi)));
        fields.push(("p".into(), Expr::float(p)));
        Ok(crate::lang::record(fields))
    }
}
