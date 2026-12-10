//! Your own rewrite rules: r = rule(f(a + b), f(a)*f(b), [a, b]) is a value;
//! rewrite(e, r) applies it wherever it matches, simplify(e, r) uses it as one
//! more step and keeps the result only when it is shorter.
//!
//! Matching is structural. The listed letters match any expression (the same
//! one at each place they occur), and a letter with an assumption
//! (assume(a > 0)) matches only expressions known to satisfy it. Sums and
//! products match in any order: the pattern's terms are paired with the
//! expression's, and a last letter takes all the terms that are left
//! (a + b against x + y + z gives a = x, b = y + z).

use crate::build::{add, mul};
use crate::expr::Expr;
use std::collections::BTreeMap;

type R<T> = Result<T, String>;
type Binds = BTreeMap<String, Expr>;

pub struct Rule {
    pub pattern: Expr,
    pub replacement: Expr,
    pub letters: Vec<String>,
}

/// the value rule(pattern, replacement, [letters]), as it prints and reads back
pub fn value(pattern: Expr, replacement: Expr, letters: &[String]) -> Expr {
    let row: Vec<Expr> = letters.iter().map(|l| Expr::sym(l)).collect();
    Expr::Apply(
        "rule".into(),
        vec![pattern, replacement, Expr::Matrix(vec![row])],
    )
}

/// the rule held in a value, if it is one
pub fn from_value(e: &Expr) -> Option<Rule> {
    let Expr::Apply(f, a) = e else {
        return None;
    };
    if f != "rule" || a.len() != 3 {
        return None;
    }
    let letters = match &a[2] {
        Expr::Matrix(m) => m
            .iter()
            .flatten()
            .map(|l| match l {
                Expr::Sym(s) => Some(s.clone()),
                _ => None,
            })
            .collect::<Option<Vec<_>>>()?,
        Expr::Sym(s) => vec![s.clone()],
        _ => return None,
    };
    Some(Rule {
        pattern: a[0].clone(),
        replacement: a[1].clone(),
        letters,
    })
}

/// the rules in a value: one rule, or a row of them
pub fn rules_of(e: &Expr) -> Option<Vec<Rule>> {
    match e {
        Expr::Matrix(m) => m.iter().flatten().map(from_value).collect(),
        other => from_value(other).map(|r| vec![r]),
    }
}

/// does the bound expression satisfy what is assumed about the letter?
fn allowed(letter: &str, v: &Expr) -> bool {
    let f = crate::assume::facts(letter);
    if let Some(s) = f.sign {
        if crate::assume::sign(v) != Some(s) {
            return false;
        }
    }
    if f.integer && !crate::assume::is_integer(v) {
        return false;
    }
    if f.real && !crate::assume::is_real(v) {
        return false;
    }
    true
}

fn bind(letter: &str, v: &Expr, b: &mut Binds) -> bool {
    match b.get(letter) {
        Some(old) => {
            old == v
                || crate::cas::is_zero(&crate::calc::simplify(&crate::build::sub(
                    old.clone(),
                    v.clone(),
                )))
        }
        None => {
            if !allowed(letter, v) {
                return false;
            }
            b.insert(letter.to_string(), v.clone());
            true
        }
    }
}

fn is_letter(p: &Expr, letters: &[String]) -> bool {
    matches!(p, Expr::Sym(s) if letters.contains(s))
}

/// match p against e, extending the bindings; on failure the bindings are unchanged
fn matches(p: &Expr, e: &Expr, letters: &[String], b: &mut Binds) -> bool {
    if let Expr::Sym(s) = p {
        if letters.contains(s) {
            return bind(s, e, b);
        }
    }
    match (p, e) {
        (Expr::Add(ps), Expr::Add(es)) => match_ac(ps, es, letters, b, true),
        (Expr::Mul(ps), Expr::Mul(es)) => match_ac(ps, es, letters, b, false),
        (Expr::Pow(pb, px), Expr::Pow(eb, ex)) => {
            let mut t = b.clone();
            if matches(pb, eb, letters, &mut t) && matches(px, ex, letters, &mut t) {
                *b = t;
                return true;
            }
            false
        }
        (Expr::Func(pf, pa), Expr::Func(ef, ea)) => pf == ef && matches(pa, ea, letters, b),
        (Expr::Apply(pf, pa), Expr::Apply(ef, ea)) => {
            if pf != ef || pa.len() != ea.len() {
                return false;
            }
            let mut t = b.clone();
            for (x, y) in pa.iter().zip(ea) {
                if !matches(x, y, letters, &mut t) {
                    return false;
                }
            }
            *b = t;
            true
        }
        _ => p == e,
    }
}

/// terms (or factors) in any order; a last free letter takes all that are left
fn match_ac(ps: &[Expr], es: &[Expr], letters: &[String], b: &mut Binds, sum: bool) -> bool {
    // fixed parts first, free letters last
    let mut order: Vec<&Expr> = ps.iter().filter(|p| !is_letter(p, letters)).collect();
    order.extend(ps.iter().filter(|p| is_letter(p, letters)));
    let mut used = vec![false; es.len()];
    let mut t = b.clone();
    if go(&order, es, &mut used, letters, &mut t, sum) {
        *b = t;
        return true;
    }
    false
}

fn go(
    ps: &[&Expr],
    es: &[Expr],
    used: &mut Vec<bool>,
    letters: &[String],
    b: &mut Binds,
    sum: bool,
) -> bool {
    let left: Vec<usize> = (0..es.len()).filter(|&j| !used[j]).collect();
    let Some((p, rest)) = ps.split_first() else {
        return left.is_empty();
    };
    // the last pattern part, a free letter: everything left
    if rest.is_empty() && is_letter(p, letters) && left.len() > 1 {
        let parts: Vec<Expr> = left.iter().map(|&j| es[j].clone()).collect();
        let v = if sum { add(parts) } else { mul(parts) };
        return matches(p, &v, letters, b);
    }
    for j in left {
        let mut t = b.clone();
        if matches(p, &es[j], letters, &mut t) {
            used[j] = true;
            if go(rest, es, used, letters, &mut t, sum) {
                *b = t;
                return true;
            }
            used[j] = false;
        }
    }
    false
}

/// the replacement with the bound letters put in, all at once
fn instantiate(e: &Expr, b: &Binds) -> Expr {
    match e {
        Expr::Sym(s) => b.get(s).cloned().unwrap_or_else(|| e.clone()),
        _ => e.map_children(&mut |c| instantiate(c, b)),
    }
}

/// put an expression together again, so 2*(3*x) is 6*x and x + 0 is x
fn rebuild(e: &Expr) -> Expr {
    let e = e.map_children(&mut |c| rebuild(c));
    match e {
        Expr::Add(v) => add(v),
        Expr::Mul(v) => mul(v),
        Expr::Pow(b, x) => crate::build::pow(*b, *x),
        Expr::Func(f, a) => crate::build::func(f, *a),
        other => other,
    }
}

/// one pass, from the inside out; Some when something changed
fn pass(e: &Expr, rules: &[Rule]) -> (Expr, bool) {
    let mut changed = false;
    let inner = e.map_children(&mut |c| {
        let (v, ch) = pass(c, rules);
        changed |= ch;
        v
    });
    for r in rules {
        let mut b = Binds::new();
        if matches(&r.pattern, &inner, &r.letters, &mut b) {
            let out = rebuild(&instantiate(&r.replacement, &b));
            if out != inner {
                return (out, true);
            }
        }
    }
    (inner, changed)
}

/// apply the rules until nothing changes
pub fn apply(e: &Expr, rules: &[Rule]) -> R<Expr> {
    let mut cur = e.clone();
    // a rule that feeds itself (g(a) -> g(g(a))) grows the expression each pass
    let limit = 20 * e.size() + 2000;
    for _ in 0..100 {
        let (next, changed) = pass(&cur, rules);
        if !changed {
            return Ok(next);
        }
        if next.size() > limit {
            return Err("rewrite: the rules keep making the expression larger".into());
        }
        cur = next;
    }
    Err("rewrite: the rules still change the expression after 100 passes (a rule may undo another, or feed itself)".into())
}

/// simplify with the rules as one more step: the shortest of simplify alone,
/// the rules then simplify, and simplify then the rules then simplify
pub fn simplify_with(e: &Expr, rules: &[Rule]) -> R<Expr> {
    let s0 = crate::calc::simplify_target(e);
    let s1 = crate::calc::simplify_target(&apply(e, rules)?);
    let s2 = crate::calc::simplify_target(&apply(&s0, rules)?);
    let mut best = s0;
    for c in [s1, s2] {
        if c.size() < best.size() {
            best = c;
        }
    }
    Ok(best)
}
