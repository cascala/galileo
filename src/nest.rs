//! Nested definite integrals over a box whose integrand depends on differences of
//! the variables, g(x - u, y - v, ...): the 1/r kernels of partial inductances and
//! potential coefficients between segments, rectangles and bars.
//!
//! For one pair, with F'' = g and F(0) = F'(0) = 0,
//!
//!   ∫_A^B ∫_C^D g(x - u) dx du = F(D - A) - F(D - B) - F(C - A) + F(C - B).
//!
//! With several pairs F is the twice repeated integral in every difference and the
//! result is the sum over the corners, as in the classical closed forms. When g is
//! even in each difference so is F, so F is found for positive differences and taken
//! at the absolute value of each corner.

use crate::assume;
use crate::build::*;
use crate::calc::{simplify, subst};
use crate::eval::{Session, R};
use crate::expr::{Expr, Func};
use crate::parser::Node;

struct Level {
    var: String,
    lo: Expr,
    hi: Expr,
}

fn diff_name(k: usize) -> String {
    format!("\u{1d460}{}", k)
}

fn upper_name(k: usize) -> String {
    format!("\u{1d461}{}", k)
}

impl Session {
    /// Some(result) when args (of the outer integrate) start a nest of integrals over a
    /// box whose integrand pairs every variable with another by a difference
    pub(crate) fn integrate_pairs(&mut self, args: &[Node]) -> Option<R<Expr>> {
        let mut levels = vec![];
        let mut node = args;
        let body;
        loop {
            let [f, x, a, b] = node else { return None };
            let Node::Ident(x) = x else { return None };
            levels.push((x.clone(), a.clone(), b.clone()));
            match f {
                Node::Call(n, inner) if (n == "integrate" || n == "int") && inner.len() == 4 => {
                    node = inner
                }
                other => {
                    body = other.clone();
                    break;
                }
            }
        }
        if levels.len() < 2 || levels.len() % 2 != 0 {
            return None;
        }
        let vars: Vec<String> = levels.iter().map(|l| l.0.clone()).collect();
        if vars.iter().enumerate().any(|(i, v)| vars[..i].contains(v)) {
            return None;
        }
        let mut lv = vec![];
        for (v, a, b) in &levels {
            let lo = self.eval(a).ok()?;
            let hi = self.eval(b).ok()?;
            if vars
                .iter()
                .any(|w| lo.contains_sym(w) || hi.contains_sym(w))
            {
                return None;
            }
            if !matches!(
                lo,
                Expr::Num(_)
                    | Expr::Sym(_)
                    | Expr::Add(_)
                    | Expr::Mul(_)
                    | Expr::Const(_)
                    | Expr::Pow(..)
            ) {
                return None;
            }
            lv.push(Level {
                var: v.clone(),
                lo,
                hi,
            });
        }
        let f = self.eval_hidden(&body, &vars).ok()?;
        if matches!(f, Expr::Matrix(_)) {
            return None;
        }
        let (g, pairs) = pair_up(&f, &lv)?;
        // even in each difference
        for k in 0..pairs.len() {
            let s = diff_name(k);
            let m = simplify(&subst(&g, &s, &neg(Expr::sym(&s))));
            if !simplify(&sub(m, g.clone())).is_zero() {
                return None;
            }
        }
        let names: Vec<String> = (0..pairs.len())
            .flat_map(|k| [diff_name(k), upper_name(k)])
            .collect();
        let saved: Vec<_> = names
            .iter()
            .map(|s| (s.clone(), assume::facts(s)))
            .collect();
        for s in &names {
            assume::set_sign(s, 1);
        }
        let r = corner_sum(&g, &pairs, &lv);
        for (s, f) in saved {
            assume::restore(&s, f);
        }
        r.map(Ok)
    }
}

/// pair the variables of a nest: x = u + s leaves no u. The integrand in the
/// differences s0, s1, ... and the pairs (index of x, index of u)
fn pair_up(f: &Expr, lv: &[Level]) -> Option<(Expr, Vec<(usize, usize)>)> {
    let vars: Vec<&str> = lv.iter().map(|l| l.var.as_str()).collect();
    // pair the variables: x = u + s leaves no u
    let n = lv.len();
    let mut used = vec![false; n];
    let mut pairs = vec![]; // (index of x, index of u)
    let mut g = f.clone();
    for i in 0..n {
        if used[i] {
            continue;
        }
        let mut hit = None;
        for j in 0..n {
            if j == i || used[j] {
                continue;
            }
            let s = Expr::sym(&diff_name(pairs.len()));
            let h = simplify(&subst(&g, &lv[i].var, &add2(Expr::sym(&lv[j].var), s)));
            if !h.contains_sym(&lv[j].var) && h.contains_sym(&diff_name(pairs.len())) {
                hit = Some((j, h));
                break;
            }
        }
        let (j, h) = hit?;
        used[i] = true;
        used[j] = true;
        pairs.push((i, j));
        g = h;
    }
    if vars.iter().any(|v| g.contains_sym(v)) {
        return None;
    }
    Some((g, pairs))
}

fn corner_sum(g: &Expr, pairs: &[(usize, usize)], lv: &[Level]) -> Option<Expr> {
    // F: twice the integral from 0 in each difference
    let mut big = g.clone();
    for k in 0..pairs.len() {
        let (s, t) = (diff_name(k), upper_name(k));
        for _ in 0..2 {
            // term by term: each is small, the whole is slow to search and to take limits of
            let terms = match &big {
                Expr::Add(v) => v.clone(),
                o => vec![o.clone()],
            };
            let mut parts = vec![];
            let mut r: R<Expr> = Ok(Expr::zero());
            for term in &terms {
                match crate::cas_cmd::definite(term, &s, &Expr::zero(), &Expr::sym(&t), 0) {
                    Ok(v) => parts.push(v),
                    Err(e) => {
                        r = Err(e);
                        break;
                    }
                }
            }
            let r = r.map(|_| add(parts));
            let r = r.ok()?;
            if r.is_float_free() {
                big = tidy(&subst(&r, &t, &Expr::sym(&s)));
            } else {
                return None;
            }
        }
    }
    // the corners of each pair: x in [C, D], u in [A, B]
    let corners: Vec<Vec<(i32, Expr)>> = pairs
        .iter()
        .map(|&(i, j)| {
            let (c, d) = (&lv[i].lo, &lv[i].hi);
            let (a, b) = (&lv[j].lo, &lv[j].hi);
            vec![
                (1, simplify(&sub(d.clone(), a.clone()))),
                (-1, simplify(&sub(d.clone(), b.clone()))),
                (-1, simplify(&sub(c.clone(), a.clone()))),
                (1, simplify(&sub(c.clone(), b.clone()))),
            ]
        })
        .collect();
    let mut terms = vec![];
    let m = pairs.len();
    let total = 4usize.pow(m as u32);
    'corner: for code in 0..total {
        let mut sign = 1;
        let mut val = big.clone();
        let mut c = code;
        for (k, cs) in corners.iter().enumerate() {
            let (sg, v) = &cs[c % 4];
            c /= 4;
            if v.is_zero() {
                continue 'corner;
            }
            sign *= sg;
            let v = match assume::sign(v) {
                Some(1) => v.clone(),
                Some(-1) => simplify(&neg(v.clone())),
                _ => {
                    let nv = crate::numeric::value(v);
                    if nv.is_finite() && nv < 0.0 {
                        simplify(&neg(v.clone()))
                    } else if nv.is_finite() {
                        v.clone()
                    } else {
                        func(Func::Abs, v.clone())
                    }
                }
            };
            val = subst(&val, &diff_name(k), &v);
        }
        terms.push(if sign > 0 { val } else { neg(val) });
    }
    let r = simplify(&add(terms));
    if r.symbols()
        .iter()
        .any(|s| s.starts_with('\u{1d460}') || s.starts_with('\u{1d461}'))
    {
        return None;
    }
    Some(r)
}

trait FloatFree {
    fn is_float_free(&self) -> bool;
}

impl FloatFree for Expr {
    /// no decimal: a quadrature fallback came back instead of a closed form
    fn is_float_free(&self) -> bool {
        !crate::calc::has_decimal(self)
    }
}

/// a sum of products of powers and single functions, logs written as asinh
fn tidy(e: &Expr) -> Expr {
    simplify(&crate::calc::expand(&crate::introot::log_to_asinh(e)))
}

// ---------- numbers for nested integrals with no closed form ----------

const XK: [f64; 8] = [
    0.991455371120812639,
    0.949107912342758525,
    0.864864423359769073,
    0.741531185599394440,
    0.586087235467691130,
    0.405845151377397167,
    0.207784955007898468,
    0.0,
];
const WK: [f64; 8] = [
    0.022935322010529225,
    0.063092092629978553,
    0.104790010322250184,
    0.140653259715525919,
    0.169004726639267903,
    0.190350578064785410,
    0.204432940075298892,
    0.209482141084727828,
];
const WG: [f64; 4] = [
    0.129484966168869693,
    0.279705391489276668,
    0.381830050505118945,
    0.417959183673469388,
];

/// Gauss-Kronrod (7, 15) on [a, b]: (value, error estimate)
fn gk(f: &mut dyn FnMut(f64) -> R<f64>, a: f64, b: f64) -> R<(f64, f64)> {
    let (c, h) = ((a + b) / 2.0, (b - a) / 2.0);
    let fc = f(c)?;
    let (mut k, mut g) = (fc * WK[7], fc * WG[3]);
    for i in 0..7 {
        let dx = h * XK[i];
        let s = f(c - dx)? + f(c + dx)?;
        k += WK[i] * s;
        if i % 2 == 1 {
            g += WG[i / 2] * s;
        }
    }
    Ok((k * h, ((k - g) * h).abs()))
}

/// globally adaptive Gauss-Kronrod: split the interval with the largest error
/// estimate until the total is within tol (relative) or the pieces run out
fn adapt(f: &mut dyn FnMut(f64) -> R<f64>, a: f64, b: f64, tol: f64, pieces: usize) -> R<f64> {
    if a == b {
        return Ok(0.0);
    }
    let mut parts = vec![(a, b, gk(f, a, b)?)];
    loop {
        let total: f64 = parts.iter().map(|p| p.2 .0).sum();
        let err: f64 = parts.iter().map(|p| p.2 .1).sum();
        if !total.is_finite() {
            return Err("the integrand is not finite on the region".into());
        }
        if err <= tol * total.abs().max(1e-300) || err < 1e-15 || parts.len() >= pieces {
            if parts.len() >= pieces && err > 1e-5 * total.abs().max(1e-12) {
                return Err("the integral does not seem to converge".into());
            }
            return Ok(total);
        }
        let (i, _) = parts
            .iter()
            .enumerate()
            .max_by(|p, q| p.1 .2 .1.partial_cmp(&q.1 .2 .1).unwrap())
            .unwrap();
        let (lo, hi, _) = parts.swap_remove(i);
        let m = (lo + hi) / 2.0;
        parts.push((lo, m, gk(f, lo, m)?));
        parts.push((m, hi, gk(f, m, hi)?));
    }
}

struct NumNest {
    body: crate::numeric::Code,
    limits: Vec<(crate::numeric::Code, crate::numeric::Code)>,
}

impl NumNest {
    /// the integral over levels k.. with the outer variables at vals
    fn level(&self, k: usize, vals: &mut Vec<f64>) -> R<f64> {
        let lo = crate::numeric::run(&self.limits[k].0, vals);
        let hi = crate::numeric::run(&self.limits[k].1, vals);
        if !lo.is_finite() || !hi.is_finite() {
            return Err("the limits must be finite numbers".into());
        }
        let last = k + 1 == self.limits.len();
        // looser inside, so that the outer level sees a smooth enough function
        let (tol, pieces) = if last { (1e-11, 400) } else { (1e-9, 200) };
        let mut f = |v: f64| -> R<f64> {
            vals.push(v);
            let r = if last {
                Ok(crate::numeric::run(&self.body, vals))
            } else {
                self.level(k + 1, vals)
            };
            vals.pop();
            r
        };
        adapt(&mut f, lo, hi, tol, pieces)
    }
}

/// a box integral of g(x - u, ...) as an integral over the differences s, weighted by
/// the length of the segment of x - u = s inside [C, D] x [A, B]:
/// K(s) = max(0, min(D, B + s) - max(C, A + s)), with breaks where K bends and at s = 0
struct PairNest {
    body: crate::numeric::Code,
    /// (A, B, C, D) for each difference
    boxes: Vec<[f64; 4]>,
}

impl PairNest {
    fn level(&self, k: usize, vals: &mut Vec<f64>) -> R<f64> {
        let [a, b, c, d] = self.boxes[k];
        let (lo, hi) = (c - b, d - a);
        let mut cuts = vec![lo, hi];
        for t in [c - a, d - b, 0.0] {
            if t > lo && t < hi {
                cuts.push(t);
            }
        }
        cuts.sort_by(|p, q| p.partial_cmp(q).unwrap());
        cuts.dedup();
        let last = k + 1 == self.boxes.len();
        let (tol, pieces) = if last { (1e-12, 300) } else { (1e-10, 200) };
        let mut total = 0.0;
        for w in cuts.windows(2) {
            let mut f = |s: f64| -> R<f64> {
                let weight = (d.min(b + s) - c.max(a + s)).max(0.0);
                if weight == 0.0 {
                    return Ok(0.0);
                }
                vals.push(s);
                let r = if last {
                    Ok(crate::numeric::run(&self.body, vals))
                } else {
                    self.level(k + 1, vals)
                };
                vals.pop();
                Ok(weight * r?)
            };
            total += adapt(&mut f, w[0], w[1], tol, pieces)?;
        }
        Ok(total)
    }
}

impl Session {
    /// integrate(integrate(f, y, c(x), d(x)), x, a, b) with numbers for the limits
    /// and no closed form: nested adaptive Gauss-Kronrod quadrature
    pub(crate) fn integrate_numeric_nest(&mut self, args: &[Node]) -> Option<R<Expr>> {
        let mut levels = vec![];
        let mut node = args;
        let body;
        loop {
            let [f, x, a, b] = node else { return None };
            let Node::Ident(x) = x else { return None };
            levels.push((x.clone(), a.clone(), b.clone()));
            match f {
                Node::Call(n, inner) if (n == "integrate" || n == "int") && inner.len() == 4 => {
                    node = inner
                }
                other => {
                    body = other.clone();
                    break;
                }
            }
        }
        if levels.len() < 2 || levels.len() > 6 {
            return None;
        }
        let vars: Vec<String> = levels.iter().map(|l| l.0.clone()).collect();
        if vars.iter().enumerate().any(|(i, v)| vars[..i].contains(v)) {
            return None;
        }
        let mut limits = vec![];
        for (k, (_, a, b)) in levels.iter().enumerate() {
            let outer: Vec<&str> = vars[..k].iter().map(|s| s.as_str()).collect();
            let hidden: Vec<String> = vars[..k].to_vec();
            let lo = self.eval_hidden(a, &hidden).ok()?;
            let hi = self.eval_hidden(b, &hidden).ok()?;
            for e in [&lo, &hi] {
                if crate::numeric::free(e, &outer).iter().any(|_| true) {
                    return None;
                }
            }
            limits.push((
                crate::numeric::compile(&lo, &outer),
                crate::numeric::compile(&hi, &outer),
            ));
        }
        let f = self.eval_hidden(&body, &vars).ok()?;
        let names: Vec<&str> = vars.iter().map(|s| s.as_str()).collect();
        if !crate::numeric::free(&f, &names).is_empty() || matches!(f, Expr::Matrix(_)) {
            return None;
        }
        // constant limits and an integrand in differences x - u: half as many levels,
        // and the singular point s = 0 of a 1/r kernel falls on a break, not a node
        let consts: Option<Vec<Level>> = levels
            .iter()
            .map(|(v, a, b)| {
                let lo = self.eval(a).ok()?;
                let hi = self.eval(b).ok()?;
                (lo.symbols().is_empty() && hi.symbols().is_empty()).then(|| Level { var: v.clone(), lo, hi })
            })
            .collect();
        if let Some(lv) = consts.filter(|l| l.len() % 2 == 0) {
            if let Some((g, pairs)) = pair_up(&f, &lv) {
                let dn: Vec<String> = (0..pairs.len()).map(diff_name).collect();
                let dnr: Vec<&str> = dn.iter().map(|s| s.as_str()).collect();
                if crate::numeric::free(&g, &dnr).is_empty() {
                    let val = |e: &Expr| crate::numeric::value(e);
                    let boxes = pairs
                        .iter()
                        .map(|&(i, j)| [val(&lv[j].lo), val(&lv[j].hi), val(&lv[i].lo), val(&lv[i].hi)])
                        .collect::<Vec<_>>();
                    if boxes.iter().all(|b| b.iter().all(|v| v.is_finite()) && b[0] <= b[1] && b[2] <= b[3]) {
                        let nest = PairNest { body: crate::numeric::compile(&g, &dnr), boxes };
                        let mut vals = vec![];
                        if let Ok(v) = nest.level(0, &mut vals) {
                            return Some(Ok(Expr::float(v)));
                        }
                    }
                }
            }
        }
        let nest = NumNest {
            body: crate::numeric::compile(&f, &names),
            limits,
        };
        let mut vals = vec![];
        Some(
            nest.level(0, &mut vals)
                .map(Expr::float)
                .map_err(|e| format!("integrate: {}", e)),
        )
    }
}
