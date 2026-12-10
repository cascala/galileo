//! taylor(f, x, inf, n): the expansion of f for large x, in powers of 1/x up
//! to 1/x^n.
//!
//! Work is done in t = 1/x with truncated power series (coefficients of
//! t^0 .. t^n). A function is split as
//!     f ≈ L·log(x) + P(x) + s1/x + s2/x^2 + ...
//! (L and P polynomials in x, P holding constants too). For products, powers
//! and gamma functions that split is made for log f, and the result is
//!     exp(P)·x^L·(1 + c1/x + c2/x^2 + ...),
//! which gives Stirling's series for gamma(x). log gamma, digamma and
//! polygamma have their classical Bernoulli-number series; anything else is
//! expanded as a Laurent series of f(1/t) at t = 0.

use crate::build::{add, add2, div, exp, mul, mul2, neg, pow, rat, sub};
use crate::calc::{expand, simplify, subst};
use crate::expr::{Const, Expr, Func};
use crate::num::Number;

type R<T> = Result<T, String>;
/// coefficients of t^0 .. t^n
type S = Vec<Expr>;

const T: &str = "t__asy";

fn zero(n: usize) -> S {
    vec![Expr::zero(); n + 1]
}

fn s_add(a: &S, b: &S) -> S {
    a.iter()
        .zip(b)
        .map(|(x, y)| simplify(&add2(x.clone(), y.clone())))
        .collect()
}

fn s_scale(a: &S, c: &Expr) -> S {
    a.iter()
        .map(|x| simplify(&mul2(c.clone(), x.clone())))
        .collect()
}

fn s_mul(a: &S, b: &S) -> S {
    let n = a.len() - 1;
    let mut out = zero(n);
    for i in 0..=n {
        if a[i].is_zero() {
            continue;
        }
        for j in 0..=n - i {
            if !b[j].is_zero() {
                out[i + j] = add2(out[i + j].clone(), mul2(a[i].clone(), b[j].clone()));
            }
        }
    }
    out.iter().map(simplify).collect()
}

/// exp(s) for s with no constant term
fn s_exp(s: &S) -> S {
    let n = s.len() - 1;
    let mut out = zero(n);
    out[0] = Expr::one();
    let mut p = out.clone();
    for k in 1..=n {
        p = s_scale(&s_mul(&p, s), &rat(1, k as i128));
        out = s_add(&out, &p);
    }
    out
}

/// log(1 + s) for s with no constant term
fn s_log1p(s: &S) -> S {
    let n = s.len() - 1;
    let mut out = zero(n);
    let mut p = s.clone();
    for k in 1..=n {
        let sign = if k % 2 == 1 { 1 } else { -1 };
        out = s_add(&out, &s_scale(&p, &rat(sign, k as i128)));
        p = s_mul(&p, s);
    }
    out
}

/// f ≈ logx·log(x) + rest + Σ ser[j] t^j, ser[0] = 0
#[derive(Clone)]
struct Asy {
    logx: Expr,
    rest: Expr,
    ser: S,
}

impl Asy {
    fn konst(c: Expr, n: usize) -> Asy {
        Asy {
            logx: Expr::zero(),
            rest: c,
            ser: zero(n),
        }
    }
    fn plus(self, o: Asy) -> Asy {
        Asy {
            logx: add2(self.logx, o.logx),
            rest: add2(self.rest, o.rest),
            ser: s_add(&self.ser, &o.ser),
        }
    }
    fn times(self, c: &Expr) -> Asy {
        Asy {
            logx: mul2(c.clone(), self.logx),
            rest: mul2(c.clone(), self.rest),
            ser: s_scale(&self.ser, c),
        }
    }
}

/// u = a·x + b with a a positive number and b free of x
fn linear(u: &Expr, x: &str) -> Option<(Expr, Expr)> {
    let c = crate::cas::poly_coeffs(&expand(u), x)?;
    if c.len() != 2 {
        return None;
    }
    let a = simplify(&c[1]);
    a.num().filter(|v| v.to_f64() > 0.0)?;
    Some((a, simplify(&c[0])))
}

fn xs(x: &str) -> Expr {
    Expr::sym(x)
}

/// log(1 + c·t) = Σ (-1)^(j+1) c^j t^j / j, j = 1 .. m
fn log1p_lin(c: &Expr, m: usize) -> S {
    let mut out = zero(m);
    for (j, o) in out.iter_mut().enumerate().skip(1) {
        let sign = if j % 2 == 1 { 1 } else { -1 };
        *o = simplify(&mul2(
            rat(sign, j as i128),
            pow(c.clone(), Expr::int(j as i128)),
        ));
    }
    out
}

/// 1/u = (t/a)·Σ (-(b/a)·t)^j
fn inv_u(a: &Expr, b: &Expr, n: usize) -> S {
    let c = simplify(&div(b.clone(), a.clone()));
    let mut out = zero(n);
    for (j, o) in out.iter_mut().enumerate().skip(1) {
        *o = simplify(&div(
            pow(neg(c.clone()), Expr::int(j as i128 - 1)),
            a.clone(),
        ));
    }
    out
}

fn s_pow(s: &S, k: usize) -> S {
    let mut p = zero(s.len() - 1);
    p[0] = Expr::one();
    for _ in 0..k {
        p = s_mul(&p, s);
    }
    p
}

fn bern(m: usize) -> Vec<Expr> {
    crate::special::bernoulli(m)
        .into_iter()
        .map(Expr::Num)
        .collect()
}

/// log u split as log(a) + log(x) + log(1 + (b/a)·t)
fn log_lin(a: &Expr, b: &Expr, n: usize) -> Asy {
    let c = simplify(&div(b.clone(), a.clone()));
    Asy {
        logx: Expr::one(),
        rest: if a.is_one() {
            Expr::zero()
        } else {
            log(a.clone())
        },
        ser: log1p_lin(&c, n),
    }
}

fn log(e: Expr) -> Expr {
    crate::build::func(Func::Log, e)
}

/// log gamma(a·x + b): (u - 1/2) log u - u + log(2π)/2 + Σ B_2k / (2k (2k - 1) u^(2k - 1))
fn loggamma(a: &Expr, b: &Expr, x: &str, n: usize) -> Asy {
    let c = simplify(&div(b.clone(), a.clone()));
    let half = rat(1, 2);
    let lead = add(vec![mul2(a.clone(), xs(x)), b.clone(), neg(half.clone())]);
    // (a x + b - 1/2)(log a + log x) - a x - b + log(2π)/2, and b comes back from (a/t)·log(1 + c t)
    let mut rest = vec![
        neg(mul2(a.clone(), xs(x))),
        mul2(
            half.clone(),
            log(mul2(Expr::int(2), Expr::Const(Const::Pi))),
        ),
    ];
    if !a.is_one() {
        rest.push(mul2(lead.clone(), log(a.clone())));
    }
    let l = log1p_lin(&c, n + 1);
    let mut ser = zero(n);
    for j in 1..=n {
        // (a/t)·log(1 + c t) at t^j, and (b - 1/2)·log(1 + c t) at t^j
        ser[j] = simplify(&add2(
            mul2(a.clone(), l[j + 1].clone()),
            mul2(sub(b.clone(), half.clone()), l[j].clone()),
        ));
    }
    let w = inv_u(a, b, n);
    let bn = bern(n + 1);
    let mut k = 1;
    while 2 * k - 1 <= n {
        let coef = div(bn[2 * k].clone(), Expr::int((2 * k * (2 * k - 1)) as i128));
        ser = s_add(&ser, &s_scale(&s_pow(&w, 2 * k - 1), &coef));
        k += 1;
    }
    Asy {
        logx: lead,
        rest: add(rest),
        ser,
    }
}

/// digamma(a·x + b) = log u - 1/(2u) - Σ B_2k / (2k u^(2k))
fn digamma(a: &Expr, b: &Expr, n: usize) -> Asy {
    let mut r = log_lin(a, b, n);
    let w = inv_u(a, b, n);
    r.ser = s_add(&r.ser, &s_scale(&w, &rat(-1, 2)));
    let bn = bern(n + 1);
    let mut k = 1;
    while 2 * k <= n {
        let coef = neg(div(bn[2 * k].clone(), Expr::int(2 * k as i128)));
        r.ser = s_add(&r.ser, &s_scale(&s_pow(&w, 2 * k), &coef));
        k += 1;
    }
    r
}

/// polygamma(m, a·x + b) = (-1)^(m+1) [ (m-1)!/u^m + m!/(2 u^(m+1)) + Σ B_2k (2k+m-1)!/((2k)! u^(2k+m)) ], m ≥ 1
fn polygamma(m: usize, a: &Expr, b: &Expr, n: usize) -> Asy {
    let w = inv_u(a, b, n);
    let f = |k: usize| -> Expr {
        Expr::Num((1..=k).fold(Number::one(), |p, j| p.mul(&Number::int(j as i128))))
    };
    let mut ser = s_scale(&s_pow(&w, m), &f(m - 1));
    ser = s_add(&ser, &s_scale(&s_pow(&w, m + 1), &div(f(m), Expr::int(2))));
    let bn = bern(n + 1);
    let mut k = 1;
    while 2 * k + m <= n {
        let coef = div(mul2(bn[2 * k].clone(), f(2 * k + m - 1)), f(2 * k));
        ser = s_add(&ser, &s_scale(&s_pow(&w, 2 * k + m), &coef));
        k += 1;
    }
    let sign = if m % 2 == 1 {
        Expr::one()
    } else {
        Expr::int(-1)
    };
    Asy {
        logx: Expr::zero(),
        rest: Expr::zero(),
        ser: s_scale(&ser, &sign),
    }
}

/// the Laurent series of e(1/t) at t = 0: x^k terms and constants in rest, 1/x^j in ser
fn generic(e: &Expr, x: &str, n: usize) -> Option<Asy> {
    let et = subst(e, x, &div(Expr::one(), Expr::sym(T)));
    let l = crate::laurent::laurent(&et, T, &Expr::zero(), n as i64, n as i64).ok()?;
    if matches!(l.kind, crate::laurent::Kind::Essential) {
        return None;
    }
    let mut r = Asy::konst(Expr::zero(), n);
    let mut rest = vec![];
    for (k, c) in l.terms {
        if k <= 0 {
            rest.push(mul2(c, pow(xs(x), Expr::int(-k as i128))));
        } else if (k as usize) <= n {
            r.ser[k as usize] = c;
        }
    }
    r.rest = add(rest);
    Some(r)
}

/// leading term c·t^v of e(1/t) and the rest as 1 + Σ r_j t^j
fn generic_factor(e: &Expr, x: &str, n: usize) -> Option<Asy> {
    let et = subst(e, x, &div(Expr::one(), Expr::sym(T)));
    let first = crate::laurent::laurent(&et, T, &Expr::zero(), 60, 0).ok()?;
    if matches!(first.kind, crate::laurent::Kind::Essential) {
        return None;
    }
    let (v, c) = first.terms.first()?.clone();
    let l = crate::laurent::laurent(&et, T, &Expr::zero(), v + n as i64, 0).ok()?;
    let mut r = zero(n);
    for (k, ck) in l.terms {
        let j = k - v;
        if j >= 1 && (j as usize) <= n {
            r[j as usize] = simplify(&div(ck, c.clone()));
        }
    }
    Some(Asy {
        logx: Expr::int(-v as i128),
        rest: log(c),
        ser: s_log1p(&r),
    })
}

fn free(e: &Expr, x: &str) -> bool {
    !e.contains_sym(x)
}

/// the expansion of f itself
fn additive(e: &Expr, x: &str, n: usize) -> Option<Asy> {
    if free(e, x) {
        return Some(Asy::konst(e.clone(), n));
    }
    match e {
        Expr::Add(v) => {
            let mut r = Asy::konst(Expr::zero(), n);
            for t in v {
                r = r.plus(additive(t, x, n)?);
            }
            Some(r)
        }
        Expr::Mul(v) if v.iter().any(|f| free(f, x)) => {
            let (c, g): (Vec<Expr>, Vec<Expr>) = v.iter().cloned().partition(|f| free(f, x));
            Some(additive(&mul(g), x, n)?.times(&mul(c)))
        }
        Expr::Func(Func::Log, u) => mlog(u, x, n),
        Expr::Apply(f, a) => match (f.as_str(), a.as_slice()) {
            ("digamma", [u]) => {
                let (a, b) = linear(u, x)?;
                Some(digamma(&a, &b, n))
            }
            // harmonic(u) = digamma(u + 1) + eulergamma
            ("harmonic", [u]) => {
                let (a, b) = linear(u, x)?;
                let mut r = digamma(&a, &add2(b, Expr::one()), n);
                r.rest = add2(r.rest, Expr::Const(Const::EulerGamma));
                Some(r)
            }
            ("polygamma", [m, u]) if free(m, x) => {
                let m = m.num()?.as_int().filter(|m| (1..=40).contains(m))? as usize;
                let (a, b) = linear(u, x)?;
                Some(polygamma(m, &a, &b, n))
            }
            ("lgamma" | "loggamma", [u]) => {
                let (a, b) = linear(u, x)?;
                Some(loggamma(&a, &b, x, n))
            }
            _ => generic(e, x, n),
        },
        _ => generic(e, x, n),
    }
}

/// the expansion of log f
fn mlog(e: &Expr, x: &str, n: usize) -> Option<Asy> {
    if free(e, x) {
        return Some(Asy::konst(log(e.clone()), n));
    }
    match e {
        Expr::Sym(s) if s == x => Some(Asy {
            logx: Expr::one(),
            rest: Expr::zero(),
            ser: zero(n),
        }),
        Expr::Mul(v) => {
            let mut r = Asy::konst(Expr::zero(), n);
            for f in v {
                r = r.plus(mlog(f, x, n)?);
            }
            Some(r)
        }
        Expr::Pow(b, p) if **b == Expr::Const(Const::E) => additive(p, x, n),
        Expr::Pow(b, p) if free(p, x) => Some(mlog(b, x, n)?.times(p)),
        Expr::Pow(b, p) if **b == xs(x) => Some(Asy {
            logx: (**p).clone(),
            rest: Expr::zero(),
            ser: zero(n),
        }),
        Expr::Apply(f, a) => match (f.as_str(), a.as_slice()) {
            ("gamma", [u]) => {
                let (a, b) = linear(u, x)?;
                Some(loggamma(&a, &b, x, n))
            }
            ("factorial", [u]) => {
                let (a, b) = linear(u, x)?;
                Some(loggamma(&a, &add2(b, Expr::one()), x, n))
            }
            _ => generic_factor(e, x, n),
        },
        _ => generic_factor(e, x, n),
    }
}

/// does e hold a function that needs the log-domain path?
fn special(e: &Expr) -> bool {
    match e {
        Expr::Apply(f, a) => {
            matches!(
                f.as_str(),
                "gamma"
                    | "factorial"
                    | "digamma"
                    | "polygamma"
                    | "harmonic"
                    | "lgamma"
                    | "loggamma"
            ) || a.iter().any(special)
        }
        Expr::Func(Func::Log, _) => true,
        // exp(...), and powers like x^x
        Expr::Pow(b, p) => **b == Expr::Const(Const::E) || p.num().is_none() || special(b),
        _ => {
            let mut found = false;
            e.map_children(&mut |c| {
                found |= special(c);
                c.clone()
            });
            found
        }
    }
}

/// q(x)·log(k) with k free of x
fn coeff_log_var(t: &Expr, x: &str) -> Option<(Expr, Expr)> {
    let Expr::Mul(v) = t else {
        return None;
    };
    let logs: Vec<usize> = (0..v.len())
        .filter(|&j| matches!(&v[j], Expr::Func(Func::Log, k) if free(k, x)))
        .collect();
    let [j] = logs.as_slice() else {
        return None;
    };
    let Expr::Func(Func::Log, k) = &v[*j] else {
        return None;
    };
    let q: Vec<Expr> = v
        .iter()
        .enumerate()
        .filter(|(m, _)| m != j)
        .map(|(_, e)| e.clone())
        .collect();
    Some((mul(q), (**k).clone()))
}

/// q·log(k) with q a number
fn coeff_log(t: &Expr) -> Option<(Expr, Expr)> {
    match t {
        Expr::Func(Func::Log, k) => Some((Expr::one(), (**k).clone())),
        Expr::Mul(v) if v.len() == 2 => match (&v[0], &v[1]) {
            (q, Expr::Func(Func::Log, k)) if q.num().is_some() => Some((q.clone(), (**k).clone())),
            _ => None,
        },
        _ => None,
    }
}

/// the series part Σ c_j / x^j, j = from .. n
fn ser_terms(s: &S, x: &str, from: usize) -> Vec<Expr> {
    (from..s.len())
        .filter(|&j| !s[j].is_zero())
        .map(|j| {
            if j == 0 {
                s[0].clone()
            } else {
                div(s[j].clone(), pow(xs(x), Expr::int(j as i128)))
            }
        })
        .collect()
}

/// exp(rest)·x^logx·exp(ser), with the constants of rest as powers (exp(log(2π)/2) = sqrt(2π))
fn exponentiate(l: Asy, x: &str) -> Expr {
    let rest = simplify(&expand(&l.rest));
    let terms = match rest {
        Expr::Add(v) => v,
        z if z.is_zero() => vec![],
        other => vec![other],
    };
    let (konst, var): (Vec<Expr>, Vec<Expr>) = terms.into_iter().partition(|t| free(t, x));
    let mut factors = vec![];
    // constant terms q·log(k) are k^q
    let mut other = vec![];
    for t in konst {
        match coeff_log(&t) {
            Some((q, k)) => factors.push(pow(k, q)),
            None => other.push(t),
        }
    }
    if !other.is_empty() {
        factors.push(exp(add(other)));
    }
    let lx = simplify(&l.logx);
    if !lx.is_zero() {
        factors.push(pow(xs(x), lx));
    }
    // q(x)·log(k) with k a constant is k^q(x): 2·n·log(2) gives 2^(2·n)
    let mut var_exp = vec![];
    for t in var {
        match coeff_log_var(&t, x) {
            Some((q, k)) => factors.push(pow(k, q)),
            None => var_exp.push(t),
        }
    }
    if !var_exp.is_empty() {
        factors.push(exp(add(var_exp)));
    }
    let s = s_exp(&l.ser);
    let series = ser_terms(&s, x, 0);
    let prefactor = simplify(&mul(factors));
    if series.len() == 1 {
        return mul2(prefactor, series[0].clone());
    }
    let series = Expr::Add(series);
    // the prefactor's factors, then the series in parentheses
    match prefactor {
        p if p.is_one() => series,
        Expr::Mul(mut v) => {
            v.push(series);
            Expr::Mul(v)
        }
        p => Expr::Mul(vec![p, series]),
    }
}

fn additive_expr(l: Asy, x: &str) -> Expr {
    let mut terms = vec![];
    let lx = simplify(&l.logx);
    if !lx.is_zero() {
        terms.push(mul2(lx, log(xs(x))));
    }
    match simplify(&l.rest) {
        Expr::Add(v) => terms.extend(v),
        r if r.is_zero() => {}
        r => terms.push(r),
    }
    terms.extend(ser_terms(&l.ser, x, 1));
    match terms.len() {
        0 => Expr::zero(),
        1 => terms.pop().unwrap(),
        _ => Expr::Add(terms),
    }
}

/// taylor(f, x, inf, n)
pub fn at_inf(f: &Expr, x: &str, n: usize) -> R<Expr> {
    let none = || {
        format!(
            "taylor: no expansion of {} for large {} found (gamma, factorial, binomial, digamma, polygamma, harmonic, log, exp of a polynomial, powers and rational functions work)",
            crate::print::show(f),
            x
        )
    };
    let f = crate::rewrite::rewrite(f, crate::rewrite::Target::Gamma);
    if !special(&f) {
        return generic(&f, x, n)
            .map(|l| additive_expr(l, x))
            .ok_or_else(none);
    }
    let multiplicative = match &f {
        Expr::Mul(_) | Expr::Pow(..) => true,
        Expr::Apply(g, _) => matches!(g.as_str(), "gamma" | "factorial"),
        _ => false,
    };
    if multiplicative {
        if let Some(l) = mlog(&f, x, n) {
            return Ok(exponentiate(l, x));
        }
    }
    additive(&f, x, n)
        .map(|l| additive_expr(l, x))
        .ok_or_else(none)
}
