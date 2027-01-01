//! Symbolic calculus and algebra beyond the basics: polynomials and their
//! roots, solving equations, limits, Taylor series and integration.
//!
//! Every symbolic antiderivative is checked numerically (its derivative must
//! match the integrand at sample points) before it is returned, so a gap in
//! the rules gives "can't integrate" rather than a wrong answer.

use crate::build::*;
use crate::calc::{self, deriv, expand, simplify, subst};
use crate::expr::{Const, Expr, Func};
use crate::num::Number;
use crate::numeric;
use crate::radicals;
use Expr::*;

pub type R<T> = Result<T, String>;

fn is_x(e: &Expr, x: &str) -> bool {
    matches!(e, Sym(s) if s == x)
}

fn int(n: i128) -> Expr {
    Expr::int(n)
}

fn tidy(e: &Expr) -> Expr {
    let t = crate::ratfun::tidy(e);
    let s = simplify(e);
    if s.size() < t.size() { s } else { t }
}

/// numerically zero: exactly 0 after simplification
pub fn is_zero(e: &Expr) -> bool {
    if e.is_zero() {
        return true;
    }
    let s = simplify(e);
    if s.is_zero() {
        return true;
    }
    if s.symbols().is_empty() {
        let v = numeric::value(&s);
        return v.is_finite() && v.abs() < 1e-12;
    }
    false
}

// ---------- polynomials ----------

/// a coefficient of a polynomial that is zero: a number counts as zero only when it is
/// tiny next to the other coefficients, so Kw = 1e-14 in h^2 - 1e-8 h - 1e-14 stays
fn coeff_zero(e: &Expr, all: &[Expr]) -> bool {
    if e.is_zero() {
        return true;
    }
    let s = simplify(e);
    if s.is_zero() {
        return true;
    }
    if !s.symbols().is_empty() {
        return is_zero(&s);
    }
    let v = numeric::value(&s);
    if !v.is_finite() {
        return false;
    }
    let scale = all
        .iter()
        .map(|c| simplify(c))
        .filter(|c| c.symbols().is_empty())
        .map(|c| numeric::value(&c).abs())
        .filter(|a| a.is_finite())
        .fold(0.0_f64, f64::max);
    if let Num(n) = &s {
        // an exact number (1e-14 as written) is never rounding noise; a float is noise
        // only at the level of rounding errors next to the largest coefficient
        return !n.is_exact() && v.abs() <= 1e-15 * scale;
    }
    v.abs() < 1e-12 * scale.max(1.0)
}

/// (degree, coefficient) of a term that is c * x^k with c free of x
fn monomial(t: &Expr, x: &str) -> Option<(usize, Expr)> {
    if !t.contains_sym(x) {
        return Some((0, t.clone()));
    }
    let factors = match t {
        Mul(f) => f.clone(),
        o => vec![o.clone()],
    };
    let mut k = 0usize;
    let mut rest = vec![];
    for f in factors {
        match &f {
            _ if is_x(&f, x) => k += 1,
            Pow(b, p) if is_x(b, x) => {
                let n = p.num()?;
                if !n.is_exact() || !n.is_integer() || n.is_negative() {
                    return None;
                }
                k += n.as_int()? as usize;
            }
            _ if !f.contains_sym(x) => rest.push(f),
            _ => return None,
        }
    }
    Some((k, mul(rest)))
}

/// The highest degree `poly_coeffs` converts. Its result is a dense list (one entry per
/// power) and most of its callers do dense arithmetic on it, so it stops here; `degree`
/// and `coeff` use `poly_terms`, which has no such limit.
pub const POLY_MAX_DEG: usize = 200;

/// Coefficients c0, c1, ..., cn of e as a polynomial in x, or None (also None above
/// degree `POLY_MAX_DEG`: `not_poly` words the error for either case)
pub fn poly_coeffs(e: &Expr, x: &str) -> Option<Vec<Expr>> {
    poly_coeffs_upto(e, x, POLY_MAX_DEG)
}

/// Why an expression has no terms by power of x
#[derive(Debug, Clone, PartialEq)]
pub enum NoPoly {
    /// it is not a polynomial in x
    Not,
    /// it is one, but multiplying it out takes more terms than the limit
    TooLong,
}

/// The most terms a product or power may have while `poly_terms` multiplies it out
const SPARSE_MAX_TERMS: usize = 1 << 20;
/// The most coefficient products one multiplication in `poly_terms` may take
const SPARSE_MAX_WORK: usize = 1 << 24;

type Sparse = std::collections::BTreeMap<usize, Vec<Expr>>;

fn sparse_push(m: &mut Sparse, k: usize, c: Expr) {
    if !c.is_zero() {
        m.entry(k).or_default().push(c);
    }
}

fn sparse_mul(a: &Sparse, b: &Sparse) -> Result<Sparse, NoPoly> {
    if a.len().saturating_mul(b.len()) > SPARSE_MAX_WORK {
        return Err(NoPoly::TooLong);
    }
    let flat = |m: &Sparse| -> Vec<(usize, Expr)> {
        m.iter().map(|(k, c)| (*k, add(c.clone()))).collect()
    };
    let (a, b) = (flat(a), flat(b));
    let mut out = Sparse::new();
    for (i, p) in &a {
        for (j, q) in &b {
            let k = i.checked_add(*j).ok_or(NoPoly::TooLong)?;
            let c = match (p, q) {
                (Num(u), Num(v)) => Num(u.mul(v)),
                _ => expand(&mul2(p.clone(), q.clone())),
            };
            sparse_push(&mut out, k, c);
        }
        if out.len() > SPARSE_MAX_TERMS {
            return Err(NoPoly::TooLong);
        }
    }
    // keep one entry per power, so the next product stays small
    Ok(out
        .into_iter()
        .map(|(k, c)| (k, vec![add(c)]))
        .filter(|(_, c)| !c[0].is_zero())
        .collect())
}

/// The terms of one expression that `expand` left as a product or a power, such as
/// (x + 1)^65, which it multiplies out only up to the 64th power
fn sparse_terms(e: &Expr, x: &str) -> Result<Sparse, NoPoly> {
    if let Some((k, c)) = monomial(e, x) {
        return Ok(Sparse::from([(k, vec![c])]));
    }
    match e {
        Add(t) => {
            let mut out = Sparse::new();
            for u in t {
                for (k, c) in sparse_terms(u, x)? {
                    out.entry(k).or_default().extend(c);
                }
            }
            Ok(out)
        }
        Mul(f) => {
            let mut acc = Sparse::from([(0, vec![Expr::one()])]);
            for u in f {
                acc = sparse_mul(&acc, &sparse_terms(u, x)?)?;
            }
            Ok(acc)
        }
        Pow(b, p) => {
            let n = p
                .num()
                .filter(|n| n.is_exact() && n.is_integer() && !n.is_negative())
                .and_then(|n| n.as_int())
                .and_then(|n| usize::try_from(n).ok())
                .ok_or(NoPoly::Not)?;
            let base = sparse_terms(b, x)?;
            let top = base.keys().next_back().copied().unwrap_or(0);
            if top.checked_mul(n).is_none_or(|d| d > SPARSE_MAX_TERMS) {
                return Err(NoPoly::TooLong);
            }
            // square and multiply
            let mut acc = Sparse::from([(0, vec![Expr::one()])]);
            for bit in (0..usize::BITS - n.leading_zeros()).rev() {
                acc = sparse_mul(&acc, &acc)?;
                if n >> bit & 1 == 1 {
                    acc = sparse_mul(&acc, &base)?;
                }
            }
            Ok(acc)
        }
        _ => Err(NoPoly::Not),
    }
}

/// The terms of `e` as a polynomial in `x`: (power, coefficient) for each power that
/// occurs, lowest first, with the powers whose coefficient is zero left out (so the last
/// entry is the leading term, and the zero polynomial has no entries). Unlike
/// `poly_coeffs` this takes any degree: the work and the memory grow with the number of
/// terms, not with the highest power, so x^200000 + x + 1 is three entries.
pub fn poly_terms(e: &Expr, x: &str) -> Result<Vec<(usize, Expr)>, NoPoly> {
    let ex = calc::expand(e);
    let terms = match ex {
        Add(t) => t,
        o => vec![o],
    };
    let mut m = Sparse::new();
    for t in terms {
        match monomial(&t, x) {
            Some((k, rest)) => m.entry(k).or_default().push(rest),
            None => {
                for (k, c) in sparse_terms(&t, x)? {
                    m.entry(k).or_default().extend(c);
                }
            }
        }
    }
    let mut out: Vec<(usize, Expr)> = m.into_iter().map(|(k, c)| (k, add(c))).collect();
    // the same test of a zero coefficient as poly_coeffs makes, from the top down; an
    // exact nonzero number (the usual leading coefficient) needs no look at the others
    let exact_nonzero = |c: &Expr| matches!(c, Num(n) if n.is_exact() && !n.is_zero());
    if out.iter().any(|(_, c)| !exact_nonzero(c)) {
        let all: Vec<Expr> = out.iter().map(|(_, c)| c.clone()).collect();
        let mut keep = vec![];
        let mut leading = true;
        for (k, c) in out.into_iter().rev() {
            let zero = if exact_nonzero(&c) {
                false
            } else if leading {
                coeff_zero(&c, &all)
            } else {
                c.is_zero()
            };
            if !zero {
                leading = false;
                keep.push((k, c));
            }
        }
        keep.reverse();
        out = keep;
    }
    Ok(out)
}

/// The degree of `e` in `x` (0 for a constant, and for 0), at any size
pub fn poly_degree(e: &Expr, x: &str) -> Result<usize, NoPoly> {
    Ok(poly_terms(e, x)?.last().map_or(0, |(k, _)| *k))
}

/// The coefficient of x^n in `e` (0 when that power does not occur), at any size
pub fn poly_coeff(e: &Expr, x: &str, n: usize) -> Result<Expr, NoPoly> {
    let t = poly_terms(e, x)?;
    Ok(match t.binary_search_by_key(&n, |(k, _)| *k) {
        Ok(i) => t[i].1.clone(),
        Err(_) => Expr::zero(),
    })
}

/// The error for an expression that a command could not take as a polynomial in `x`
/// (`poly_coeffs` gave None). It says which of the two it is: not a polynomial at all, or
/// a polynomial above the size the command works with. `shown` is how the variable reads
/// in the message when it stands for something else, as in coeff(p, cos(phi), 1).
pub fn not_poly(cmd: &str, e: &Expr, x: &str) -> String {
    not_poly_as(cmd, e, e, x, x)
}

/// `not_poly` for a polynomial in a subexpression: `e` with `x` for it is what is tested,
/// `orig` and `shown` are what the message prints
pub fn not_poly_as(cmd: &str, orig: &Expr, e: &Expr, x: &str, shown: &str) -> String {
    size_limit_as(cmd, orig, e, x, shown).unwrap_or_else(|| {
        format!(
            "{}: {} is not a polynomial in {}",
            cmd,
            crate::print::brief(orig),
            shown
        )
    })
}

/// The error when `e` is a polynomial in `x` that `poly_coeffs` refused for its size
/// (None when it is no polynomial, or one within the limit): for commands that word the
/// other case themselves
pub fn size_limit(cmd: &str, e: &Expr, x: &str) -> Option<String> {
    size_limit_as(cmd, e, e, x, x)
}

fn size_limit_as(cmd: &str, orig: &Expr, e: &Expr, x: &str, shown: &str) -> Option<String> {
    match poly_degree(e, x) {
        Ok(d) if d > POLY_MAX_DEG => Some(format!(
            "{}: size limit: {} has degree {} in {}, and this command takes polynomials of degree up to {}",
            cmd,
            crate::print::brief(orig),
            d,
            shown,
            POLY_MAX_DEG
        )),
        Err(NoPoly::TooLong) => Some(format!(
            "{}: size limit: {} has too many terms in {} to multiply out",
            cmd,
            crate::print::brief(orig),
            shown
        )),
        _ => None,
    }
}

/// The coefficients of `e` in `x`, lowest power first, for degree at most `max_deg`.
pub fn poly_coeffs_upto(e: &Expr, x: &str, max_deg: usize) -> Option<Vec<Expr>> {
    let ex = calc::expand(e);
    let terms = match &ex {
        Add(t) => t.clone(),
        o => vec![o.clone()],
    };
    let mut c: Vec<Vec<Expr>> = vec![];
    for t in terms {
        let (k, rest) = monomial(&t, x)?;
        if k > max_deg {
            return None;
        }
        if c.len() <= k {
            c.resize(k + 1, vec![]);
        }
        c[k].push(rest);
    }
    let mut out: Vec<Expr> = c.into_iter().map(add).collect();
    while out.len() > 1 && coeff_zero(out.last().unwrap(), &out) {
        out.pop();
    }
    if out.is_empty() {
        out.push(Expr::zero());
    }
    Some(out)
}

fn from_coeffs(c: &[Expr], x: &Expr) -> Expr {
    add(c
        .iter()
        .enumerate()
        .map(|(k, a)| mul2(a.clone(), pow(x.clone(), int(k as i128))))
        .collect())
}

type Poly = Vec<Number>;

fn exact_poly(c: &[Expr]) -> Option<Poly> {
    c.iter().map(|e| e.num().filter(|n| n.is_exact())).collect()
}

fn peval(p: &[Number], x: Number) -> Number {
    p.iter()
        .rev()
        .fold(Number::zero(), |acc, c| acc.mul(&x).add(c))
}

fn ptrim(mut p: Poly) -> Poly {
    while p.len() > 1 && p.last().unwrap().is_zero() {
        p.pop();
    }
    p
}

/// p / d with remainder (d nonzero, exact)
fn pdivmod(p: &[Number], d: &[Number]) -> (Poly, Poly) {
    let d = ptrim(d.to_vec());
    let mut r = ptrim(p.to_vec());
    if r.len() < d.len() {
        return (vec![Number::zero()], r);
    }
    let mut q = vec![Number::zero(); r.len() - d.len() + 1];
    let lead = d.last().unwrap().clone();
    while r.len() >= d.len() && !(r.len() == 1 && r[0].is_zero()) {
        let shift = r.len() - d.len();
        let c = r.last().unwrap().div(&lead).unwrap_or(Number::zero());
        q[shift] = c.clone();
        for (i, di) in d.iter().enumerate() {
            r[i + shift] = r[i + shift].sub(c.mul(di));
        }
        r.pop();
        r = ptrim(r);
        if r.len() < d.len() {
            break;
        }
    }
    (q, r)
}

fn divisors(n: i128) -> Vec<i128> {
    let n = n.abs();
    if n == 0 || n > 10_000_000_000 {
        return vec![1];
    }
    let mut v = vec![];
    let mut k = 1i128;
    while k * k <= n {
        if n % k == 0 {
            v.push(k);
            if k != n / k {
                v.push(n / k);
            }
        }
        k += 1;
        if k > 200_000 {
            break;
        }
    }
    v
}

fn gcd(a: i128, b: i128) -> i128 {
    let (mut a, mut b) = (a.abs(), b.abs());
    while b != 0 {
        let t = a % b;
        a = b;
        b = t;
    }
    a
}

/// Rational roots with multiplicities, and the cofactor left over
pub(crate) fn rational_roots(p: &[Number]) -> (Vec<(Number, usize)>, Poly) {
    let mut p = ptrim(p.to_vec());
    let mut roots: Vec<(Number, usize)> = vec![];
    // x = 0
    let mut m = 0;
    while p.len() > 1 && p[0].is_zero() {
        p.remove(0);
        m += 1;
    }
    if m > 0 {
        roots.push((Number::zero(), m));
    }
    if p.len() <= 1 {
        return (roots, p);
    }
    // scale to integers
    let mut l = 1i128;
    for c in &p {
        let d = c.denom().unwrap_or(1);
        l = l / gcd(l, d) * d;
        if l > 1_000_000_000_000 {
            return (roots, p);
        }
    }
    let ints: Vec<i128> = p
        .iter()
        .map(|c| c.mul(Number::int(l)).as_int().unwrap_or(0))
        .collect();
    let (a0, an) = (ints[0], *ints.last().unwrap());
    let mut cands: Vec<Number> = vec![];
    for q in divisors(an) {
        for pp in divisors(a0) {
            for s in [1, -1] {
                if let Some(r) = Number::rat(s * pp, q) {
                    if !cands.iter().any(|c| c.cmp_value(&r).is_eq()) {
                        cands.push(r);
                    }
                }
            }
        }
    }
    cands.sort_by(|a, b| a.abs().cmp_value(b.abs()).then(b.cmp_value(a)));
    for r in cands {
        let mut m = 0;
        while p.len() > 1 && peval(&p, r.clone()).is_zero() {
            p = pdivmod(&p, &[r.neg(), Number::one()]).0;
            m += 1;
        }
        if m > 0 {
            roots.push((r, m));
        }
        if p.len() <= 1 {
            break;
        }
    }
    (roots, p)
}

/// Durand-Kerner: all complex roots of a polynomial with float coefficients
pub(crate) fn numeric_roots(c: &[f64]) -> Vec<(f64, f64)> {
    let n = c.len() - 1;
    let lead = c[n];
    let a: Vec<f64> = c.iter().map(|v| v / lead).collect();
    let mut z: Vec<(f64, f64)> = (0..n)
        .map(|k| {
            let t = 0.4 + 0.9 * k as f64;
            let r = 1.0 + a.iter().map(|v| v.abs()).fold(0.0, f64::max);
            (r * t.cos() * 0.5, r * t.sin() * 0.5)
        })
        .collect();
    let cm = |a: (f64, f64), b: (f64, f64)| (a.0 * b.0 - a.1 * b.1, a.0 * b.1 + a.1 * b.0);
    let cd = |a: (f64, f64), b: (f64, f64)| {
        let d = b.0 * b.0 + b.1 * b.1;
        ((a.0 * b.0 + a.1 * b.1) / d, (a.1 * b.0 - a.0 * b.1) / d)
    };
    for _ in 0..500 {
        let mut delta: f64 = 0.0;
        for i in 0..n {
            let mut num = (0.0, 0.0);
            for k in (0..=n).rev() {
                num = cm(num, z[i]);
                num.0 += a[k];
            }
            let mut den = (1.0, 0.0);
            for j in 0..n {
                if j != i {
                    den = cm(den, (z[i].0 - z[j].0, z[i].1 - z[j].1));
                }
            }
            let w = cd(num, den);
            z[i] = (z[i].0 - w.0, z[i].1 - w.1);
            delta = delta.max(w.0.abs() + w.1.abs());
        }
        if delta < 1e-15 {
            break;
        }
    }
    for r in z.iter_mut() {
        if r.1.abs() < 1e-10 * (1.0 + r.0.abs()) {
            r.1 = 0.0;
        }
    }
    z.sort_by(|a, b| {
        (a.1 != 0.0)
            .cmp(&(b.1 != 0.0))
            .then(a.0.partial_cmp(&b.0).unwrap())
            .then(a.1.partial_cmp(&b.1).unwrap())
    });
    z
}

/// a numeric root that is really a Gaussian rational such as 1 + i: exact,
/// when the polynomial vanishes there exactly
fn exact_gaussian_root(p: &[Number], r: (f64, f64)) -> Option<Expr> {
    let snap = |v: f64| -> Option<Number> {
        (1..=60i128).find_map(|d| {
            let n = (v * d as f64).round();
            ((n / d as f64 - v).abs() < 1e-9 && n.abs() < 1e12)
                .then(|| Number::rat(n as i128, d).unwrap())
        })
    };
    let (a, b) = (snap(r.0)?, snap(r.1)?);
    let z = add2(Num(a), mul2(Num(b), Const(Const::I)));
    let x = Expr::sym("z__");
    let poly = add(p
        .iter()
        .enumerate()
        .map(|(k, c)| mul2(Num(c.clone()), pow(x.clone(), int(k as i128))))
        .collect());
    let v = crate::calc::subst(&poly, "z__", &z);
    if v.is_zero() { Some(z) } else { None }
}

fn complex_expr(r: (f64, f64)) -> Expr {
    if r.1 == 0.0 {
        Expr::float(r.0)
    } else {
        add2(Expr::float(r.0), mul2(Expr::float(r.1), Const(Const::I)))
    }
}

/// sqrt of a sum with a square integer content taken out: sqrt(4*M^2 - 4*a^2) is
/// 2*sqrt(M^2 - a^2), so (2*M + sqrt(4*M^2 - 4*a^2))/2 tidies to M + sqrt(M^2 - a^2)
fn sqrt_square_content(d: Expr) -> Expr {
    let Add(ts) = &d else { return sqrt(d) };
    let mut g: i128 = 0;
    for t in ts {
        let (c, _) = t.coeff_and_rest();
        let Some(n) = (if c.is_exact() { c.as_int() } else { None }) else {
            return sqrt(d);
        };
        g = num_integer::Integer::gcd(&g, &n.abs());
    }
    let (mut k, mut f) = (1i128, 2i128);
    while f * f <= g {
        while g % (f * f) == 0 {
            k *= f;
            g /= f * f;
        }
        f += 1;
    }
    if k == 1 {
        return sqrt(d);
    }
    let inner = crate::calc::expand(&div(d.clone(), int(k * k)));
    mul2(int(k), sqrt(inner))
}

pub(crate) fn quadratic(a: &Expr, b: &Expr, c: &Expr) -> Vec<Expr> {
    let disc = simplify(&sub(
        pow(b.clone(), int(2)),
        mul(vec![int(4), a.clone(), c.clone()]),
    ));
    let two_a = mul2(int(2), a.clone());
    // zero next to the sizes of b^2 and 4ac (h^2 - 1e-14 has the discriminant 4e-14, not 0)
    let parts = [
        pow(b.clone(), int(2)),
        mul(vec![int(4), a.clone(), c.clone()]),
    ];
    if coeff_zero(&disc, &parts) {
        return vec![tidy(&div(neg(b.clone()), two_a))];
    }
    let s = sqrt_square_content(disc);
    vec![
        tidy(&div(sub(neg(b.clone()), s.clone()), two_a.clone())),
        tidy(&div(add2(neg(b.clone()), s), two_a)),
    ]
}

/// Roots of the polynomial with coefficients c (low to high)
pub fn poly_roots(c: &[Expr]) -> R<Vec<Expr>> {
    let c: Vec<Expr> = c.iter().map(simplify).collect();
    let n = c.len() - 1;
    let is_zero = |e: &Expr| coeff_zero(e, &c);
    if n == 0 {
        return Err(if is_zero(&c[0]) {
            "every value is a solution".into()
        } else {
            "no solution".into()
        });
    }
    // x = 0 as a root: divide out the power of x first
    if n > 1 && is_zero(&c[0]) {
        let k = c.iter().take_while(|e| is_zero(e)).count();
        let mut out = vec![Expr::zero()];
        if k <= n {
            if let Ok(rest) = poly_roots(&c[k..]) {
                out.extend(rest.into_iter().filter(|r| !is_zero(r)));
            } else if c.len() - k > 1 {
                return poly_roots(&c[k..]).map(|_| out);
            }
        }
        return Ok(out);
    }
    // decimal coefficients: numerical roots (radical formulas only spread rounding errors)
    if n > 1 {
        if let Some(f) = crate::control::decimal_coeffs(&c) {
            if let Some(z) = crate::control::roots(&f) {
                return Ok(z.into_iter().map(crate::control::cexpr).collect());
            }
        }
    }
    // degree 1 and 2 are explained as such (the quadratic by completing the square,
    // even when its roots are rational)
    match n {
        1 => radicals::record(radicals::Trace::Linear { poly: c.clone() }),
        2 => radicals::record(radicals::Trace::Quadratic { poly: c.clone() }),
        _ => {}
    }
    if let Some(p) = exact_poly(&c) {
        let (roots, rest) = rational_roots(&p);
        if n > 2 && !roots.is_empty() {
            radicals::record(radicals::Trace::RationalRoots {
                poly: c.clone(),
                roots: roots.iter().map(|(r, m)| (Num(r.clone()), *m)).collect(),
                rest: rest.iter().cloned().map(Num).collect(),
            });
        }
        let mut out: Vec<Expr> = roots.into_iter().map(|(r, _)| Num(r)).collect();
        let pieces = if rest.len() > 4 {
            rational_factors(&rest)
        } else {
            vec![rest.clone()]
        };
        if pieces.len() > 1 && rest.len() == 5 {
            radicals::record(radicals::Trace::Factored {
                poly: rest.iter().cloned().map(Num).collect(),
                factors: pieces
                    .iter()
                    .map(|f| f.iter().cloned().map(Num).collect())
                    .collect(),
            });
        }
        for piece in pieces {
            let e: Vec<Expr> = piece.iter().cloned().map(Num).collect();
            match piece.len() {
                0 | 1 => {}
                2 => out.push(Num(piece[0].neg().div(&piece[1]).unwrap())),
                3 => {
                    if n > 2 {
                        radicals::record(radicals::Trace::Quadratic { poly: e.clone() });
                    }
                    out.extend(quadratic(&e[2], &e[1], &e[0]))
                }
                4 | 5 => out.extend(by_formula(&e)?),
                _ if radicals::quietly(|| binomial_roots(&piece)).is_some() => {
                    let rs = radicals::quietly(|| binomial_roots(&piece)).unwrap();
                    radicals::record(radicals::Trace::Binomial {
                        poly: e,
                        n: piece.len() - 1,
                    });
                    out.extend(rs)
                }
                _ => {
                    radicals::record(radicals::Trace::Numeric { poly: e });
                    out.extend(
                        numeric_roots(&piece.iter().map(|v| v.to_f64()).collect::<Vec<_>>())
                            .into_iter()
                            .map(|r| {
                                exact_gaussian_root(&piece, r).unwrap_or_else(|| complex_expr(r))
                            }),
                    )
                }
            }
        }
        return Ok(out);
    }
    match n {
        1 => Ok(vec![tidy(&div(neg(c[0].clone()), c[1].clone()))]),
        2 => Ok(quadratic(&c[2], &c[1], &c[0])),
        3 | 4 => by_formula(&c),
        _ => {
            let f: Vec<f64> = c.iter().map(numeric::value).collect();
            if f.iter().all(|v| v.is_finite()) {
                Ok(numeric_roots(&f).into_iter().map(complex_expr).collect())
            } else {
                Err(format!(
                    "solve: can't solve a degree {} polynomial with symbolic coefficients",
                    n
                ))
            }
        }
    }
}

/// Roots of a cubic (Cardano) or quartic (Ferrari) in radicals, recording the steps
fn by_formula(c: &[Expr]) -> R<Vec<Expr>> {
    let found = if c.len() == 4 {
        radicals::cubic(c).map(|t| {
            let r = t.roots.clone();
            radicals::record(radicals::Trace::Cubic(t));
            r
        })
    } else {
        radicals::quartic(c).map(|t| {
            let r = t.roots.clone();
            radicals::record(radicals::Trace::Quartic(t));
            r
        })
    };
    found.ok_or_else(|| format!("solve: can't solve this degree {} polynomial", c.len() - 1))
}

/// The irreducible factors over Q of a polynomial without rational roots
/// (monic, each once per multiplicity); the polynomial itself when it does not split
fn rational_factors(p: &[Number]) -> Vec<Poly> {
    use num_bigint::BigInt;
    use num_traits::ToPrimitive;
    let whole = vec![p.to_vec()];
    let mut l = 1i128;
    for c in p {
        let d = c.denom().unwrap_or(1);
        l = l / gcd(l, d) * d;
        if l > 1_000_000_000_000 {
            return whole;
        }
    }
    let Some(ints) = p
        .iter()
        .map(|c| c.mul(Number::int(l)).as_int().map(BigInt::from))
        .collect::<Option<Vec<_>>>()
    else {
        return whole;
    };
    let Some((_, fs)) = crate::algfactor::factor_zpoly(&ints) else {
        return whole;
    };
    let mut out = vec![];
    for (f, m) in fs {
        let Some(f) = f
            .iter()
            .map(|v| v.to_i128().map(Number::int))
            .collect::<Option<Poly>>()
        else {
            return whole;
        };
        let lead = f.last().unwrap().clone();
        let f: Poly = f.iter().map(|v| v.div(&lead).unwrap()).collect();
        for _ in 0..m {
            out.push(f.clone());
        }
    }
    if out.len() <= 1 { whole } else { out }
}

/// The monic irreducible factors over the rationals of a monic polynomial,
/// each as often as it divides
pub(crate) fn irreducible_factors(p: &[Number]) -> Vec<Poly> {
    let (roots, rest) = rational_roots(p);
    let mut out = vec![];
    for (r, m) in roots {
        for _ in 0..m {
            out.push(vec![r.neg(), Number::one()]);
        }
    }
    if rest.len() > 1 {
        let l = rest.last().unwrap().clone();
        let rest: Poly = rest.iter().map(|c| c.div(&l).unwrap()).collect();
        if rest.len() > 4 {
            out.extend(rational_factors(&rest));
        } else {
            out.push(rest);
        }
    }
    out
}

/// Factor a polynomial in one variable with rational coefficients into
/// linear factors over the rationals (and what is left)
pub fn factor_poly(e: &Expr) -> Option<Expr> {
    let syms = e.symbols();
    if syms.len() != 1 {
        return None;
    }
    let x = &syms[0];
    let c = poly_coeffs(e, x)?;
    if c.len() < 3 {
        return None;
    }
    let p = exact_poly(&c)?;
    let (roots, rest) = rational_roots(&p);
    if roots.is_empty() || (roots.len() == 1 && roots[0].1 == 1 && rest.len() <= 1) {
        return None;
    }
    let xv = Expr::sym(x);
    let mut lead = rest.last().unwrap().clone();
    let mut factors = vec![];
    for (r, m) in &roots {
        // (q x - p) for r = p/q
        let (pn, qd) = (r.numer().unwrap(), r.denom().unwrap());
        lead = lead
            .div(Number::int(qd).pow(Number::int(*m as i128)).unwrap())
            .unwrap();
        let lin = sub(mul2(int(qd), xv.clone()), int(pn));
        factors.push(pow(lin, int(*m as i128)));
    }
    if rest.len() > 1 {
        let l = rest.last().unwrap().clone();
        let monic: Vec<Expr> = rest.iter().map(|v| Num(v.div(&l).unwrap())).collect();
        factors.push(from_coeffs(&monic, &xv));
    }
    factors.insert(0, Num(lead));
    let r = mul(factors);
    Some(r)
}

// ---------- solving ----------

/// c1 e^u1 + c2 e^u2 = 0, with c1, c2 free of x (the time a reaction intermediate peaks,
/// k1 e^(-k1 t) = k2 e^(-k2 t)): u1 - u2 = log(-c2/c1), solved for x
fn two_exponentials(n: &Expr, x: &str) -> Option<Vec<Expr>> {
    let e = calc::expand(n);
    let Add(v) = &e else { return None };
    if v.len() != 2 {
        return None;
    }
    let split = |t: &Expr| -> Option<(Expr, Expr)> {
        let fs: Vec<Expr> = match t {
            Mul(f) => f.clone(),
            o => vec![o.clone()],
        };
        let mut arg = None;
        let mut rest = vec![];
        for f in fs {
            match &f {
                Pow(b, u) if **b == Const(Const::E) && u.contains_sym(x) => {
                    if arg.is_some() {
                        return None;
                    }
                    arg = Some((**u).clone());
                }
                o if o.contains_sym(x) => return None,
                o => rest.push(o.clone()),
            }
        }
        Some((mul(rest), arg?))
    };
    let (c1, u1) = split(&v[0])?;
    let (c2, u2) = split(&v[1])?;
    let g = sub(sub(u1, u2), func(Func::Log, simplify(&div(neg(c2), c1))));
    let g = simplify(&g);
    poly_coeffs(&calc::expand(&g), x)?;
    solve(&g, x).ok()
}

/// n with an exponential factor e^u (u depending on x) that is common to all its terms
/// divided out, when what is left is a polynomial in x
fn without_exp_factor(n: &Expr, x: &str) -> Option<Expr> {
    let e = calc::expand(n);
    let first = match &e {
        Add(v) => v[0].clone(),
        o => o.clone(),
    };
    let fs: Vec<Expr> = match &first {
        Mul(f) => f.clone(),
        o => vec![o.clone()],
    };
    let u = fs.iter().find_map(|f| match f {
        Pow(b, u) if **b == Const(Const::E) && u.contains_sym(x) => Some((**u).clone()),
        _ => None,
    })?;
    let n2 = calc::expand(&calc::simplify(&mul2(e, pow(Const(Const::E), neg(u)))));
    poly_coeffs(&n2, x).map(|_| n2)
}

/// Solve f = 0 for x
pub fn solve(f: &Expr, x: &str) -> R<Vec<Expr>> {
    let t = calc::together(f);
    let (mut n, mut d) = calc::num_den(&t);
    if poly_coeffs(&n, x).is_none() {
        // fractions inside sums, such as x - (1 + 1/x): bring it all over one
        // denominator first
        let (n2, d2) = calc::num_den(&calc::simplify(f));
        if poly_coeffs(&n2, x).is_some() {
            (n, d) = (n2, d2);
        }
    }
    if poly_coeffs(&n, x).is_none() {
        // a sum with fractions times a factor: -(1 - 2*M*r/(r^2 + a^2)) = 0
        let (n2, d2) = calc::num_den(&calc::together_factors(f));
        if poly_coeffs(&n2, x).is_some() {
            (n, d) = (n2, d2);
        }
    }
    let cleared = d.contains_sym(x);
    if poly_coeffs(&n, x).is_none() {
        // an exponential factor shared by every term is never zero: drop it, as in
        // 8 r e^(-2 r) - 8 r^2 e^(-2 r) = 0
        if let Some(n2) = without_exp_factor(&n, x) {
            n = n2;
        }
    }
    if poly_coeffs(&n, x).is_none() {
        if let Some(r) = two_exponentials(&n, x) {
            return Ok(r);
        }
    }
    let c = poly_coeffs(&n, x).ok_or_else(|| {
        format!(
            "{}; try fsolve(f, {}, guess) for a numeric root",
            not_poly("solve", &n, x),
            x
        )
    })?;
    let mark = radicals::mark();
    let roots = poly_roots(&c)?;
    let mut out = vec![];
    let mut dropped: Vec<Expr> = vec![];
    for r in roots {
        if cleared && is_zero(&subst(&d, x, &r)) {
            if !dropped.contains(&r) {
                dropped.push(r);
            }
            continue;
        }
        // large formulas (Cardano, Ferrari) are compared as written: simplifying
        // their difference is slow
        let same = |o: &Expr| {
            *o == r || (o.size() + r.size() <= 120 && is_zero(&sub(o.clone(), r.clone())))
        };
        if !out.iter().any(same) {
            out.push(r);
        }
    }
    if cleared {
        radicals::record_at(
            mark,
            radicals::Trace::Cleared {
                num: n.clone(),
                den: d.clone(),
                dropped: dropped.clone(),
                kept: out.len(),
            },
        );
    }
    if out.is_empty() {
        return Err(if dropped.is_empty() {
            "no solution".into()
        } else {
            format!(
                "no solution: {} would make the denominator {} zero, so {} not allowed",
                dropped
                    .iter()
                    .map(crate::print::show)
                    .collect::<Vec<_>>()
                    .join(", "),
                crate::print::show(&d),
                if dropped.len() == 1 {
                    "it is"
                } else {
                    "they are"
                }
            )
        });
    }
    Ok(out)
}

/// Solve a linear system: equations (each = 0) in the unknowns
pub fn solve_linear(eqs: &[Expr], vars: &[String]) -> R<Vec<Expr>> {
    let mut a = vec![];
    let mut b = vec![];
    for e in eqs {
        let mut row = vec![];
        for v in vars {
            let c = simplify(&deriv(e, v));
            if vars.iter().any(|w| c.contains_sym(w)) {
                return Err("solve: the equations must be linear in the unknowns".into());
            }
            row.push(c);
        }
        let mut rest = e.clone();
        for v in vars {
            rest = subst(&rest, v, &Expr::zero());
        }
        a.push(row);
        b.push(vec![neg(rest)]);
    }
    if a.len() == vars.len() {
        if let Ok(sol) = crate::linalg::solve(&a, &b) {
            return Ok(sol.into_iter().map(|r| tidy(&r[0])).collect());
        }
    }
    // singular or not square: row reduce [A | b]; free unknowns stay as symbols
    let n = vars.len();
    let aug: Vec<Vec<Expr>> = a
        .iter()
        .zip(&b)
        .map(|(r, c)| r.iter().chain(c).cloned().collect())
        .collect();
    let (r, pivots) = crate::linalg::rref(&aug);
    if pivots.contains(&n) {
        return Err("solve: no solution; elimination leads to 0 = 1, so the equations contradict each other".into());
    }
    let mut out: Vec<Expr> = vars.iter().map(|v| Expr::sym(v)).collect();
    for (i, &p) in pivots.iter().enumerate() {
        let mut terms = vec![r[i][n].clone()];
        for (j, v) in vars.iter().enumerate() {
            if j != p && !pivots.contains(&j) && !r[i][j].is_zero() {
                terms.push(neg(mul2(r[i][j].clone(), Expr::sym(v))));
            }
        }
        out[p] = tidy(&add(terms));
    }
    Ok(out)
}

/// Newton's method for f(x) = 0 from x0
pub fn fsolve(f: &Expr, x: &str, x0: f64) -> R<f64> {
    let fc = numeric::compile(f, &[x]);
    let dc = numeric::compile(&deriv(f, x), &[x]);
    let mut xv = x0;
    for _ in 0..200 {
        let fv = numeric::run(&fc, &[xv]);
        let mut dv = numeric::run(&dc, &[xv]);
        if !fv.is_finite() {
            return Err(format!("fsolve: f is undefined at {} = {}", x, xv));
        }
        if fv == 0.0 {
            return Ok(xv);
        }
        if !dv.is_finite() || dv == 0.0 {
            let h = 1e-7 * xv.abs().max(1.0);
            dv = (numeric::run(&fc, &[xv + h]) - fv) / h;
            if dv == 0.0 || !dv.is_finite() {
                return Err(flat_slope(x, x0, xv, fv));
            }
        }
        let step = fv / dv;
        xv -= step;
        if step.abs() <= 1e-14 * xv.abs().max(1.0) {
            return Ok(xv);
        }
    }
    let fv = numeric::run(&fc, &[xv]);
    if fv.abs() < 1e-9 {
        Ok(xv)
    } else {
        Err("fsolve: no convergence; try another starting guess".into())
    }
}

/// why Newton's method stopped where f is flat
fn flat_slope(x: &str, x0: f64, xv: f64, fv: f64) -> String {
    if xv == x0 {
        format!(
            "fsolve: f is flat at the guess {} = {} (slope 0), so Newton's method has no direction; try another guess",
            x, x0
        )
    } else {
        format!(
            "fsolve: Newton's method wandered from the guess {} = {} to {} = {}, where f = {} is flat (slope 0), without finding a root; try a guess closer to the root (plot f to see where it crosses 0)",
            x,
            x0,
            x,
            crate::print::show(&Expr::float(xv)),
            crate::print::show(&Expr::float(fv))
        )
    }
}

/// fsolve for a function given by a closure (a loop run at each point): Newton's
/// method with the derivative from a central difference
pub fn fsolve_with(x: &str, x0: f64, mut f: impl FnMut(f64) -> R<f64>) -> R<f64> {
    let mut xv = x0;
    for _ in 0..200 {
        let fv = f(xv)?;
        if !fv.is_finite() {
            return Err(format!("fsolve: f is undefined at {} = {}", x, xv));
        }
        if fv == 0.0 {
            return Ok(xv);
        }
        let h = 1e-6 * xv.abs().max(1.0);
        let dv = (f(xv + h)? - f(xv - h)?) / (2.0 * h);
        if dv == 0.0 || !dv.is_finite() {
            return Err(flat_slope(x, x0, xv, fv));
        }
        let step = fv / dv;
        xv -= step;
        if step.abs() <= 1e-13 * xv.abs().max(1.0) {
            return Ok(xv);
        }
    }
    if f(xv)?.abs() < 1e-9 {
        Ok(xv)
    } else {
        Err("fsolve: no convergence; try another starting guess".into())
    }
}

// ---------- limits ----------

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Side {
    Both,
    Left,
    Right,
}

#[derive(Clone, Debug)]
pub enum Point {
    At(Expr, Side),
    PosInf,
    NegInf,
}

#[derive(Clone, Debug)]
enum L {
    F(Expr),
    Inf,
    NInf,
}

pub fn infinity(sign: i32) -> Expr {
    if sign > 0 {
        Expr::sym("inf")
    } else {
        neg(Expr::sym("inf"))
    }
}

/// Values of e just next to the point (for signs), with other symbols absent
fn near(e: &Expr, x: &str, p: &Point) -> Vec<f64> {
    let c = numeric::compile(e, &[x]);
    match p {
        Point::PosInf => vec![numeric::run(&c, &[1e9])],
        Point::NegInf => vec![numeric::run(&c, &[-1e9])],
        Point::At(a, side) => {
            let a = numeric::value(a);
            let h = 1e-7 * a.abs().max(1.0);
            match side {
                Side::Right => vec![numeric::run(&c, &[a + h])],
                Side::Left => vec![numeric::run(&c, &[a - h])],
                Side::Both => vec![numeric::run(&c, &[a - h]), numeric::run(&c, &[a + h])],
            }
        }
    }
}

/// +1 / -1 if e has that sign on every side of the point, else None
fn sign_near(e: &Expr, x: &str, p: &Point) -> Option<i32> {
    let of = |v: Vec<f64>| {
        if v.iter().all(|t| *t > 0.0) {
            Some(1)
        } else if v.iter().all(|t| *t < 0.0) {
            Some(-1)
        } else {
            None
        }
    };
    if let Some(s) = of(near(e, x, p)) {
        return Some(s);
    }
    // letters with an assumed sign (a/y as y -> 0+ with a > 0): the same sign for
    // several sample values on their sides
    let mut others: Vec<String> = e.symbols().into_iter().filter(|s| s != x).collect();
    if let Point::At(a, _) = p {
        for s in a.symbols() {
            if s != x && !others.contains(&s) {
                others.push(s);
            }
        }
    }
    let signs: Option<Vec<i32>> = others
        .iter()
        .map(|n| crate::assume::facts(n).sign)
        .collect();
    let signs = signs?;
    if others.is_empty() {
        return None;
    }
    let mut seen = None;
    for scale in [0.7, 1.9, 4.3] {
        let put = |t: &Expr| {
            let mut t = t.clone();
            for (j, (n, sg)) in others.iter().zip(&signs).enumerate() {
                let v = *sg as f64 * scale * (1.0 + 0.137 * j as f64);
                t = subst(&t, n, &Expr::float(v));
            }
            t
        };
        let q = match p {
            Point::At(a, side) => Point::At(put(a), *side),
            o => o.clone(),
        };
        let s = of(near(&put(e), x, &q))?;
        if seen.is_some_and(|t| t != s) {
            return None;
        }
        seen = Some(s);
    }
    seen
}

fn lzero(l: &L) -> bool {
    matches!(l, L::F(v) if is_zero(v))
}

fn inf_sign(l: &L) -> i32 {
    match l {
        L::Inf => 1,
        L::NInf => -1,
        _ => 0,
    }
}

fn signed_inf(s: i32) -> L {
    if s > 0 { L::Inf } else { L::NInf }
}

fn quotient(n: &Expr, d: &Expr, x: &str, p: &Point, depth: usize) -> Option<L> {
    let ld = lim(d, x, p, depth + 1)?;
    let ln = match lim(n, x, p, depth + 1) {
        Some(l) => l,
        None if matches!(ld, L::Inf | L::NInf) && bounded(n, x) => return Some(L::F(Expr::zero())),
        None => {
            // a sum over a common denominator: take the terms one by one
            if let Add(ts) = n {
                let parts: Vec<Expr> = ts.iter().map(|t| div(t.clone(), d.clone())).collect();
                return lim(&Add(parts), x, p, depth + 1);
            }
            return None;
        }
    };
    let hopital = || {
        let q = simplify(&div(deriv(n, x), deriv(d, x)));
        lim(&q, x, p, depth + 2)
    };
    match (&ln, &ld) {
        (L::F(a), L::F(b)) => {
            if !lzero(&ld) {
                Some(L::F(div(a.clone(), b.clone())))
            } else if lzero(&ln) {
                hopital()
            } else {
                let s = sign_near(&div(n.clone(), d.clone()), x, p)?;
                Some(signed_inf(s))
            }
        }
        (L::F(_), _) => Some(L::F(Expr::zero())),
        (_, L::F(b)) => {
            if lzero(&ld) {
                let s = sign_near(d, x, p)?;
                Some(signed_inf(inf_sign(&ln) * s))
            } else {
                let s = sign_near(b, x, p).or_else(|| {
                    let v = numeric::value(b);
                    if v > 0.0 {
                        Some(1)
                    } else if v < 0.0 {
                        Some(-1)
                    } else {
                        None
                    }
                })?;
                Some(signed_inf(inf_sign(&ln) * s))
            }
        }
        _ => hopital(),
    }
}

/// numerator and denominator, with e^(-x) counted as 1/e^x
fn nd(e: &Expr) -> (Expr, Expr) {
    let (n, d) = calc::num_den(e);
    let fs = match &n {
        Mul(f) => f.clone(),
        o => vec![o.clone()],
    };
    let (mut num, mut den) = (vec![], vec![d]);
    for f in fs {
        match &f {
            Pow(b, p) if p.num().is_none() && p.is_negative_term() => {
                den.push(pow((**b).clone(), neg((**p).clone())))
            }
            _ => num.push(f),
        }
    }
    (mul(num), mul(den))
}

/// bounded for real values of the variable (sin, cos, atan, ... of anything real)
fn bounded(e: &Expr, x: &str) -> bool {
    if !e.contains_sym(x) {
        return numeric::value(e).is_finite();
    }
    match e {
        Add(v) | Mul(v) => v.iter().all(|t| bounded(t, x)),
        Func(Func::Sin | Func::Cos | Func::Atan | Func::Tanh, _) => true,
        Pow(b, q) => q.num().is_some_and(|n| n.is_integer() && !n.is_negative()) && bounded(b, x),
        Apply(f, a) => {
            matches!(
                f.as_str(),
                "sinint" | "fresnels" | "fresnelc" | "sign" | "erf"
            ) || (matches!(f.as_str(), "besselj") && a.len() == 2 && !a[0].contains_sym(x))
        }
        _ => false,
    }
}

/// inf - inf among logs: gather terms that share a log factor, and merge logs with
/// number coefficients into one log (valid where every argument is positive near p)
fn group_logs(ts: &[Expr], x: &str, p: &Point) -> Option<Expr> {
    let log_arg = |f: &Expr| -> Option<Expr> {
        match f {
            Func(Func::Log, u) if u.contains_sym(x) => Some((**u).clone()),
            _ => None,
        }
    };
    // canonical key of a log's argument: abs(u) and abs(-u) agree
    let key = |u: &Expr| -> Expr {
        match u {
            Func(Func::Abs, v) => {
                let a = calc::expand(v);
                let b = calc::expand(&neg((**v).clone()));
                let w = if crate::print::show(&a) <= crate::print::show(&b) {
                    a
                } else {
                    b
                };
                func(Func::Abs, w)
            }
            o => o.clone(),
        }
    };
    let mut groups: Vec<(Expr, Vec<Expr>)> = vec![];
    let mut rest = vec![];
    for t in ts {
        let fs = match t {
            Mul(f) => f.clone(),
            o => vec![o.clone()],
        };
        let pos = fs.iter().position(|f| log_arg(f).is_some());
        match pos {
            Some(i) => {
                let k = key(&log_arg(&fs[i]).unwrap());
                let mut c = fs.clone();
                c.remove(i);
                let c = mul(c);
                match groups.iter_mut().find(|(g, _)| *g == k) {
                    Some((_, v)) => v.push(c),
                    None => groups.push((k, vec![c])),
                }
            }
            None => rest.push(t.clone()),
        }
    }
    let shared = groups.iter().any(|(_, v)| v.len() > 1);
    let numeric_coefs: Vec<usize> = (0..groups.len())
        .filter(|&i| groups[i].1.iter().all(|c| c.num().is_some()))
        .collect();
    if shared {
        let mut out = rest;
        for (k, cs) in groups {
            out.push(mul2(add(cs), func(Func::Log, k)));
        }
        return Some(add(out));
    }
    if numeric_coefs.len() >= 2 {
        let mut prod = vec![];
        let mut out = rest;
        for (i, (k, cs)) in groups.into_iter().enumerate() {
            if numeric_coefs.contains(&i) {
                if sign_near(&k, x, p) != Some(1) {
                    return None;
                }
                prod.push(pow(k, add(cs)));
            } else {
                out.push(mul2(add(cs), func(Func::Log, k)));
            }
        }
        out.push(func(Func::Log, mul(prod)));
        return Some(add(out));
    }
    None
}

fn contains(e: &Expr, pred: &dyn Fn(&Expr) -> bool) -> bool {
    if pred(e) {
        return true;
    }
    match e {
        Add(v) | Mul(v) | Apply(_, v) => v.iter().any(|t| contains(t, pred)),
        Pow(a, b) => contains(a, pred) || contains(b, pred),
        Func(_, a) => contains(a, pred),
        _ => false,
    }
}

thread_local!(static BUDGET: std::cell::Cell<usize> = const { std::cell::Cell::new(0) });

fn lim(e: &Expr, x: &str, p: &Point, depth: usize) -> Option<L> {
    if depth > 40 || e.size() > 400 {
        return None;
    }
    let left = BUDGET.with(|b| {
        let v = b.get();
        b.set(v.saturating_sub(1));
        v
    });
    if left == 0 {
        return None;
    }
    if !e.contains_sym(x) {
        return Some(L::F(e.clone()));
    }
    match e {
        Sym(_) => Some(match p {
            Point::At(a, _) => L::F(a.clone()),
            Point::PosInf => L::Inf,
            Point::NegInf => L::NInf,
        }),
        Add(ts) => {
            let mut fin = vec![];
            let (mut pos, mut negv) = (false, false);
            for t in ts {
                match lim(t, x, p, depth + 1)? {
                    L::F(v) => fin.push(v),
                    L::Inf => pos = true,
                    L::NInf => negv = true,
                }
            }
            match (pos, negv) {
                (true, true) => {
                    // inf - inf: try a common denominator, or the leading term of a polynomial
                    if let (Some(c), Point::PosInf | Point::NegInf) = (poly_coeffs(e, x), p) {
                        let k = c.len() - 1;
                        let lead = mul2(c[k].clone(), pow(Expr::sym(x), int(k as i128)));
                        return lim(&lead, x, p, depth + 1);
                    }
                    if let Some(g) = group_logs(ts, x, p) {
                        if g != *e {
                            if let Some(l) = lim(&g, x, p, depth + 1) {
                                return Some(l);
                            }
                        }
                    }
                    let t = calc::together(e);
                    if t != *e {
                        let (n, d) = calc::num_den(&t);
                        if !d.is_one() {
                            return quotient(&n, &d, x, p, depth);
                        }
                    }
                    None
                }
                (true, false) => Some(L::Inf),
                (false, true) => Some(L::NInf),
                _ => Some(L::F(add(fin))),
            }
        }
        Mul(_) => {
            let (n, d) = nd(e);
            if !d.contains_sym(x) {
                let fs = match &n {
                    Mul(f) => f.clone(),
                    o => vec![o.clone()],
                };
                if fs.len() == 1 {
                    return Some(match lim(&fs[0], x, p, depth + 1)? {
                        L::F(v) => L::F(div(v, d)),
                        other => {
                            let s = if numeric::value(&d) < 0.0 { -1 } else { 1 };
                            signed_inf(inf_sign(&other) * s)
                        }
                    });
                }
                let mut zeros = vec![];
                let mut infs = vec![];
                let mut fin = vec![];
                let mut sign = 1;
                let mut bnd = false;
                for f in &fs {
                    let l = match lim(f, x, p, depth + 1) {
                        Some(l) => l,
                        None if bounded(f, x) => {
                            bnd = true;
                            continue;
                        }
                        None => return None,
                    };
                    match l {
                        L::F(v) if is_zero(&v) => zeros.push(f.clone()),
                        L::F(v) => fin.push(v),
                        L::Inf => infs.push(f.clone()),
                        L::NInf => {
                            infs.push(f.clone());
                            sign = -sign;
                        }
                    }
                }
                let rest = div(mul(fin), d);
                if bnd {
                    // a bounded factor with no limit: only "times something going to 0" is known
                    return if !zeros.is_empty() && infs.is_empty() {
                        Some(L::F(Expr::zero()))
                    } else {
                        None
                    };
                }
                if !zeros.is_empty() && !infs.is_empty() {
                    // 0 * inf: write as 0 / (1/inf)
                    // inf / (1/0) usually works (x log x = log x / x^-1); else 0 / (1/inf)
                    let (z, i) = (mul(zeros), mul(infs));
                    let has = |e: &Expr, pred: &dyn Fn(&Expr) -> bool| contains(e, pred);
                    let inf_on_top = has(&i, &|t| {
                        matches!(
                            t,
                            Func(Func::Log | Func::Asinh | Func::Acosh | Func::Atanh, _)
                        )
                    }) || has(
                        &z,
                        &|t| matches!(t, Pow(b, q) if !q.is_number() && **b == Const(Const::E)),
                    );
                    let (top, bottom) = if inf_on_top {
                        (i.clone(), z.clone())
                    } else {
                        (z.clone(), i.clone())
                    };
                    let q = quotient(&top, &pow(bottom.clone(), int(-1)), x, p, depth + 1)
                        .or_else(|| quotient(&bottom, &pow(top, int(-1)), x, p, depth + 1))?;
                    return Some(match q {
                        L::F(v) => L::F(mul2(v, rest)),
                        other => {
                            let s = sign_near(&rest, x, p).unwrap_or(1);
                            signed_inf(inf_sign(&other) * s)
                        }
                    });
                }
                if !zeros.is_empty() {
                    return Some(L::F(Expr::zero()));
                }
                if !infs.is_empty() {
                    let v = numeric::value(&rest);
                    let s = if v.is_finite() {
                        if v > 0.0 { 1 } else { -1 }
                    } else {
                        sign_near(&rest, x, p)?
                    };
                    return Some(signed_inf(sign * s));
                }
                return Some(L::F(rest));
            }
            quotient(&n, &d, x, p, depth)
        }
        Pow(b, q) if !q.contains_sym(x) => {
            let qn = q.num();
            if qn.as_ref().is_some_and(|v| v.is_negative()) {
                return quotient(
                    &Expr::one(),
                    &pow((**b).clone(), neg((**q).clone())),
                    x,
                    p,
                    depth,
                );
            }
            match lim(b, x, p, depth + 1)? {
                L::F(v) => Some(L::F(pow(v, (**q).clone()))),
                L::Inf => Some(L::Inf),
                L::NInf => {
                    let n = qn?;
                    if !n.is_integer() {
                        return None;
                    }
                    Some(if n.as_int().unwrap_or(0) % 2 == 0 {
                        L::Inf
                    } else {
                        L::NInf
                    })
                }
            }
        }
        Pow(b, q) => {
            // b^q = e^(q log b)
            let ex = if **b == Const(Const::E) {
                (**q).clone()
            } else {
                mul2((**q).clone(), func(Func::Log, (**b).clone()))
            };
            Some(match lim(&ex, x, p, depth + 1)? {
                L::F(v) => L::F(exp(v)),
                L::Inf => L::Inf,
                L::NInf => L::F(Expr::zero()),
            })
        }
        Func(f, u) => {
            let l = lim(u, x, p, depth + 1)?;
            match l {
                L::F(v) => {
                    if *f == Func::Log && is_zero(&v) {
                        return Some(L::NInf);
                    }
                    if *f == Func::Tan && is_zero(&func(Func::Cos, v.clone())) {
                        return quotient(
                            &func(Func::Sin, (**u).clone()),
                            &func(Func::Cos, (**u).clone()),
                            x,
                            p,
                            depth,
                        );
                    }
                    Some(L::F(func(*f, v)))
                }
                L::Inf => match f {
                    Func::Log | Func::Sinh | Func::Cosh | Func::Asinh | Func::Acosh | Func::Abs => {
                        Some(L::Inf)
                    }
                    Func::Atan => Some(L::F(div(Const(Const::Pi), int(2)))),
                    Func::Tanh => Some(L::F(Expr::one())),
                    _ => None,
                },
                L::NInf => match f {
                    Func::Sinh | Func::Asinh => Some(L::NInf),
                    Func::Cosh | Func::Abs => Some(L::Inf),
                    Func::Atan => Some(L::F(div(Const(Const::Pi), int(-2)))),
                    Func::Tanh => Some(L::F(int(-1))),
                    _ => None,
                },
            }
        }
        Apply(f, args) if crate::special::is_special(f, args.len()) => {
            // the variable sits in the last argument (orders are constants)
            let k = args.len() - 1;
            if args[..k].iter().any(|a| a.contains_sym(x)) {
                return None;
            }
            match lim(&args[k], x, p, depth + 1)? {
                L::F(v) => {
                    let mut a = args.clone();
                    a[k] = v;
                    let r = crate::special::apply(f, a);
                    if numeric::value(&r).is_finite() || !r.symbols().is_empty() {
                        Some(L::F(r))
                    } else {
                        None
                    }
                }
                l => match crate::special::at_infinity(f, args.len(), inf_sign(&l))? {
                    Some(v) => Some(L::F(v)),
                    None => Some(L::Inf),
                },
            }
        }
        _ => None,
    }
}

/// limit of e as x approaches the point
fn lim_top(e: &Expr, x: &str, p: &Point) -> Option<L> {
    BUDGET.with(|b| b.set(3000));
    lim(e, x, p, 0)
        .or_else(|| series_limit(e, x, p))
        .or_else(|| exp_merge_limit(e, x, p))
        .or_else(|| stirling_limit(e, x, p))
}

/// B_2k / (2k (2k - 1)) for k = 1.., the coefficients of 1/u^(2k-1) in log(gamma(u))
const STIRLING: [(i128, i128); 10] = [
    (1, 12),
    (-1, 360),
    (1, 1260),
    (-1, 1680),
    (1, 1188),
    (-691, 360360),
    (1, 156),
    (-3617, 122400),
    (43867, 244188),
    (-174611, 125400),
];

/// Limits at +inf of expressions with factorial, gamma or binomial of
/// arguments c*x + b (c > 0): factorial(u) = gamma(u + 1), binomial through
/// gamma, then each product holding gamma becomes exp of its logarithm, with
/// log(gamma(u)) = (u - 1/2) log(u) - u + log(2 pi)/2 + sum B_2k/(2k(2k-1) u^(2k-1))
/// and log(c x + b) = log(c) + log(x) + log(1 + b/(c x)), so the log(x) terms
/// cancel exactly. The limit is taken with k terms and again with more; the
/// two must agree.
fn stirling_limit(e: &Expr, x: &str, p: &Point) -> Option<L> {
    if !matches!(p, Point::PosInf) || !has_gamma(e, x) {
        return None;
    }
    let e = to_gamma(e, x);
    let mut prev: Option<Expr> = None;
    for k in [3usize, 5, 8] {
        let Some(t) = st_transform(&e, x, k) else {
            continue;
        };
        // log(x) left over (in the input or from the expansion) is held as a
        // constant lam while the series in 1/x is taken, then lam -> inf
        const LAM: &str = "_stirling_lam";
        let t = subst_log(&t, x, LAM);
        let lam_limit = |t: &Expr| {
            series_limit(t, x, p)
                .and_then(|l| match l {
                    L::F(v) if v.contains_sym(LAM) => {
                        BUDGET.with(|b| b.set(1000));
                        lim(&simplify(&v), LAM, &Point::PosInf, 0)
                    }
                    l => Some(l),
                })
                .or_else(|| lam_split_limit(t, x, p, LAM))
        };
        // exp(T): the limit of the exponent T, a sum of powers of x and lam
        let l = match &t {
            Pow(b, ex) if **b == Const(Const::E) => lam_limit(ex).map(|l| match l {
                L::F(v) => L::F(pow(Const(Const::E), v)),
                L::Inf => L::Inf,
                L::NInf => L::F(Expr::zero()),
            }),
            _ => None,
        }
        .or_else(|| lam_limit(&t));
        let l = l.or_else(|| {
            if t.contains_sym(LAM) {
                return None;
            }
            BUDGET.with(|b| b.set(1000));
            lim(&t, x, p, 0)
        });
        let Some(l) = l else { continue };
        match l {
            L::F(v) => {
                let v = exp_of_logs(&simplify(&v));
                if prev
                    .as_ref()
                    .is_some_and(|q| is_zero(&simplify(&sub(q.clone(), v.clone()))))
                {
                    return Some(L::F(v));
                }
                prev = Some(v);
            }
            inf => {
                // the leading behaviour does not depend on the correction terms
                return Some(inf);
            }
        }
    }
    None
}

fn is_gamma_like(e: &Expr, x: &str) -> bool {
    matches!(e, Apply(f, a) if matches!(f.as_str(), "gamma" | "factorial" | "binomial") && a.iter().any(|a| a.contains_sym(x)))
}

fn has_gamma(e: &Expr, x: &str) -> bool {
    if is_gamma_like(e, x) {
        return true;
    }
    let mut found = false;
    e.map_children(&mut |c| {
        found = found || has_gamma(c, x);
        c.clone()
    });
    found
}

/// factorial and binomial written with gamma
fn to_gamma(e: &Expr, x: &str) -> Expr {
    let e = e.map_children(&mut |c| to_gamma(c, x));
    let g = |u: Expr| Apply("gamma".into(), vec![u]);
    match &e {
        Apply(f, a) if f == "factorial" && a.len() == 1 && a[0].contains_sym(x) => {
            g(add2(a[0].clone(), Expr::one()))
        }
        Apply(f, a)
            if f == "binomial"
                && a.len() == 2
                && (a[0].contains_sym(x) || a[1].contains_sym(x)) =>
        {
            div(
                g(add2(a[0].clone(), Expr::one())),
                mul2(
                    g(add2(a[1].clone(), Expr::one())),
                    g(add(vec![a[0].clone(), neg(a[1].clone()), Expr::one()])),
                ),
            )
        }
        _ => e,
    }
}

/// u = c*x + b with c a positive number and b free of x
fn linear_pos(u: &Expr, x: &str) -> Option<(Expr, Expr)> {
    let cs = poly_coeffs(&expand(u), x)?;
    if cs.len() != 2 {
        return None;
    }
    let (b, c) = (simplify(&cs[0]), simplify(&cs[1]));
    let v = numeric::value(&c);
    (c.symbols().is_empty() && v.is_finite() && v > 0.0).then_some((c, b))
}

/// replace each product, power or log that holds gamma by exp of its expanded log
fn st_transform(e: &Expr, x: &str, k: usize) -> Option<Expr> {
    if !has_gamma(e, x) {
        return Some(e.clone());
    }
    match e {
        Func(Func::Log, a) => st_log(a, x, k),
        Apply(..) => Some(pow(Const(Const::E), st_log(e, x, k)?)),
        Mul(_) | Pow(..) => match st_log(e, x, k) {
            Some(l) => Some(pow(Const(Const::E), l)),
            // gamma inside a sum or a log: transform the parts
            None => match e {
                Mul(fs) => Some(mul(fs
                    .iter()
                    .map(|f| st_transform(f, x, k))
                    .collect::<Option<Vec<_>>>()?)),
                Pow(b, u) => Some(pow(st_transform(b, x, k)?, st_transform(u, x, k)?)),
                _ => None,
            },
        },
        Add(ts) => Some(add(ts
            .iter()
            .map(|t| st_transform(t, x, k))
            .collect::<Option<Vec<_>>>()?)),
        _ => None,
    }
}

/// T = A lam + B with lam = log(x) and A, B Laurent series in 1/x: a power of x
/// beats lam, and lam beats a constant
fn lam_split_limit(t: &Expr, x: &str, p: &Point, lam: &str) -> Option<L> {
    let ex = expand(t);
    let a = simplify(&deriv(&ex, lam));
    if a.contains_sym(lam) {
        return None;
    }
    let b = simplify(&subst(&ex, lam, &Expr::zero()));
    let la = series_limit(&a, x, p)?;
    let lb = series_limit(&b, x, p)?;
    let sign = |v: &Expr| {
        let n = numeric::value(v);
        (v.symbols().is_empty() && n.is_finite() && n != 0.0).then_some(if n > 0.0 {
            1
        } else {
            -1
        })
    };
    match (la, lb) {
        // A lam -> 0
        (L::F(av), lb) if is_zero(&simplify(&av)) => Some(lb),
        // A lam -> +-inf, B finite
        (L::F(av), L::F(_)) => Some(signed_inf(sign(&av)?)),
        // B grows like a power of x, faster than lam
        (L::F(_), lb) => Some(lb),
        (la, lb) => {
            // both infinite or A infinite: compare B/A
            match series_limit(&simplify(&div(b, a)), x, p)? {
                L::F(_) => Some(la),
                _ => Some(lb),
            }
        }
    }
}

/// log(x) replaced by the symbol lam
fn subst_log(e: &Expr, x: &str, lam: &str) -> Expr {
    match e {
        Func(Func::Log, a) if **a == Expr::sym(x) => Expr::sym(lam),
        _ => e.map_children(&mut |c| subst_log(c, x, lam)),
    }
}

/// exp(q1 log(a1) + ... + r) = a1^q1 ... exp(r) for numbers q and constants a
fn exp_of_logs(e: &Expr) -> Expr {
    let e = e.map_children(&mut exp_of_logs);
    let Pow(b, s) = &e else { return e };
    if **b != Const(Const::E) {
        return e;
    }
    let ts = match expand(s) {
        Add(ts) => ts,
        t => vec![t],
    };
    let mut keep = vec![];
    let mut out = vec![];
    for t in ts {
        let (q, l) = match &t {
            Func(Func::Log, a) => (Expr::one(), (**a).clone()),
            Mul(v) if v.len() == 2 && v[0].num().is_some() => match &v[1] {
                Func(Func::Log, a) => (v[0].clone(), (**a).clone()),
                _ => {
                    keep.push(t);
                    continue;
                }
            },
            _ => {
                keep.push(t);
                continue;
            }
        };
        if l.symbols().is_empty() && numeric::value(&l) > 0.0 {
            out.push(pow(l, q));
        } else {
            keep.push(t);
        }
    }
    if out.is_empty() {
        return e;
    }
    out.push(pow(Const(Const::E), add(keep)));
    simplify(&mul(out))
}

/// log(e) with log(x) collected; None unless the log(x) terms cancel
/// or what is left still has a limit to try
fn st_log(e: &Expr, x: &str, k: usize) -> Option<Expr> {
    const LX: &str = "_stirling_logx";
    let raw = st_log_raw(e, x, k, LX)?;
    let ex = expand(&raw);
    let a = simplify(&deriv(&ex, LX));
    let b = expand(&subst(&ex, LX, &Expr::zero()));
    if a.contains_sym(LX) {
        return None;
    }
    Some(if is_zero(&a) {
        b
    } else {
        add2(mul2(a, func(Func::Log, Expr::sym(x))), b)
    })
}

fn st_log_raw(e: &Expr, x: &str, k: usize, lx: &str) -> Option<Expr> {
    if !e.contains_sym(x) {
        return Some(func(Func::Log, e.clone()));
    }
    // log(c x + b) = log(c) + log(x) + log(1 + b/(c x)), the last as its series
    // in 1/x up to the order the Stirling terms keep (2k + 2)
    let order = 2 * k as i128 + 2;
    let xs = Expr::sym(x);
    let log_lin = |c: Expr, b: Expr| {
        let beta = div(b, c.clone());
        let mut v = vec![func(Func::Log, c), Expr::sym(lx)];
        for j in 1..=order {
            let sgn = if j % 2 == 1 { 1 } else { -1 };
            v.push(mul(vec![
                rat(sgn, j),
                pow(beta.clone(), Expr::int(j)),
                pow(xs.clone(), Expr::int(-j)),
            ]));
        }
        add(v)
    };
    // 1/(c x + b)^m = sum binom(-m, j) b^j c^(-m-j) x^(-m-j), to the same order
    let inv_pow = |c: &Expr, b: &Expr, m: i128| {
        let mut v = vec![];
        let mut binom = Number::one();
        for j in 0..=(order - m).max(0) {
            v.push(mul(vec![
                Expr::Num(binom.clone()),
                pow(b.clone(), Expr::int(j)),
                pow(c.clone(), Expr::int(-m - j)),
                pow(xs.clone(), Expr::int(-m - j)),
            ]));
            // binom(-m, j+1) = binom(-m, j) * (-m - j)/(j + 1)
            binom = binom.mul(Number::rat(-m - j, j + 1).unwrap());
        }
        add(v)
    };
    match e {
        Sym(_) => Some(Expr::sym(lx)),
        Mul(fs) => Some(add(fs
            .iter()
            .map(|f| st_log_raw(f, x, k, lx))
            .collect::<Option<Vec<_>>>()?)),
        Pow(b, u) if **b == Const(Const::E) => Some((**u).clone()),
        Pow(b, u) => Some(mul2((**u).clone(), st_log_raw(b, x, k, lx)?)),
        Apply(f, a) if f == "gamma" && a.len() == 1 => {
            let (c, b) = linear_pos(&a[0], x)?;
            let u = a[0].clone();
            let mut v = vec![
                mul2(sub(u.clone(), rat(1, 2)), log_lin(c.clone(), b.clone())),
                neg(u.clone()),
                div(
                    func(Func::Log, mul2(Expr::int(2), Const(Const::Pi))),
                    Expr::int(2),
                ),
            ];
            for (j, &(n, d)) in STIRLING.iter().take(k).enumerate() {
                v.push(mul2(rat(n, d), inv_pow(&c, &b, 2 * j as i128 + 1)));
            }
            Some(add(v))
        }
        Add(_) if !has_gamma(e, x) => match linear_pos(e, x) {
            Some((c, b)) => Some(log_lin(c, b)),
            None => Some(func(Func::Log, e.clone())),
        },
        _ if !has_gamma(e, x) => Some(func(Func::Log, e.clone())),
        _ => None,
    }
}

/// Products of powers with a variable exponent and exponentials:
/// f^g = exp(g*log(f)), all exponential factors merged into one exp(S),
/// the limit of S taken, and exponentiated. (1+1/x)^(x^2)*exp(-x) at inf
/// becomes exp(x^2*log(1+1/x) - x) -> exp(-1/2).
fn exp_merge_limit(e: &Expr, x: &str, p: &Point) -> Option<L> {
    let factors: Vec<Expr> = match e {
        Mul(fs) => fs.clone(),
        _ => vec![e.clone()],
    };
    let mut expo = vec![];
    let mut rest = vec![];
    for f in factors {
        match &f {
            Pow(b, u) if u.contains_sym(x) => {
                if **b == Const(Const::E) {
                    expo.push((**u).clone());
                } else {
                    expo.push(mul2((**u).clone(), func(Func::Log, (**b).clone())));
                }
            }
            _ => rest.push(f),
        }
    }
    if expo.is_empty() {
        return None;
    }
    let s = add(expo);
    BUDGET.with(|b| b.set(3000));
    let ls = lim(&s, x, p, 0).or_else(|| series_limit(&s, x, p))?;
    let lr = if rest.is_empty() {
        L::F(Expr::one())
    } else {
        let r = mul(rest);
        BUDGET.with(|b| b.set(3000));
        lim(&r, x, p, 0).or_else(|| series_limit(&r, x, p))?
    };
    // the sign of a finite, nonzero, numeric limit
    let sign = |v: &Expr| {
        let n = numeric::value(v);
        if v.symbols().is_empty() && n.is_finite() && n != 0.0 {
            Some(if n > 0.0 { 1 } else { -1 })
        } else {
            None
        }
    };
    match (ls, lr) {
        (L::F(v), L::F(r)) => Some(L::F(simplify(&mul2(r, pow(Const(Const::E), v))))),
        (L::F(v), l) => {
            // exp(v) > 0 keeps the sign of the infinite factor
            sign(&pow(Const(Const::E), v))?;
            Some(l)
        }
        (L::NInf, L::F(_)) => Some(L::F(Expr::zero())),
        (L::Inf, L::F(r)) => Some(signed_inf(sign(&r)?)),
        (L::Inf, L::Inf) => Some(L::Inf),
        (L::Inf, L::NInf) => Some(L::NInf),
        _ => None,
    }
}

/// The limit from the leading term of the Laurent series, for quotients whose
/// leading terms cancel to high order (sin(tan x) - tan(sin x) starts at x^7),
/// where repeated l'Hopital runs out of budget. At infinity x = 1/t, t -> 0+.
/// The order grows until a nonzero term shows up; a term with letters in its
/// coefficient still gives a finite limit, but a pole needs a numeric sign.
fn series_limit(e: &Expr, x: &str, p: &Point) -> Option<L> {
    let (f, a, side) = match p {
        Point::At(a, s) => (e.clone(), a.clone(), *s),
        Point::PosInf => (
            subst(e, x, &pow(Expr::sym(x), int(-1))),
            Expr::zero(),
            Side::Right,
        ),
        Point::NegInf => (
            subst(e, x, &neg(pow(Expr::sym(x), int(-1)))),
            Expr::zero(),
            Side::Right,
        ),
    };
    for n in [8i64, 16, 32] {
        let l = crate::laurent::laurent(&f, x, &a, n, 0).ok()?;
        if matches!(l.kind, crate::laurent::Kind::Essential) {
            return None;
        }
        for (k, c) in l.terms {
            let c = simplify(&c);
            if is_zero(&c) {
                continue;
            }
            if k > 0 {
                return Some(L::F(Expr::zero()));
            }
            if k == 0 {
                return Some(L::F(c));
            }
            if !c.symbols().is_empty() {
                return None;
            }
            let v = numeric::value(&c);
            if !v.is_finite() || v == 0.0 {
                return None;
            }
            let s = if v > 0.0 { 1 } else { -1 };
            let odd = k % 2 != 0;
            return match side {
                Side::Right => Some(signed_inf(s)),
                Side::Left => Some(signed_inf(if odd { -s } else { s })),
                Side::Both if odd => None,
                Side::Both => Some(signed_inf(s)),
            };
        }
    }
    None
}

pub fn limit(e: &Expr, x: &str, p: &Point) -> R<Expr> {
    match lim_top(e, x, p) {
        Some(L::F(v)) => {
            let v = tidy(&v);
            let n = numeric::value(&v);
            if v.symbols().is_empty() && !n.is_finite() && !matches!(v, Num(_)) {
                return Err("limit: can't find the limit".into());
            }
            Ok(v)
        }
        Some(L::Inf) => Ok(infinity(1)),
        Some(L::NInf) => Ok(infinity(-1)),
        None => {
            if let Point::At(_, Side::Both) = p {
                let pa = match p {
                    Point::At(a, _) => a.clone(),
                    _ => unreachable!(),
                };
                let l = lim_top(e, x, &Point::At(pa.clone(), Side::Left));
                let r = lim_top(e, x, &Point::At(pa, Side::Right));
                if let (Some(l), Some(r)) = (l, r) {
                    // the two one-sided limits agree: that is the limit
                    match (&l, &r) {
                        (L::Inf, L::Inf) => return Ok(infinity(1)),
                        (L::NInf, L::NInf) => return Ok(infinity(-1)),
                        (L::F(a), L::F(b)) => {
                            let (a, b) = (tidy(a), tidy(b));
                            if a == b
                                && !(a.symbols().is_empty()
                                    && !numeric::value(&a).is_finite()
                                    && !matches!(a, Num(_)))
                            {
                                return Ok(a);
                            }
                        }
                        _ => {}
                    }
                    let show = |l: L| match l {
                        L::F(v) => crate::print::show(&tidy(&v)),
                        L::Inf => "inf".into(),
                        L::NInf => "-inf".into(),
                    };
                    return Err(format!(
                        "limit: the limit does not exist (from the left {}, from the right {}); use limit(f, x, a, left) or right",
                        show(l),
                        show(r)
                    ));
                }
            }
            if let Some(v) = assumed_limit(e, x, p) {
                return Ok(v);
            }
            Err("limit: can't find the limit".into())
        }
    }
}

fn is_inf_expr(e: &Expr) -> i32 {
    if *e == infinity(1) {
        1
    } else if *e == infinity(-1) {
        -1
    } else {
        0
    }
}

/// Limits at infinity that depend only on the signs of the parameters:
/// exp(-s t) -> 0 for s > 0. Tried with sample values that obey the
/// assumptions; used only when every sample gives 0, or every one the same infinity.
/// polynomial in x, or bounded (sin, cos of anything), or free of x
fn tame(f: &Expr, x: &str) -> bool {
    if !f.contains_sym(x) || is_poly(f, x) {
        return true;
    }
    match f {
        Func(Func::Sin | Func::Cos, _) => true,
        Add(v) | Mul(v) => v.iter().all(|g| tame(g, x)),
        Pow(b, k) => tame(b, x) && k.num().is_some_and(|n| n.is_integer() && !n.is_negative()),
        _ => false,
    }
}

fn assumed_limit(e: &Expr, x: &str, p: &Point) -> Option<Expr> {
    if !matches!(p, Point::PosInf | Point::NegInf) {
        return None;
    }
    // a decaying exponential times polynomial or bounded factors -> 0
    if let Mul(v) = e {
        let (ex, rest): (Vec<Expr>, Vec<Expr>) = v
            .iter()
            .cloned()
            .partition(|f| matches!(f, Pow(b, _) if **b == Expr::Const(Const::E)));
        if !ex.is_empty() && rest.iter().all(|f| tame(f, x)) {
            let u = add(ex
                .iter()
                .map(|f| match f {
                    Pow(_, u) => (**u).clone(),
                    _ => unreachable!(),
                })
                .collect());
            if let Ok(l) = limit(&u, x, p) {
                if is_inf_expr(&l) < 0 {
                    return Some(Expr::zero());
                }
            }
        }
    }
    // constant factors and sums first: the limit of c*g is c times that of g
    match e {
        Mul(v) => {
            let (c, rest): (Vec<Expr>, Vec<Expr>) =
                v.iter().cloned().partition(|f| !f.contains_sym(x));
            if !c.is_empty() && !rest.is_empty() {
                let c = mul(c);
                let l = limit(&mul(rest), x, p).ok()?;
                return match is_inf_expr(&l) {
                    0 => Some(simplify(&mul2(c, l))),
                    k => crate::assume::sign(&c)
                        .filter(|s| *s != 0)
                        .map(|s| infinity(s * k)),
                };
            }
        }
        Add(v) => {
            let mut out = vec![];
            for t in v {
                let l = limit(t, x, p).ok()?;
                if is_inf_expr(&l) != 0 {
                    return None;
                }
                out.push(l);
            }
            return Some(simplify(&add(out)));
        }
        _ => {}
    }
    let mut seen: Option<i32> = None;
    let mut finite: Option<Expr> = None;
    for sample in crate::assume::samples(e, x)? {
        let mut f = e.clone();
        for (n, v) in &sample {
            f = subst(&f, n, v);
        }
        let k = match lim_top(&simplify(&f), x, p)? {
            L::F(v) if is_zero(&v) => 0,
            L::Inf => 1,
            L::NInf => -1,
            // the same number for every sample: erf(sqrt(a) x) -> 1
            L::F(v) if v.symbols().is_empty() => {
                let v = tidy(&v);
                if finite
                    .as_ref()
                    .is_some_and(|f| !is_zero(&sub(f.clone(), v.clone())))
                {
                    return None;
                }
                finite = Some(v);
                2
            }
            _ => return None,
        };
        if seen.is_some_and(|s| s != k) {
            return None;
        }
        seen = Some(k);
    }
    Some(match seen? {
        0 => Expr::zero(),
        2 => finite?,
        k => infinity(k),
    })
}

// ---------- Taylor series ----------

pub fn taylor(e: &Expr, x: &str, a: &Expr, n: usize) -> R<Expr> {
    let xv = Expr::sym(x);
    let dx = if a.is_zero() { xv } else { sub(xv, a.clone()) };
    let mut d = e.clone();
    let mut terms = vec![];
    let mut fact: i128 = 1;
    for k in 0..=n {
        if k > 0 {
            d = simplify(&deriv(&d, x));
            fact = fact
                .checked_mul(k as i128)
                .ok_or("taylor: order too high")?;
        }
        let c = match subst_ok(&d, x, a) {
            Some(v) => v,
            None => limit(&d, x, &Point::At(a.clone(), Side::Both)).map_err(|_| {
                format!(
                    "taylor: the function has no Taylor series at {} = {}",
                    x,
                    crate::print::show(a)
                )
            })?,
        };
        if c.symbols().iter().any(|s| s == "inf") {
            return Err(format!(
                "taylor: the function has no Taylor series at {} = {}",
                x,
                crate::print::show(a)
            ));
        }
        terms.push(mul(vec![
            tidy(&c),
            pow(int(fact), int(-1)),
            pow(dx.clone(), int(k as i128)),
        ]));
    }
    Ok(add(terms))
}

/// substitute, unless that divides by zero or takes log(0)
fn subst_ok(e: &Expr, x: &str, a: &Expr) -> Option<Expr> {
    if singular_at(e, x, a) {
        return None;
    }
    let v = subst(e, x, a);
    if bad(&v) {
        return None;
    }
    let s = simplify(&v);
    if bad(&s) {
        return None;
    }
    if s.symbols().is_empty() && !numeric::value(&s).is_finite() && !s.is_number() {
        // i or a complex value is fine; NaN from 0/0 is not
        if !crate::print::show(&s).contains('i') {
            return None;
        }
    }
    Some(s)
}

/// a division by zero or log(0) somewhere in e at x = a
fn singular_at(e: &Expr, x: &str, a: &Expr) -> bool {
    if !e.contains_sym(x) {
        return false;
    }
    match e {
        Pow(b, p) if p.num().is_some_and(|n| n.is_negative()) && is_zero(&subst(b, x, a)) => true,
        Func(Func::Log, u) if is_zero(&subst(u, x, a)) => true,
        Pow(b, p) => singular_at(b, x, a) || singular_at(p, x, a),
        Func(_, u) => singular_at(u, x, a),
        Add(v) | Mul(v) => v.iter().any(|t| singular_at(t, x, a)),
        _ => false,
    }
}

fn bad(e: &Expr) -> bool {
    match e {
        Pow(b, p) => (is_zero(b) && p.num().is_none_or(|n| n.is_negative())) || bad(b) || bad(p),
        Func(Func::Log, a) => is_zero(a) || bad(a),
        Func(_, a) => bad(a),
        Add(v) | Mul(v) => v.iter().any(bad),
        _ => false,
    }
}

// ---------- integration ----------

/// (slope, intercept) when u = a*x + b with a free of x and nonzero
fn linear(u: &Expr, x: &str) -> Option<(Expr, Expr)> {
    let c = poly_coeffs(u, x)?;
    if c.len() != 2 || is_zero(&c[1]) {
        return None;
    }
    Some((c[1].clone(), c[0].clone()))
}

/// antiderivative of f(u) with respect to u
fn table_func(f: Func, u: Expr) -> Option<Expr> {
    let u2p1 = add2(pow(u.clone(), int(2)), Expr::one());
    let one_m_u2 = sub(Expr::one(), pow(u.clone(), int(2)));
    Some(match f {
        Func::Sin => neg(func(Func::Cos, u)),
        Func::Cos => func(Func::Sin, u),
        Func::Tan => neg(func(Func::Log, func(Func::Cos, u))),
        Func::Sinh => func(Func::Cosh, u),
        Func::Cosh => func(Func::Sinh, u),
        Func::Tanh => func(Func::Log, func(Func::Cosh, u)),
        Func::Log => sub(mul2(u.clone(), func(Func::Log, u.clone())), u),
        Func::Atan => sub(
            mul2(u.clone(), func(Func::Atan, u.clone())),
            div(func(Func::Log, u2p1), int(2)),
        ),
        Func::Asin => add2(mul2(u.clone(), func(Func::Asin, u.clone())), sqrt(one_m_u2)),
        Func::Acos => sub(mul2(u.clone(), func(Func::Acos, u.clone())), sqrt(one_m_u2)),
        Func::Asinh => sub(mul2(u.clone(), func(Func::Asinh, u.clone())), sqrt(u2p1)),
        Func::Abs => div(mul2(u.clone(), func(Func::Abs, u)), int(2)),
        _ => return None,
    })
}

fn table(e: &Expr, x: &str) -> Option<Expr> {
    let xv = Expr::sym(x);
    match e {
        Sym(_) => Some(div(pow(xv, int(2)), int(2))),
        Func(f, u) => {
            let (a, _) = linear(u, x)?;
            Some(div(table_func(*f, (**u).clone())?, a))
        }
        Pow(b, p) if !p.contains_sym(x) => {
            if let Some((a, _)) = linear(b, x) {
                if p.num().is_some_and(|n| n.is_minus_one()) {
                    return Some(div(func(Func::Log, (**b).clone()), a));
                }
                let p1 = add2((**p).clone(), Expr::one());
                return Some(div(pow((**b).clone(), p1.clone()), mul2(p1, a)));
            }
            // 1/tan(u) = cot(u): log(sin(u)); 1/tanh(u): log(sinh(u))
            if let (Func(f @ (Func::Tan | Func::Tanh), u), true) =
                (&**b, p.num().is_some_and(|n| n.is_minus_one()))
            {
                if let Some((a, _)) = linear(u, x) {
                    let g = if *f == Func::Tan {
                        Func::Sin
                    } else {
                        Func::Sinh
                    };
                    return Some(div(func(Func::Log, func(g, (**u).clone())), a));
                }
            }
            // squares and reciprocal squares of trig functions of a linear argument
            if let (Func(f, u), Some(n)) = (&**b, p.num().and_then(|n| n.as_int())) {
                let (a, _) = linear(u, x)?;
                let u = (**u).clone();
                let r = match (f, n) {
                    (Func::Sin, 2) => sub(
                        div(u.clone(), int(2)),
                        div(func(Func::Sin, mul2(int(2), u)), int(4)),
                    ),
                    (Func::Cos, 2) => add2(
                        div(u.clone(), int(2)),
                        div(func(Func::Sin, mul2(int(2), u)), int(4)),
                    ),
                    (Func::Cos, -2) => func(Func::Tan, u),
                    (Func::Sin, -2) => neg(div(func(Func::Cos, u.clone()), func(Func::Sin, u))),
                    (Func::Cosh, -2) => func(Func::Tanh, u),
                    (Func::Sinh, 2) => sub(
                        div(func(Func::Sinh, mul2(int(2), u.clone())), int(4)),
                        div(u, int(2)),
                    ),
                    (Func::Cosh, 2) => add2(
                        div(func(Func::Sinh, mul2(int(2), u.clone())), int(4)),
                        div(u, int(2)),
                    ),
                    (Func::Tan, 2) => sub(func(Func::Tan, u.clone()), u),
                    _ => return None,
                };
                return Some(div(r, a));
            }
            // (c + s x^2)^(-1/2)
            if p.num()
                .is_some_and(|n| n.cmp_value(Number::rat(-1, 2).unwrap()).is_eq())
            {
                let c = poly_coeffs(b, x)?;
                if c.len() == 3 && is_zero(&c[1]) {
                    let (c0, s) = (numeric::value(&c[0]), numeric::value(&c[2]));
                    if c0 > 0.0 && s < 0.0 {
                        let k = rsqrt(&simplify(&div(neg(c[2].clone()), c[0].clone())));
                        return Some(div(func(Func::Asin, mul2(k, xv)), sqrt(neg(c[2].clone()))));
                    }
                    if c0 > 0.0 && s > 0.0 {
                        let k = rsqrt(&simplify(&div(c[2].clone(), c[0].clone())));
                        return Some(div(func(Func::Asinh, mul2(k, xv)), sqrt(c[2].clone())));
                    }
                }
            }
            None
        }
        Pow(b, p) if !b.contains_sym(x) => {
            let (a, _) = linear(p, x)?;
            if **b == Const(Const::E) {
                Some(div(e.clone(), a))
            } else {
                Some(div(e.clone(), mul2(a, func(Func::Log, (**b).clone()))))
            }
        }
        _ => None,
    }
}

/// replace every occurrence of `pat` in e by t
fn replace(e: &Expr, pat: &Expr, t: &Expr) -> Expr {
    if e == pat {
        return t.clone();
    }
    if let (Pow(b, p), Pow(pb, pp)) = (e, pat) {
        // x^4 with pattern x^2 is (x^2)^2
        if b == pb {
            if let (Some(a), Some(c)) = (p.num(), pp.num()) {
                if let Some(k) = a.div(c) {
                    if k.is_integer() && k.is_exact() {
                        return pow(t.clone(), Num(k));
                    }
                }
            }
        }
    }
    e.map_children(&mut |c| replace(c, pat, t))
}

/// candidate inner functions u for the substitution rule
fn inner_candidates(e: &Expr, x: &str, out: &mut Vec<Expr>) {
    match e {
        Func(_, u) => {
            out.push(e.clone());
            out.push((**u).clone());
            inner_candidates(u, x, out);
        }
        Pow(b, p) if !p.contains_sym(x) => {
            out.push((**b).clone());
            if !is_x(b, x) {
                out.push(e.clone());
            }
            inner_candidates(b, x, out);
        }
        Pow(_, p) => {
            out.push((**p).clone());
            inner_candidates(p, x, out);
        }
        Mul(f) | Add(f) => {
            for g in f {
                inner_candidates(g, x, out);
            }
        }
        Apply(_, a) => {
            out.push(e.clone());
            for g in a {
                if g.contains_sym(x) {
                    out.push(g.clone());
                    inner_candidates(g, x, out);
                }
            }
        }
        _ => {}
    }
}

/// x = sin t for an integrand in asin(x) (and the same for acos, atan, asinh, acosh,
/// atanh): e^asin(x) becomes e^t cos(t)
/// a variable name the user can't type, different from x (nested substitutions)
fn fresh_t(x: &str, depth: usize) -> String {
    let t = format!("{}{}", T, depth);
    if t == x {
        format!("{}{}_", T, depth)
    } else {
        t
    }
}

fn inverse_substitution(e: &Expr, x: &str, depth: usize) -> Option<Expr> {
    let mut cands = vec![];
    inner_candidates(e, x, &mut cands);
    let tn = fresh_t(x, depth);
    let t = tn.as_str();
    let tv = Expr::sym(t);
    for u in cands {
        let Func(f, a) = &u else { continue };
        if !is_x(a, x) {
            continue;
        }
        let g = match f {
            Func::Asin => Func::Sin,
            Func::Acos => Func::Cos,
            Func::Atan => Func::Tan,
            Func::Asinh => Func::Sinh,
            Func::Acosh => Func::Cosh,
            Func::Atanh => Func::Tanh,
            _ => continue,
        };
        let xt = func(g, tv.clone());
        let body = subst(&replace(e, &u, &tv), x, &xt);
        let h = simplify(&mul2(body, deriv(&xt, t)));
        if h.contains_sym(x) {
            continue;
        }
        if let Some(r) = integ(&h, t, depth + 1).or_else(|| {
            integ(
                &calc::expand(&crate::extra_cmd::trig_reduce(&h)),
                t,
                depth + 1,
            )
        }) {
            return Some(subst(&r, t, &u));
        }
    }
    None
}

const T: &str = "\u{1d461}"; // a variable name the user can't type

fn substitution(e: &Expr, x: &str, depth: usize) -> Option<Expr> {
    let mut cands = vec![];
    inner_candidates(e, x, &mut cands);
    // u = x^2 or x^3 when x appears in higher powers: x/sqrt(x^4 + 1)
    for m in 2..=3 {
        cands.push(pow(Expr::sym(x), int(m)));
    }
    let mut seen: Vec<Expr> = vec![];
    let tn = fresh_t(x, depth);
    let t = tn.as_str();
    for u in cands {
        if is_x(&u, x) || !u.contains_sym(x) || seen.contains(&u) || linear(&u, x).is_some() {
            continue;
        }
        seen.push(u.clone());
        let du = deriv(&u, x);
        if du.is_zero() {
            continue;
        }
        let ratio = simplify(&div(e.clone(), du.clone()));
        let tv = Expr::sym(t);
        let g = replace(&ratio, &u, &tv);
        let g = if g.contains_sym(x) {
            replace(&simplify(&calc::expand(&ratio)), &u, &tv)
        } else {
            g
        };
        // e^(e^x)/e^x simplifies to e^(e^x - x), which hides u = e^x: divide factor by factor
        let g = if g.contains_sym(x)
            && crate::print::show(e).len() <= if has_exp(e) { 120 } else { 60 }
        {
            simplify(&div(replace(e, &u, &tv), replace(&du, &u, &tv)))
        } else {
            g
        };
        // sin(2 y) next to u = sin(y): double angles written out
        // (only for short integrands: written out, a multiple angle such as 6 x grows fast)
        let g = if g.contains_sym(x)
            && matches!(u, Func(Func::Sin | Func::Cos | Func::Sinh | Func::Cosh, _))
            && crate::print::show(&ratio).len() <= 80
        {
            replace(&simplify(&crate::extra_cmd::trig_expand(&ratio)), &u, &tv)
        } else {
            g
        };
        if g.contains_sym(x) {
            continue;
        }
        if let Some(r) = integ(&g, t, depth + 1) {
            return Some(subst(&r, t, &u));
        }
    }
    if depth <= 4 {
        if let Some(r) = exp_substitution(e, x, depth) {
            return Some(r);
        }
        return inverse_substitution(e, x, depth);
    }
    None
}

/// t = e^(a x) when every x sits in powers of e^(a x): e^x sqrt(1 + e^(2 x)) becomes
/// sqrt(1 + t^2)
fn exp_substitution(e: &Expr, x: &str, depth: usize) -> Option<Expr> {
    let mut a = None;
    fn find(e: &Expr, x: &str, a: &mut Option<Expr>) {
        if let Pow(b, p) = e {
            if **b == Const(Const::E) {
                if let Some((k, _)) = linear(p, x) {
                    if a.is_none() {
                        *a = Some(k);
                    }
                }
            }
        }
        e.map_children(&mut |c| {
            find(c, x, a);
            c.clone()
        });
    }
    find(e, x, &mut a);
    let a = a?;
    let tn = fresh_t(x, depth);
    let t = tn.as_str();
    let tv = Expr::sym(t);
    let xt = div(func(Func::Log, tv.clone()), a.clone());
    let g = simplify(&div(subst(e, x, &xt), mul2(a.clone(), tv)));
    if g.contains_sym(x) || contains(&g, &|t| matches!(t, Func(Func::Log, _))) {
        return None;
    }
    let r = integ(&g, t, depth + 1)?;
    Some(subst(&r, t, &exp(mul2(a, Expr::sym(x)))))
}

/// The substitution a person would make for e dx: (u, the integrand in u, its
/// antiderivative in u), with u written as the symbol `u`
pub(crate) fn find_substitution(e: &Expr, x: &str) -> Option<(Expr, Expr, Expr)> {
    let mut cands = vec![];
    inner_candidates(e, x, &mut cands);
    let mut seen: Vec<Expr> = vec![];
    for u in cands {
        if is_x(&u, x) || !u.contains_sym(x) || seen.contains(&u) || linear(&u, x).is_some() {
            continue;
        }
        seen.push(u.clone());
        let du = deriv(&u, x);
        if du.is_zero() {
            continue;
        }
        let ratio = simplify(&div(e.clone(), du));
        let tv = Expr::sym(T);
        let mut g = replace(&ratio, &u, &tv);
        if g.contains_sym(x) {
            g = replace(&simplify(&calc::expand(&ratio)), &u, &tv);
        }
        if g.contains_sym(x) || g.contains_sym("u") {
            continue;
        }
        if let Some(r) = integ(&g, T, 1) {
            let uu = Expr::sym("u");
            return Some((u, simplify(&subst(&g, T, &uu)), tidy(&subst(&r, T, &uu))));
        }
    }
    None
}

/// Whether u is a*x + b
pub(crate) fn is_linear(u: &Expr, x: &str) -> bool {
    linear(u, x).is_some()
}

fn is_poly(e: &Expr, x: &str) -> bool {
    poly_coeffs(e, x).is_some()
}

/// a special function of an elementary argument whose derivative is elementary
/// (erf, the exponential, sine, cosine and log integrals, Fresnel integrals), so that
/// it can be the part to differentiate: x^2 erf(x), log(x) sinint(x)
fn elementary_derivative(f: &Expr) -> bool {
    matches!(f, Apply(name, a) if a.len() == 1 && matches!(name.as_str(),
        "erf" | "erfc" | "erfi" | "expint" | "sinint" | "cosint" | "sinhint" | "coshint" | "logint" | "fresnels" | "fresnelc"))
}

/// integration by parts for polynomial * (exp, sin, cos, ...) and polynomial * (log, atan, ...)
fn parts(e: &Expr, x: &str, depth: usize) -> Option<Expr> {
    let fs = match e {
        Mul(f) => f.clone(),
        Pow(..) | Func(..) | Apply(..) => vec![e.clone()],
        _ => return None,
    };
    if fs.len() == 2 {
        if let Some(r) = exp_trig(&fs[0], &fs[1], x).or_else(|| exp_trig(&fs[1], &fs[0], x)) {
            return Some(r);
        }
    }
    // x^c (c not -1) next to a logarithm also goes by parts: log(x)/x^2
    let power = |f: &Expr| matches!(f, Pow(b, c) if is_x(b, x) && !c.contains_sym(x) && !c.num().is_some_and(|k| k.is_minus_one()));
    let (polys, others): (Vec<Expr>, Vec<Expr>) =
        fs.into_iter().partition(|f| is_poly(f, x) || power(f));
    if others.len() != 1 {
        return liate(e, x, depth);
    }
    let g = &others[0];
    let inverse_fn = |f: &Expr| {
        matches!(
            f,
            Func(
                Func::Log
                    | Func::Atan
                    | Func::Asin
                    | Func::Acos
                    | Func::Asinh
                    | Func::Acosh
                    | Func::Atanh,
                _
            )
        ) || elementary_derivative(f)
    };
    // log(x)^n and atan(x)^n with a whole n > 0 go by parts too: d/dx lowers the power
    let log_like = inverse_fn(g)
        || matches!(g, Pow(b, n) if inverse_fn(b) && n.num().is_some_and(|k| k.is_integer() && !k.is_negative()));
    if polys.is_empty() && !log_like {
        return liate(e, x, depth);
    }
    let p = if polys.is_empty() {
        Expr::one()
    } else {
        mul(polys)
    };
    if !log_like && !is_poly(&p, x) {
        return None;
    }
    if log_like {
        let pi = integ(&p, x, depth + 1)?;
        let rest = simplify(&mul2(pi.clone(), deriv(g, x)));
        let ri = integ(&calc::expand(&rest), x, depth + 1).or_else(|| {
            // a log of a sum with a square root: rationalize its derivative first
            integ(
                &calc::expand(&crate::introot::conj_rationalize(&rest, x)?),
                x,
                depth + 1,
            )
        })?;
        Some(sub(mul2(pi, g.clone()), ri))
    } else {
        let gi = integ(g, x, depth + 1)?;
        let rest = calc::expand(&mul2(deriv(&p, x), gi.clone()));
        let ri = if rest.is_zero() {
            Expr::zero()
        } else {
            integ(&rest, x, depth + 1)?
        };
        Some(sub(mul2(p, gi), ri))
    }
}

/// by parts with an inverse function (log, atan, asin, ...) as the part to
/// differentiate and anything integrable as the rest: x^2 asin(x), asin(x)^2
fn liate(e: &Expr, x: &str, depth: usize) -> Option<Expr> {
    if depth > 6 {
        return None;
    }
    // steps and impulses have their own rules (heaviside(x - a) (x - a)^n forms)
    if contains(
        e,
        &|t| matches!(t, Apply(f, _) if f == "heaviside" || f == "dirac" || f == "sign"),
    ) {
        return None;
    }
    let fs = match e {
        Mul(f) => f.clone(),
        o => vec![o.clone()],
    };
    let inverse_fn = |f: &Expr| {
        matches!(
            f,
            Func(Func::Log | Func::Atan | Func::Asin | Func::Acos | Func::Asinh | Func::Acosh | Func::Atanh, u)
                if u.contains_sym(x)
        ) || (elementary_derivative(f) && f.contains_sym(x))
    };
    let is_inv = |f: &Expr| {
        inverse_fn(f)
            || matches!(f, Pow(b, n) if inverse_fn(b) && n.num().is_some_and(|k| k.is_integer() && !k.is_negative()))
    };
    for i in 0..fs.len() {
        if !is_inv(&fs[i]) {
            continue;
        }
        let g = fs[i].clone();
        let rest = mul(fs
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, f)| f.clone())
            .collect());
        if rest.is_one() {
            continue;
        }
        let Some(v) = integ(&rest, x, depth + 2) else {
            continue;
        };
        let w = simplify(&mul2(v.clone(), deriv(&g, x)));
        if let Some(r) = integ(&w, x, depth + 2)
            .or_else(|| integ(&calc::expand(&w), x, depth + 2))
            .or_else(|| {
                integ(
                    &calc::expand(&crate::introot::conj_rationalize(&w, x)?),
                    x,
                    depth + 2,
                )
            })
        {
            return Some(sub(mul2(v, g), r));
        }
    }
    // a polynomial times anything with a known antiderivative: x/cos(x)^2
    let (polys, others): (Vec<Expr>, Vec<Expr>) = fs.into_iter().partition(|f| is_poly(f, x));
    if polys.is_empty() || others.is_empty() {
        return None;
    }
    let p = mul(polys);
    if poly_coeffs(&p, x).is_none_or(|c| c.len() < 2 || c.len() > 4) {
        return None;
    }
    let g = mul(others);
    let gi = integ(&g, x, depth + 2)?;
    let rest = simplify(&mul2(deriv(&p, x), gi.clone()));
    let ri = integ(&rest, x, depth + 2).or_else(|| integ(&calc::expand(&rest), x, depth + 2))?;
    Some(sub(mul2(p, gi), ri))
}

/// e^(a x + c) sin(b x + d) and cos: the integral that comes back to itself under parts
fn exp_trig(ex: &Expr, tr: &Expr, x: &str) -> Option<Expr> {
    let Pow(base, p) = ex else { return None };
    if **base != Const(Const::E) {
        return None;
    }
    let (a, _) = linear(p, x)?;
    let Func(f @ (Func::Sin | Func::Cos), u) = tr else {
        return None;
    };
    let (b, _) = linear(u, x)?;
    let s = func(Func::Sin, (**u).clone());
    let c = func(Func::Cos, (**u).clone());
    let k = add2(pow(a.clone(), int(2)), pow(b.clone(), int(2)));
    let inner = if *f == Func::Sin {
        sub(mul2(a, s), mul2(b, c))
    } else {
        add2(mul2(a, c), mul2(b, s))
    };
    Some(div(mul2(ex.clone(), inner), k))
}

fn integ(e: &Expr, x: &str, depth: usize) -> Option<Expr> {
    if depth > 12 {
        return None;
    }
    if !e.contains_sym(x) {
        return Some(mul2(e.clone(), Expr::sym(x)));
    }
    match e {
        Add(ts) => {
            let mut out = vec![];
            let mut ok = true;
            for t in ts {
                match integ(t, x, depth + 1) {
                    Some(r) => out.push(r),
                    None => {
                        ok = false;
                        break;
                    }
                }
            }
            if ok {
                return Some(add(out));
            }
        }
        Mul(fs) => {
            let (c, v): (Vec<Expr>, Vec<Expr>) =
                fs.iter().cloned().partition(|f| !f.contains_sym(x));
            if !c.is_empty() {
                return integ(&mul(v), x, depth + 1).map(|r| mul2(mul(c), r));
            }
        }
        _ => {}
    }
    if let Some(r) = table(e, x) {
        return Some(r);
    }
    if let Some(r) = crate::intmore::special(e, x) {
        return Some(r);
    }
    if let Some(r) = gaussian(e, x) {
        return Some(r);
    }
    if let Some(r) = crate::ratint::integrate_rational(e, x) {
        return Some(r);
    }
    if depth <= 8 {
        if let Some(r) =
            crate::introot::even_root(e, x, &|g: &Expr, v: &str| integ(g, v, depth + 2))
        {
            return Some(r);
        }
    }
    if let Some(r) = substitution(e, x, depth) {
        return Some(r);
    }
    if let Some(r) = parts(e, x, depth) {
        return Some(r);
    }
    if let Some(r) = liate(e, x, depth) {
        return Some(r);
    }
    {
        let inner = |g: &Expr, v: &str| {
            integ(g, v, depth + 2).or_else(|| {
                let h = crate::extra_cmd::trig_reduce(g);
                if h == *g {
                    None
                } else {
                    integ(&calc::expand(&h), v, depth + 2)
                }
            })
        };
        if let Some(r) = crate::intmore::special_power(e, x, &inner) {
            return Some(r);
        }
        if let Some(r) = crate::intmore::exp_rational(e, x, &inner) {
            return Some(r);
        }
        if depth <= 6 {
            if let Some(r) = crate::intmore::sym_quadratic(e, x) {
                return Some(r);
            }
        }
        if depth <= 3 {
            if let Some(r) = crate::intmore::rationalize(e, x, &inner)
                .or_else(|| crate::intmore::log_sub(e, x, &inner))
                .or_else(|| crate::intmore::tan_root(e, x, &inner))
                .or_else(|| crate::intmore::reciprocal_sub(e, x, &inner))
                .or_else(|| crate::intsub::root_quadratic_sub(e, x, &inner))
                .or_else(|| crate::intsub::euler_sub(e, x, &inner))
                .or_else(|| crate::int4::shapes(e, x, &inner))
            {
                return Some(r);
            }
        }
    }
    let ex = calc::expand(e);
    if ex != *e && matches!(ex, Add(_)) {
        return integ(&ex, x, depth + 1);
    }
    None
}

/// P(x) e^(a x^2 + b x + c) with a polynomial P: write the antiderivative as
/// R(x) e^q + k * (integral of e^q), where R' + R q' = P - k, and the last
/// integral is an error function (erf for a < 0, erfi for a > 0)
fn gaussian(e: &Expr, x: &str) -> Option<Expr> {
    let fs = match e {
        Mul(f) => f.clone(),
        o => vec![o.clone()],
    };
    let mut q = None;
    let mut poly = vec![];
    for f in fs {
        match &f {
            Pow(b, p) if **b == Const(Const::E) && p.contains_sym(x) => {
                if q.is_some() {
                    return None;
                }
                q = Some((**p).clone());
            }
            _ if is_poly(&f, x) => poly.push(f),
            _ => return None,
        }
    }
    let q = q?;
    let qc = poly_coeffs(&calc::expand(&q), x)?;
    if qc.len() != 3 || is_zero(&qc[2]) {
        return None;
    }
    let (c0, b, a) = (qc[0].clone(), qc[1].clone(), qc[2].clone());
    let av = numeric::value(&a);
    let negative = if av.is_finite() {
        av < 0.0
    } else {
        a.is_negative_term()
    };
    let p = poly_coeffs(&calc::expand(&mul(poly)), x)?;
    let n = p.len() - 1;
    // r_{m-1} = (p_m - b r_m - (m+1) r_{m+1}) / (2a), from the top down
    let mut r = vec![Expr::zero(); n + 2];
    for m in (1..=n).rev() {
        let t = sub(
            sub(p[m].clone(), mul2(b.clone(), r[m].clone())),
            mul2(int(m as i128 + 1), r[m + 1].clone()),
        );
        r[m - 1] = simplify(&div(t, mul2(int(2), a.clone())));
    }
    let k = simplify(&sub(
        p[0].clone(),
        add2(mul2(b.clone(), r[0].clone()), r[1].clone()),
    ));
    let xs = Expr::sym(x);
    let big_r = add((0..n)
        .map(|j| mul2(r[j].clone(), pow(xs.clone(), int(j as i128))))
        .collect());
    let eq = exp(q.clone());
    let mut out = mul2(big_r, eq);
    if !is_zero(&k) {
        // e^q = e^(c - b^2/(4a)) e^(a (x + b/(2a))^2)
        let shift = add2(xs.clone(), div(b.clone(), mul2(int(2), a.clone())));
        let konst = exp(sub(c0, div(pow(b, int(2)), mul2(int(4), a.clone()))));
        let (name, s2) = if negative {
            ("erf", neg(a))
        } else {
            ("erfi", a)
        };
        let base = mul(vec![
            div(
                mul2(sqrt(Const(Const::Pi)), rsqrt(&div(Expr::one(), s2.clone()))),
                int(2),
            ),
            konst,
            crate::special::apply(name, vec![mul2(rsqrt(&s2), shift)]),
        ]);
        out = add2(out, mul2(k, base));
    }
    Some(out)
}

/// sqrt with rationals written as sqrt(p q)/q, so sqrt(1/2) = sqrt(2)/2
pub fn rsqrt(e: &Expr) -> Expr {
    if let Some(n) = e
        .num()
        .filter(|n| n.is_exact() && !n.is_integer() && !n.is_negative())
    {
        if let (Some(p), Some(q)) = (n.numer(), n.denom()) {
            return div(sqrt(int(p * q)), int(q));
        }
    }
    sqrt(e.clone())
}

/// d/dx F equals f at sample points (other symbols get sample values too)
fn verify(f: &Expr, big_f: &Expr, x: &str) -> bool {
    let d = deriv(big_f, x);
    let mut names: Vec<String> = vec![x.to_string()];
    for s in f.symbols().into_iter().chain(big_f.symbols()) {
        if !names.contains(&s) {
            names.push(s);
        }
    }
    let nm: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
    let (cf, cd) = (numeric::compile(f, &nm), numeric::compile(&d, &nm));
    let mut good = 0;
    let xs = [0.37, 0.71, 1.13, 1.61, 2.3, 3.7, -0.43, -1.27, 0.09, 5.3];
    // a symbol assumed positive or negative is sampled on its side only: with y > 0,
    // y*asinh(a/y) + a*asinh(y/a) is an antiderivative of asinh(a/y) for y > 0 only
    let side = |n: &str| crate::assume::facts(n).sign.unwrap_or(0);
    for (k, &xv) in xs.iter().enumerate() {
        let xv: f64 = xv;
        let xv = match side(x) {
            1 => xv.abs(),
            -1 => -xv.abs(),
            _ => xv,
        };
        let mut v = vec![xv];
        for j in 1..names.len() {
            let t = 0.6 + 0.37 * ((j * 7 + k * 3) % 5) as f64;
            v.push(if side(&names[j]) == -1 { -t } else { t });
        }
        let (a, mut b) = (numeric::run(&cf, &v), numeric::run(&cd, &v));
        if a.is_finite() && !b.is_finite() {
            // a real integrand whose antiderivative is written with complex numbers
            // (polylog(2, i x)): compare at the same point in complex arithmetic
            let env: Vec<(&str, crate::cnum::C)> = nm
                .iter()
                .zip(&v)
                .map(|(n, x)| (*n, crate::cnum::C::new(*x, 0.0)))
                .collect();
            if let Some(c) = crate::cnum::ceval(&d, &env)
                .filter(|c| c.is_finite() && c.im.abs() <= 1e-8 * (1.0 + c.re.abs()))
            {
                b = c.re;
            }
        }
        if !a.is_finite() || !b.is_finite() {
            continue;
        }
        if (a - b).abs() > 1e-6 * (1.0 + a.abs()) {
            return false;
        }
        good += 1;
    }
    good >= 2
}

/// Symbolic antiderivative, checked; None if the rules don't find one
/// N(x)/((a1 x + b1)(a2 x + b2)...) with distinct linear factors and letters in the
/// coefficients, such as s/(r (r - s)): partial fractions by residues, a sum of logs
fn distinct_linear(f: &Expr, x: &str) -> Option<Expr> {
    let (n, d) = calc::num_den(&simplify(f));
    let factors = match &d {
        Mul(v) => v.clone(),
        o => vec![o.clone()],
    };
    let mut c = vec![];
    let mut lin: Vec<(Expr, Expr, Expr)> = vec![]; // (factor, a, root)
    for t in factors {
        if !t.contains_sym(x) {
            c.push(t);
            continue;
        }
        let k = poly_coeffs(&t, x)?;
        if k.len() != 2 || k[1].is_zero() {
            return None;
        }
        let root = simplify(&neg(div(k[0].clone(), k[1].clone())));
        lin.push((t, k[1].clone(), root));
    }
    if lin.len() < 2 || poly_coeffs(&n, x)?.len() > lin.len() {
        return None;
    }
    for i in 0..lin.len() {
        for j in 0..i {
            if is_zero(&simplify(&sub(lin[i].2.clone(), lin[j].2.clone()))) {
                return None;
            }
        }
    }
    let c = mul(c);
    let mut terms = vec![];
    for (i, (t, a, root)) in lin.iter().enumerate() {
        let others = mul(lin
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, (u, _, _))| subst(u, x, root))
            .collect());
        let coef = simplify(&div(
            subst(&n, x, root),
            mul(vec![c.clone(), a.clone(), others]),
        ));
        terms.push(mul2(coef, func(Func::Log, t.clone())));
    }
    Some(add(terms))
}

fn antiderivative_rules(f: &Expr, x: &str) -> Option<Expr> {
    // sqrt(e^w), (e^w)^(1/3): integrate e^(k w), then put (e^w)^k back
    let mut seen = vec![];
    let g = crate::intmore::exp_power_form(f, x, &mut seen);
    if g != *f {
        let r = antiderivative(&g, x)?;
        return Some(crate::intmore::exp_power_back(&r, &seen));
    }
    // heaviside, sign, abs and impulses of linear arguments (Macaulay terms)
    if crate::steps::has_steps(f, Some(x)) {
        if let Some(r) = crate::steps::antiderivative(f, x) {
            return Some(r);
        }
    }
    let r = match integ(f, x, 0) {
        Some(r) => r,
        None => {
            // products and powers of sines and cosines: reduce to sums first
            let g = crate::extra_cmd::trig_reduce(f);
            let reduced = if g == *f {
                None
            } else {
                integ(&calc::expand(&g), x, 0)
            };
            match reduced {
                Some(r) => r,
                None => {
                    // the substitutions that make the integrand rational:
                    // u = sin, cos or tan, and u = e^(a x) (sinh, cosh, tanh)
                    let inner = |g: &Expr, v: &str| {
                        integ(g, v, 1).or_else(|| {
                            let h = crate::extra_cmd::trig_reduce(g);
                            if h == *g {
                                None
                            } else {
                                integ(&calc::expand(&h), v, 1)
                            }
                        })
                    };
                    crate::intsub::trig_rational(f, x, &inner)
                        .or_else(|| crate::intsub::exp_rational(f, x, &inner))
                        .or_else(|| distinct_linear(f, x))?
                }
            }
        }
    };
    let r = log_exp_flat(&r);
    if !verify(f, &r, x) {
        return None;
    }
    Some(r)
}

thread_local! {
    static DEPTH: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

pub fn antiderivative(f: &Expr, x: &str) -> Option<Expr> {
    // the rewrites below call back in; a rewrite that keeps changing its own
    // output must not recurse without end
    let d = DEPTH.with(|d| d.get());
    if d > 40 {
        return None;
    }
    DEPTH.with(|c| c.set(d + 1));
    let r = antiderivative_in(f, x);
    DEPTH.with(|c| c.set(d));
    r
}

fn antiderivative_in(f: &Expr, x: &str) -> Option<Expr> {
    // Macaulay terms stay as the step rules write them
    if crate::steps::has_steps(f, Some(x)) {
        if let Some(r) = crate::steps::antiderivative(f, x) {
            return Some(r);
        }
    }
    if let Some(r) = risch_answer(f, x) {
        return Some(r);
    }
    let r = match antiderivative_rules(f, x) {
        Some(r) => r,
        None => {
            let r = crate::intmore::ansatz(f, x)?;
            if !verify(f, &r, x) {
                return None;
            }
            r
        }
    };
    let t = tidy(&r);
    Some(if verify(f, &t, x) { t } else { r })
}

/// the Risch algorithm's antiderivative, checked by differentiation
fn risch_answer(f: &Expr, x: &str) -> Option<Expr> {
    let crate::risch::Verdict::Elementary(r) = crate::risch::decide(f, x) else {
        return None;
    };
    let r = log_exp_flat(&r);
    if !verify(f, &r, x) {
        return None;
    }
    // the tidy form of the expanded sum (the form term-by-term rules give) or of
    // the answer as it came, whichever is shorter
    let a = tidy(&calc::expand(&r));
    let b = tidy(&r);
    let t = if crate::print::show(&a).len() <= crate::print::show(&b).len() {
        a
    } else {
        b
    };
    Some(if verify(f, &t, x) { t } else { r })
}

/// log(e^w) as w in an antiderivative: the two differ by 2*pi*i*k, a constant
/// wherever the antiderivative is continuous, so both have the same derivative.
/// (simplify keeps log(e^w) for a complex w, because as values they differ.)
fn log_exp_flat(e: &Expr) -> Expr {
    let e = e.map_children(&mut |c| log_exp_flat(c));
    if let Expr::Func(Func::Log, a) = &e {
        if let Expr::Pow(b, w) = &**a {
            if **b == Expr::Const(crate::expr::Const::E) {
                return (**w).clone();
            }
        }
    }
    e
}

/// Adaptive Gauss-Kronrod (7, 15) quadrature
#[allow(clippy::excessive_precision)]
pub fn quad(f: &dyn Fn(f64) -> f64, a: f64, b: f64) -> R<f64> {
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
    fn gk(f: &dyn Fn(f64) -> f64, a: f64, b: f64) -> (f64, f64) {
        let (c, h) = ((a + b) / 2.0, (b - a) / 2.0);
        let fc = f(c);
        let (mut k, mut g) = (fc * WK[7], fc * WG[3]);
        for i in 0..7 {
            let dx = h * XK[i];
            let s = f(c - dx) + f(c + dx);
            k += WK[i] * s;
            if i % 2 == 1 {
                g += WG[i / 2] * s;
            }
        }
        (k * h, ((k - g) * h).abs())
    }
    fn rec(
        f: &dyn Fn(f64) -> f64,
        a: f64,
        b: f64,
        tol: f64,
        depth: usize,
        evals: &mut usize,
    ) -> R<f64> {
        let (v, err) = gk(f, a, b);
        *evals += 1;
        if !v.is_finite() {
            return Err("the integrand is not finite on the interval".into());
        }
        if err <= tol.max(1e-15 * v.abs()) || depth > 40 || *evals > 20000 {
            if depth > 40 || *evals > 20000 {
                if err > 1e-6 * v.abs().max(1.0) {
                    return Err("the integral does not seem to converge".into());
                }
            }
            return Ok(v);
        }
        let m = (a + b) / 2.0;
        // the share of the tolerance stops halving near rounding level: at an integrable
        // singularity such as log(x^9 + 1) at x = -1 it would otherwise shrink faster than
        // the error and use up every evaluation
        let t = (tol / 2.0).max(1e-16);
        Ok(rec(f, a, m, t, depth + 1, evals)? + rec(f, m, b, t, depth + 1, evals)?)
    }
    // a first pass with a cap on the work: smooth integrands end here
    let capped = |f: &dyn Fn(f64) -> f64| -> (R<f64>, bool) {
        let mut evals = 0;
        let mut hit = false;
        let r = rec_capped(f, a, b, 1e-11, 0, &mut evals, &mut hit);
        (r, hit)
    };
    fn rec_capped(
        f: &dyn Fn(f64) -> f64,
        a: f64,
        b: f64,
        tol: f64,
        depth: usize,
        evals: &mut usize,
        hit: &mut bool,
    ) -> R<f64> {
        let (v, err) = gk(f, a, b);
        *evals += 1;
        if !v.is_finite() {
            return Err("the integrand is not finite on the interval".into());
        }
        if err <= tol.max(1e-15 * v.abs()) {
            return Ok(v);
        }
        if depth > 40 || *evals > 20000 {
            if err > 1e-13 * v.abs().max(1.0) {
                *hit = true;
            }
            return Ok(v);
        }
        let m = (a + b) / 2.0;
        let t = (tol / 2.0).max(1e-16);
        Ok(rec_capped(f, a, m, t, depth + 1, evals, hit)?
            + rec_capped(f, m, b, t, depth + 1, evals, hit)?)
    }
    let (r, hit) = capped(f);
    if !hit {
        return r;
    }
    // Gauss-Kronrod ran out of steps, usually at an integrable singularity at an
    // end (sqrt(tan(x)) at pi/2). The tanh-sinh rule crowds its points toward the
    // ends and converges fast there; take its value when two levels agree.
    if let Some(v) = tanh_sinh(f, a, b) {
        return Ok(v);
    }
    let mut evals = 0;
    rec(f, a, b, 1e-11, 0, &mut evals)
}

/// Double-exponential (tanh-sinh) quadrature on [a, b]; None unless successive
/// levels agree to about 1e-13 relative
pub fn tanh_sinh(f: &dyn Fn(f64) -> f64, a: f64, b: f64) -> Option<f64> {
    let half = (b - a) / 2.0;
    let hp = std::f64::consts::FRAC_PI_2;
    // sum over nodes t = k h, k odd at levels after the first
    let node = |t: f64| -> Option<f64> {
        let u = hp * t.sinh();
        // distance of the node from the nearer end, without cancellation
        let e = (-2.0 * u.abs()).exp();
        let gap = 2.0 * e / (1.0 + e); // 1 - tanh|u|
        let w = hp * t.cosh() * 4.0 * e / ((1.0 + e) * (1.0 + e)); // dtanh(u)/dt = sech^2(u) du/dt
        if gap * half.abs() < 1e-300 || w < 1e-300 {
            return Some(0.0);
        }
        let x = if u >= 0.0 {
            b - half * gap
        } else {
            a + half * gap
        };
        if x <= a || x >= b {
            return Some(0.0);
        }
        let v = f(x);
        if !v.is_finite() {
            return None;
        }
        Some(v * w)
    };
    let tmax = 4.0;
    let mut h = 0.5;
    let mut sum = node(0.0)?;
    let mut k = 1;
    while (k as f64) * h <= tmax {
        let t = k as f64 * h;
        sum += node(t)? + node(-t)?;
        k += 1;
    }
    let mut prev = sum * h * half;
    for _ in 0..9 {
        h /= 2.0;
        let mut k = 1;
        while (k as f64) * h <= tmax {
            let t = k as f64 * h;
            sum += node(t)? + node(-t)?;
            k += 2;
        }
        let cur = sum * h * half;
        if (cur - prev).abs() <= 1e-13 * cur.abs().max(1e-300) {
            return Some(cur);
        }
        prev = cur;
    }
    None
}

/// numeric integral, with infinite ends allowed
pub fn nintegrate(f: &Expr, x: &str, a: f64, b: f64) -> R<f64> {
    let c = numeric::compile(f, &[x]);
    let raw = |t: f64| numeric::run(&c, &[t]);
    // Toward an infinite end, a product such as exp(z)*normpdf(z) overflows to
    // inf*0 long after it has become negligible. Walk out along that end: if the
    // integrand has fallen below 1e-100 by the time it stops being a number, the
    // rest of the tail counts as 0. A growing integrand still fails.
    let cut = |dir: f64, from: f64| -> Option<f64> {
        let mut last = f64::INFINITY;
        let mut prev = from;
        let mut step = 1.0;
        while step < 1e7 {
            let t = from + dir * step;
            let v = raw(t);
            if !v.is_finite() {
                // from the last point where it was still a (tiny) number
                return (last < 1e-100).then_some(prev);
            }
            last = v.abs();
            prev = t;
            step *= 1.5;
        }
        None
    };
    let lo = if a.is_finite() {
        None
    } else {
        cut(-1.0, if b.is_finite() { b } else { 0.0 })
    };
    let hi = if b.is_finite() {
        None
    } else {
        cut(1.0, if a.is_finite() { a } else { 0.0 })
    };
    let g = |t: f64| {
        if lo.is_some_and(|l| t <= l) || hi.is_some_and(|h| t >= h) {
            return 0.0;
        }
        raw(t)
    };
    if a > b {
        return nintegrate(f, x, b, a).map(|v| -v);
    }
    match (a.is_finite(), b.is_finite()) {
        (true, true) => quad(&g, a, b),
        (true, false) => quad(
            &|t: f64| {
                let s = 1.0 - t;
                g(a + t / s) / (s * s)
            },
            0.0,
            1.0,
        ),
        (false, true) => quad(
            &|t: f64| {
                let s = 1.0 - t;
                g(b - t / s) / (s * s)
            },
            0.0,
            1.0,
        ),
        (false, false) => quad(
            &|t: f64| {
                let s = 1.0 - t * t;
                g(t / s) * (1.0 + t * t) / (s * s)
            },
            -1.0,
            1.0,
        ),
    }
}

// ---------- sums and integers ----------

pub fn factorial(n: i128) -> R<Expr> {
    if n < 0 {
        return Err("factorial needs a non-negative integer".into());
    }
    if n > 100_000 {
        return Err("factorial: at most factorial(100000), which already has 456574 digits".into());
    }
    Ok(Num(Number::from_bigint(range_product(0, n))))
}

/// (lo+1)(lo+2)...hi, and 1 when hi <= lo. Binary splitting: the halves are
/// multiplied recursively, so the big multiplications are between numbers of
/// similar size and 10000! takes milliseconds instead of minutes.
pub fn range_product(lo: i128, hi: i128) -> num_bigint::BigInt {
    use num_bigint::BigInt;
    if hi <= lo {
        return BigInt::from(1);
    }
    if hi - lo <= 16 {
        let mut acc = BigInt::from(lo + 1);
        for k in lo + 2..=hi {
            acc *= k;
        }
        return acc;
    }
    let mid = lo + (hi - lo) / 2;
    range_product(lo, mid) * range_product(mid, hi)
}

pub fn binomial(n: i128, k: i128) -> Expr {
    // a negative top: binomial(n, k) = n (n-1) ... (n-k+1)/k! = (-1)^k binomial(k-n-1, k)
    if n < 0 && k >= 0 {
        let b = binomial(k - n - 1, k);
        return if k % 2 == 0 { b } else { neg(b) };
    }
    if k < 0 || k > n {
        return Expr::zero();
    }
    let k = k.min(n - k);
    let mut acc = Number::one();
    for j in 0..k {
        acc = acc.mul(Number::int(n - j)).div(Number::int(j + 1)).unwrap();
    }
    Num(acc)
}

pub fn gcd_int(a: i128, b: i128) -> i128 {
    gcd(a, b)
}

/// whether e has a power of e in it
fn has_exp(e: &Expr) -> bool {
    match e {
        Pow(b, _) if **b == Const(Const::E) => true,
        _ => {
            let mut found = false;
            e.map_children(&mut |c| {
                found = found || has_exp(c);
                c.clone()
            });
            found
        }
    }
}

/// the roots of a t^n + b (n >= 5, exact a, b): one real n-th root times the n-th roots of
/// unity, which come in radicals from t^n - 1 = (t - 1)(t^(n-1) + ... + 1) when that
/// factors into pieces of degree 4 or less
fn binomial_roots(c: &[Number]) -> Option<Vec<Expr>> {
    let n = c.len() - 1;
    if n < 5 || c[1..n].iter().any(|x| !x.is_zero()) || c[0].is_zero() {
        return None;
    }
    let a = c[0].neg().div(&c[n])?; // t^n = a
    let neg_a = a.is_negative();
    if neg_a && n % 2 == 0 {
        return None;
    }
    let mut unity = vec![Number::int(-1)];
    unity.extend(std::iter::repeat_n(Number::zero(), n - 1));
    unity.push(Number::one());
    let ones: Vec<Expr> = unity.iter().cloned().map(Num).collect();
    let zs = poly_roots(&ones).ok()?;
    if zs.len() != n || zs.iter().any(calc::has_decimal) {
        return None;
    }
    let base = if neg_a {
        neg(pow(Num(a.neg()), rat(1, n as i128)))
    } else {
        pow(Num(a), rat(1, n as i128))
    };
    Some(
        zs.into_iter()
            .map(|z| simplify(&mul2(base.clone(), z)))
            .collect(),
    )
}

/// Exact rational coefficients, or None if one is not an exact number
pub fn exact_rats(c: &[Expr]) -> Option<Vec<num_rational::BigRational>> {
    use num_bigint::BigInt;
    use num_rational::BigRational;
    c.iter()
        .map(|e| match simplify(e) {
            Num(Number::Rat(a, b)) => Some(BigRational::new(BigInt::from(a), BigInt::from(b))),
            Num(Number::Big(r)) => Some((*r).clone()),
            _ => None,
        })
        .collect()
}

/// Long division of exact polynomials (coefficients lowest power first): (quotient,
/// remainder), None when b is zero
pub fn rat_divmod(
    a: &[num_rational::BigRational],
    b: &[num_rational::BigRational],
) -> Option<(
    Vec<num_rational::BigRational>,
    Vec<num_rational::BigRational>,
)> {
    use num_traits::Zero;
    let mut b = b.to_vec();
    while b.last().is_some_and(|c| c.is_zero()) {
        b.pop();
    }
    let lead = b.last()?.clone();
    let m = b.len() - 1;
    if let Some(qr) = int_divmod(a, &b) {
        return Some(qr);
    }
    let mut r = a.to_vec();
    let mut q = vec![num_rational::BigRational::zero(); r.len().saturating_sub(m).max(1)];
    let unit = lead == num_rational::BigRational::from_integer(1.into());
    while r.len() > m {
        let top = r.pop().unwrap();
        if top.is_zero() {
            continue;
        }
        let k = r.len() - m;
        let c = if unit { top } else { &top / &lead };
        for j in 0..m {
            if !b[j].is_zero() {
                r[k + j] -= &c * &b[j];
            }
        }
        q[k] = c;
    }
    while r.last().is_some_and(|c| c.is_zero()) {
        r.pop();
    }
    Some((q, r))
}

/// Polynomial in x from exact coefficients, lowest power first
pub fn rat_poly_expr(c: &[num_rational::BigRational], x: &str) -> Expr {
    use num_traits::Zero;
    let xs = Expr::sym(x);
    add(c
        .iter()
        .enumerate()
        .filter(|(_, v)| !v.is_zero())
        .map(|(k, v)| {
            mul2(
                Num(Number::from_big(v.clone())),
                pow(xs.clone(), Expr::int(k as i128)),
            )
        })
        .collect())
}

/// rat_divmod for whole-number coefficients and a divisor with leading coefficient +-1,
/// in i128 while nothing overflows
fn int_divmod(
    a: &[num_rational::BigRational],
    b: &[num_rational::BigRational],
) -> Option<(
    Vec<num_rational::BigRational>,
    Vec<num_rational::BigRational>,
)> {
    use num_traits::ToPrimitive;
    let ints = |v: &[num_rational::BigRational]| -> Option<Vec<i128>> {
        v.iter()
            .map(|c| {
                if c.is_integer() {
                    c.to_integer().to_i128()
                } else {
                    None
                }
            })
            .collect()
    };
    let (mut r, b) = (ints(a)?, ints(b)?);
    let m = b.len() - 1;
    let lead = b[m];
    if lead != 1 && lead != -1 {
        return None;
    }
    let mut q = vec![0i128; r.len().saturating_sub(m).max(1)];
    while r.len() > m {
        let top = r.pop().unwrap();
        if top == 0 {
            continue;
        }
        let k = r.len() - m;
        let c = top * lead;
        for j in 0..m {
            if b[j] != 0 {
                r[k + j] = r[k + j].checked_sub(c.checked_mul(b[j])?)?;
            }
        }
        q[k] = c;
    }
    while r.last() == Some(&0) {
        r.pop();
    }
    let back = |v: Vec<i128>| {
        v.into_iter()
            .map(|c| num_rational::BigRational::from_integer(c.into()))
            .collect()
    };
    Some((back(q), back(r)))
}
