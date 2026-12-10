//! Rational functions of y and one square root sqrt(s y^2 + c) of an even quadratic,
//! with letters in the coefficients: the integrands that iterated integrals of 1/r over
//! segments, rectangles and boxes produce (the partial inductance and potential
//! integrals of circuit models). Integrating asinh(a/sqrt(d^2 + y^2)) by parts leaves
//! y^2/((d^2 + y^2) sqrt(a^2 + d^2 + y^2)), for instance.
//!
//! With w = sqrt(q), the integrand is (A + B w)/(C + D w) for polynomials A, B, C, D in
//! y; times the conjugate it is P0/E + P1 w/E. The first part is rational. The second
//! is R(y)/w with R = P1 q/E, split into its even and odd parts in y:
//!
//! * odd: y S(y^2)/w with u = w, y dy = u du/s, a rational integral in u;
//! * even: T(y^2)/w, partial fractions in t = y^2 with roots taken from the factors,
//!   then y^(2k)/w by the reduction formula and 1/((y^2 + e) w) as an atan or atanh
//!   of y sqrt(c - s e)/(sqrt(e) w).

use crate::assume;
use crate::build::*;
use crate::calc::{self, simplify, subst};
use crate::cas;
use crate::expr::{Expr, Func};
use crate::numeric;
use Expr::*;

fn int(n: i128) -> Expr {
    Expr::int(n)
}

const W: &str = "\u{1d464}"; // names the user can't type
const T: &str = "\u{1d461}";

fn half_odd(k: &Expr) -> Option<i128> {
    let n = k.num()?;
    if !n.is_exact() || n.is_integer() {
        return None;
    }
    if n.denom()? != 2 {
        return None;
    }
    Some(n.numer()?)
}

/// the one quadratic under a square root, as (q, [c, 0, s])
fn find_root(e: &Expr, x: &str, found: &mut Option<Expr>) -> bool {
    match e {
        Pow(b, k) if b.contains_sym(x) => {
            if half_odd(k).is_some() {
                match found {
                    Some(q) if q != &**b => return false,
                    Some(_) => {}
                    None => *found = Some((**b).clone()),
                }
                return true;
            }
            if k.contains_sym(x) || !k.num().is_some_and(|n| n.is_integer()) {
                return false;
            }
            find_root(b, x, found)
        }
        Pow(b, k) => !k.contains_sym(x) || find_root(b, x, found),
        Add(v) | Mul(v) => v.iter().all(|t| find_root(t, x, found)),
        Func(..) | Apply(..) => !e.contains_sym(x),
        _ => true,
    }
}

/// q^(m/2) as w^m
fn put_w(e: &Expr, q: &Expr) -> Expr {
    if let Pow(b, k) = e {
        if &**b == q {
            if let Some(m) = half_odd(k) {
                return pow(Expr::sym(W), int(m));
            }
        }
    }
    e.map_children(&mut |c| put_w(c, q))
}

/// w^(-k) left in a numerator or denominator
fn has_neg_w(e: &Expr) -> bool {
    match e {
        Pow(b, k) if matches!(&**b, Sym(n) if n == W) => k.num().is_some_and(|n| n.is_negative()),
        Add(v) | Mul(v) => v.iter().any(has_neg_w),
        Pow(b, _) => has_neg_w(b),
        _ => false,
    }
}

/// num/den with no negative powers of w: multiply both by w until none is left
fn clear_w(num: Expr, den: Expr) -> Option<(Expr, Expr)> {
    let (mut n, mut d) = (calc::expand(&num), calc::expand(&den));
    for _ in 0..4 {
        if !has_neg_w(&n) && !has_neg_w(&d) {
            return Some((n, d));
        }
        let w = Expr::sym(W);
        n = calc::expand(&mul2(n, w.clone()));
        d = calc::expand(&mul2(d, w));
    }
    None
}

/// a polynomial in w reduced by w^2 = q: (part without w, coefficient of w)
fn reduce_w(p: &Expr, q: &Expr) -> Option<(Expr, Expr)> {
    let c = cas::poly_coeffs(p, W)?;
    let (mut even, mut odd) = (vec![], vec![]);
    for (k, ck) in c.into_iter().enumerate() {
        let qk = pow(q.clone(), int((k / 2) as i128));
        if k % 2 == 0 {
            even.push(mul2(ck, qk));
        } else {
            odd.push(mul2(ck, qk));
        }
    }
    Some((add(even), add(odd)))
}

fn sign_of(e: &Expr) -> Option<i32> {
    let v = numeric::value(e);
    if v.is_finite() {
        return Some(if v > 0.0 {
            1
        } else if v < 0.0 {
            -1
        } else {
            0
        });
    }
    assume::sign(e)
}

/// ∫ y^(2k)/sqrt(s y^2 + c) dy by the reduction formula
fn power_over_root(k: usize, s: &Expr, c: &Expr, x: &str) -> Option<Expr> {
    let y = Expr::sym(x);
    let w = sqrt(add2(mul2(s.clone(), pow(y.clone(), int(2))), c.clone()));
    let mut i = match sign_of(s)? {
        1 => match sign_of(c) {
            Some(1) => div(
                func(
                    Func::Asinh,
                    div(mul2(cas::rsqrt(s), y.clone()), cas::rsqrt(c)),
                ),
                cas::rsqrt(s),
            ),
            _ => div(
                func(Func::Log, add2(mul2(cas::rsqrt(s), y.clone()), w.clone())),
                cas::rsqrt(s),
            ),
        },
        -1 if sign_of(c) == Some(1) => {
            let ms = simplify(&neg(s.clone()));
            div(
                func(
                    Func::Asin,
                    div(mul2(cas::rsqrt(&ms), y.clone()), cas::rsqrt(c)),
                ),
                cas::rsqrt(&ms),
            )
        }
        _ => return None,
    };
    for j in 1..=k {
        let j2 = int(2 * j as i128);
        let first = div(
            mul2(pow(y.clone(), int(2 * j as i128 - 1)), w.clone()),
            mul2(j2.clone(), s.clone()),
        );
        let second = div(
            mul(vec![int(2 * j as i128 - 1), c.clone(), i]),
            mul2(j2, s.clone()),
        );
        i = sub(first, second);
    }
    Some(i)
}

/// ∫ 1/((y^2 + e) sqrt(s y^2 + c)) dy for e > 0 (or e = 0)
fn over_quadratic(e: &Expr, s: &Expr, c: &Expr, x: &str) -> Option<Expr> {
    let y = Expr::sym(x);
    let q = add2(mul2(s.clone(), pow(y.clone(), int(2))), c.clone());
    let w = sqrt(q);
    if calc::simplify(e).is_zero() {
        // 1/(y^2 sqrt(s y^2 + c)) = d/dy (-sqrt(s y^2 + c)/(c y))
        if sign_of(c).is_some_and(|v| v != 0) {
            return Some(neg(div(w, mul2(c.clone(), y))));
        }
        return None;
    }
    if sign_of(e)? != 1 {
        return None;
    }
    let g = simplify(&sub(c.clone(), mul2(s.clone(), e.clone())));
    let se = cas::rsqrt(e);
    match sign_of(&g)? {
        1 => {
            let sg = cas::rsqrt(&g);
            Some(div(
                func(Func::Atan, div(mul2(sg.clone(), y), mul2(se.clone(), w))),
                mul2(se, sg),
            ))
        }
        -1 => {
            let sg = cas::rsqrt(&simplify(&neg(g)));
            Some(div(
                func(Func::Atanh, div(mul2(sg.clone(), y), mul2(se.clone(), w))),
                mul2(se, sg),
            ))
        }
        _ => None,
    }
}

/// the roots in t = y^2 of a denominator, from its factors: (leading factor, roots);
/// None unless every factor is a constant, y^2, or linear in y^2 and the roots differ
fn t_roots(den: &Expr, x: &str) -> Option<(Expr, Vec<Expr>)> {
    let fs = match den {
        Mul(v) => v.clone(),
        o => vec![o.clone()],
    };
    let mut lead = vec![];
    let mut roots: Vec<Expr> = vec![];
    for f in fs {
        if !f.contains_sym(x) {
            lead.push(f);
            continue;
        }
        let (b, k) = match &f {
            Pow(b, k) => ((**b).clone(), k.num()?.as_int()?),
            o => (o.clone(), 1),
        };
        if k < 1 {
            return None;
        }
        let c = cas::poly_coeffs(&b, x)?;
        let (lc, r, mult) = match c.len() {
            // y^k with k even: t^(k/2)
            2 if c[0].is_zero() => {
                if k % 2 != 0 {
                    return None;
                }
                (pow(c[1].clone(), int(k)), Expr::zero(), k / 2)
            }
            3 if c[1].is_zero() => (
                pow(c[2].clone(), int(k)),
                simplify(&div(neg(c[0].clone()), c[2].clone())),
                k,
            ),
            _ => return None,
        };
        if mult != 1
            || roots
                .iter()
                .any(|q| simplify(&sub(q.clone(), r.clone())).is_zero())
        {
            return None;
        }
        lead.push(lc);
        roots.push(r);
    }
    Some((mul(lead), roots))
}

/// ∫ T(y^2)/sqrt(s y^2 + c) dy for T rational in y^2
/// N(y^2)/D(y^2) as a polynomial in t = y^2 plus residues over t - r:
/// (quotient coefficients over lead, [(residue, root)])
fn t_split(n: &Expr, d: &Expr, x: &str) -> Option<(Vec<Expr>, Vec<(Expr, Expr)>)> {
    let (lead, roots) = t_roots(d, x).or_else(|| {
        // letters in the coefficients: factor the polynomial in all its symbols,
        // c^4 + (a^2 + b^2) c^2 + a^2 b^2 = (a^2 + c^2)(b^2 + c^2)
        // as a polynomial in t = x^2, so that x^2 - a^2 stays one factor
        let dc = cas::poly_coeffs(d, x)?;
        if dc.iter().skip(1).step_by(2).any(|t| !simplify(t).is_zero()) {
            return None;
        }
        let t = Expr::sym(T);
        let dt = add(dc
            .iter()
            .step_by(2)
            .enumerate()
            .map(|(k, a)| mul2(a.clone(), pow(t.clone(), int(k as i128))))
            .collect());
        let (k, fs) = crate::factor_cmd::factor_parts(&calc::expand(&dt))?;
        let mut v = vec![Expr::Num(k)];
        for (f, m) in fs {
            v.push(pow(
                subst(&f, T, &pow(Expr::sym(x), int(2))),
                int(m as i128),
            ));
        }
        t_roots(&mul(v), x)
    })?;
    let nc = cas::poly_coeffs(n, x)?;
    if nc.iter().skip(1).step_by(2).any(|t| !simplify(t).is_zero()) {
        return None;
    }
    // numerator as a polynomial in t
    let mut rem: Vec<Expr> = nc.iter().step_by(2).cloned().collect();
    let m = roots.len();
    // the polynomial part of N(t)/(lead Π (t - r)): divide by the monic product
    let mut prod: Vec<Expr> = vec![Expr::one()];
    for r in &roots {
        let mut next = vec![Expr::zero(); prod.len() + 1];
        for (k, p) in prod.iter().enumerate() {
            next[k + 1] = add2(next[k + 1].clone(), p.clone());
            next[k] = sub(next[k].clone(), mul2(r.clone(), p.clone()));
        }
        prod = next.into_iter().map(|t| simplify(&t)).collect();
    }
    let mut quot = vec![];
    if rem.len() > m {
        quot = vec![Expr::zero(); rem.len() - m];
        for k in (0..quot.len()).rev() {
            let qk = simplify(&rem[k + m]);
            for (j, p) in prod.iter().enumerate() {
                rem[k + j] = simplify(&sub(rem[k + j].clone(), mul2(qk.clone(), p.clone())));
            }
            quot[k] = simplify(&div(qk, lead.clone()));
        }
        rem.truncate(m);
    }
    let rem_of = |t: &Expr| {
        simplify(&add(rem
            .iter()
            .enumerate()
            .map(|(k, a)| mul2(a.clone(), pow(t.clone(), int(k as i128))))
            .collect()))
    };
    let mut res = vec![];
    for (i, r) in roots.iter().enumerate() {
        let others = mul(roots
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, q)| sub(r.clone(), q.clone()))
            .collect());
        let a = simplify(&div(rem_of(r), mul2(lead.clone(), others)));
        if !a.is_zero() {
            res.push((a, r.clone()));
        }
    }
    Some((quot, res))
}

/// ∫ T(y^2)/sqrt(s y^2 + c) dy for T rational in y^2
fn even_part(n: &Expr, d: &Expr, s: &Expr, c: &Expr, x: &str) -> Option<Expr> {
    let (quot, res) = t_split(n, d, x)?;
    let mut out = vec![];
    for (k, qk) in quot.into_iter().enumerate() {
        if !qk.is_zero() {
            out.push(mul2(qk, power_over_root(k, s, c, x)?));
        }
    }
    for (a, r) in res {
        out.push(mul2(a, over_quadratic(&simplify(&neg(r)), s, c, x)?));
    }
    Some(add(out))
}

/// ∫ T(u^2) du for T rational in u^2 with letters: powers, and atan or a log for
/// each root of the denominator in u^2
fn even_rational(n: &Expr, d: &Expr, u: &str) -> Option<Expr> {
    let (quot, res) = t_split(n, d, u)?;
    let uv = Expr::sym(u);
    let mut out = vec![];
    for (k, qk) in quot.into_iter().enumerate() {
        if !qk.is_zero() {
            let p = int(2 * k as i128 + 1);
            out.push(mul2(qk, div(pow(uv.clone(), p.clone()), p)));
        }
    }
    for (a, r) in res {
        // ∫ du/(u^2 - r)
        let piece = match sign_of(&r)? {
            0 => neg(div(Expr::one(), uv.clone())),
            1 => {
                let sr = cas::rsqrt(&r);
                div(
                    func(
                        Func::Log,
                        div(sub(uv.clone(), sr.clone()), add2(uv.clone(), sr.clone())),
                    ),
                    mul2(int(2), sr),
                )
            }
            _ => {
                let sr = cas::rsqrt(&simplify(&neg(r)));
                div(func(Func::Atan, div(uv.clone(), sr.clone())), sr)
            }
        };
        out.push(mul2(a, piece));
    }
    Some(add(out))
}

pub fn even_root(e: &Expr, x: &str, integ: &dyn Fn(&Expr, &str) -> Option<Expr>) -> Option<Expr> {
    let mut found = None;
    if !find_root(e, x, &mut found) {
        return None;
    }
    let raw = found?;
    let q = calc::expand(&raw);
    let qc = cas::poly_coeffs(&q, x)?;
    if qc.len() != 3 || !simplify(&qc[1]).is_zero() {
        return None;
    }
    let (c, s) = (simplify(&qc[0]), simplify(&qc[2]));
    let ew = put_w(e, &raw);
    if ew.contains_func_arg(x) {
        return None;
    }
    let (num, den) = calc::num_den(&calc::together(&ew));
    let (num, den) = clear_w(num, den)?;
    let (a, b) = reduce_w(&num, &q)?;
    let (cc, dd) = reduce_w(&den, &q)?;
    // (a + b w)/(cc + dd w) = ((a + b w)(cc - dd w))/(cc^2 - dd^2 q)
    let (p0, p1, e2) = if simplify(&dd).is_zero() {
        (a, b, cc)
    } else {
        (
            sub(
                mul2(a.clone(), cc.clone()),
                mul(vec![b.clone(), dd.clone(), q.clone()]),
            ),
            sub(mul2(b, cc.clone()), mul2(a, dd.clone())),
            sub(pow(cc, int(2)), mul2(pow(dd, int(2)), q.clone())),
        )
    };
    let e2 = calc::factor(&simplify(&e2));
    let mut out = vec![];
    let p0 = simplify(&p0);
    if !p0.is_zero() {
        out.push(integ(&simplify(&div(p0, e2.clone())), x)?);
    }
    // R(y)/w with R = p1 q/e2
    let r = simplify(&div(mul2(p1, q.clone()), e2));
    if !r.is_zero() {
        let y = Expr::sym(x);
        let rm = subst(&r, x, &neg(y.clone()));
        let odd = calc::together(&div(sub(r.clone(), rm.clone()), int(2)));
        let even = calc::together(&div(add2(r, rm), int(2)));
        if !simplify(&odd).is_zero() {
            // y S(y^2)/w: u = w, y^2 = (u^2 - c)/s, y dy = u du/s
            let sy = simplify(&div(odd, y.clone()));
            let u = Expr::sym(W);
            let y2 = div(sub(pow(u.clone(), int(2)), c.clone()), s.clone());
            let su = simplify(&subst(&sy, x, &sqrt(y2)));
            if su.contains_sym(x) {
                return None;
            }
            let su = simplify(&div(su, s.clone()));
            let iu = {
                let (un, ud) = calc::num_den(&calc::together(&su));
                even_rational(&un, &ud, W).or_else(|| integ(&su, W))?
            };
            out.push(subst(&iu, W, &sqrt(q.clone())));
        }
        if !simplify(&even).is_zero() {
            let (n, d) = calc::num_den(&even);
            let d = calc::factor(&d);
            out.push(even_part(&n, &d, &s, &c, x)?);
        }
    }
    Some(log_to_asinh(&add(out)))
}

trait FuncArg {
    fn contains_func_arg(&self, x: &str) -> bool;
}

impl FuncArg for Expr {
    /// x left inside a function or a non-integer power after the root became w
    fn contains_func_arg(&self, x: &str) -> bool {
        match self {
            Func(..) | Apply(..) => self.contains_sym(x),
            Pow(b, k) => {
                (b.contains_sym(x) && !k.num().is_some_and(|n| n.is_integer()))
                    || b.contains_func_arg(x)
                    || k.contains_sym(x)
            }
            Add(v) | Mul(v) => v.iter().any(|t| t.contains_func_arg(x)),
            _ => false,
        }
    }
}

/// log((W - s)/(W + s)) with W = sqrt(s^2 + c), c > 0, as -2 asinh(s/sqrt(c))
pub fn log_to_asinh(e: &Expr) -> Expr {
    let e = e.map_children(&mut |c| log_to_asinh(c));
    if let Expr::Func(Func::Log, arg) = &e {
        let (n, d) = crate::calc::num_den(arg);
        let w = simplify(&div(add2(n.clone(), d.clone()), int(2)));
        let st = simplify(&div(sub(d.clone(), n.clone()), int(2)));
        if let Expr::Pow(q, k) = &w {
            if k.num()
                .is_some_and(|v| v.denom() == Some(2) && v.numer() == Some(1))
                && !st.is_zero()
            {
                let c = simplify(&sub((**q).clone(), pow(st.clone(), int(2))));
                if !c.contains_sym_of(&st) && assume::sign(&c) == Some(1) {
                    return mul2(int(-2), func(Func::Asinh, div(st, cas::rsqrt(&c))));
                }
            }
        }
    }
    e
}

trait SymOf {
    fn contains_sym_of(&self, other: &Expr) -> bool;
}

impl SymOf for Expr {
    fn contains_sym_of(&self, other: &Expr) -> bool {
        let mine = self.symbols();
        other.symbols().iter().any(|s| mine.contains(s))
    }
}

/// a quotient with one square root of a quadratic in x in it, as P0/E + (P1/E) sqrt(q):
/// times the conjugate, so that d/dt log(2s + t + 2 sqrt(s^2 + s t + t^2)) becomes
/// 1/t - s/(t sqrt(s^2 + s t + t^2)). None when there is no such root or nothing changes
pub fn conj_rationalize(e: &Expr, x: &str) -> Option<Expr> {
    let mut found = None;
    if !find_root(e, x, &mut found) {
        return None;
    }
    let raw = found?;
    let q = calc::expand(&raw);
    let qc = cas::poly_coeffs(&q, x)?;
    if qc.len() != 3 {
        return None;
    }
    let ew = put_w(e, &raw);
    if ew.contains_func_arg(x) {
        return None;
    }
    let (num, den) = calc::num_den(&calc::together(&ew));
    let (num, den) = clear_w(num, den)?;
    let (a, b) = reduce_w(&num, &q)?;
    let (cc, dd) = reduce_w(&den, &q)?;
    if simplify(&dd).is_zero() {
        return None;
    }
    let p0 = sub(
        mul2(a.clone(), cc.clone()),
        mul(vec![b.clone(), dd.clone(), q.clone()]),
    );
    let p1 = sub(mul2(b, cc.clone()), mul2(a, dd.clone()));
    let e2 = calc::expand(&sub(pow(cc, int(2)), mul2(pow(dd, int(2)), q.clone())));
    let cancel = |p: &Expr| -> Expr {
        let p = calc::expand(p);
        if p.is_zero() {
            return Expr::zero();
        }
        // common factors of numerator and denominator, found by factoring both
        let fac = |t: &Expr| -> Expr {
            match crate::factor_cmd::factor_parts(t) {
                Some((k, fs)) => {
                    let mut v = vec![Expr::Num(k)];
                    for (f, m) in fs {
                        v.push(pow(f, int(m as i128)));
                    }
                    mul(v)
                }
                None => t.clone(),
            }
        };
        simplify(&div(fac(&p), fac(&e2)))
    };
    let r = add2(cancel(&p0), mul2(cancel(&p1), sqrt(raw.clone())));
    (r != *e).then_some(r)
}

/// asinh(u/v) with v > 0 as log(u + sqrt(u^2 + v^2)) - log(v), and sqrt(N/D) with D > 0 as
/// sqrt(N)/sqrt(D): the forms that integrate once more in the skewed 1/r kernels
pub fn asinh_to_log(e: &Expr) -> Expr {
    let e = e.map_children(&mut |c| asinh_to_log(c));
    let positive = |v: &Expr| {
        assume::sign(v) == Some(1) || {
            let x = numeric::value(v);
            x.is_finite() && x > 0.0
        }
    };
    match &e {
        Func(Func::Asinh, arg) => {
            let (u, v) = calc::num_den(&calc::together(arg));
            if v.is_one() || !positive(&v) {
                return e;
            }
            let r = simplify(&sqrt(calc::expand(&add2(
                pow(u.clone(), int(2)),
                pow(v.clone(), int(2)),
            ))));
            sub(func(Func::Log, add2(u, r)), func(Func::Log, v))
        }
        Pow(b, k)
            if k.num()
                .is_some_and(|n| n.denom() == Some(2) && n.numer() == Some(1)) =>
        {
            let (n, d) = calc::num_den(&calc::together(b));
            if d.is_one() || !positive(&d) {
                return e;
            }
            div(simplify(&sqrt(calc::expand(&n))), simplify(&sqrt(d)))
        }
        _ => e,
    }
}
