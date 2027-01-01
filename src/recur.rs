//! Recurrences: rsolve.
//!
//! * Linear recurrences with constant coefficients of any order,
//!   a(n+r) + c1 a(n+r-1) + ... + cr a(n) = g(n), with g a sum of
//!   polynomial times b^n terms: the roots of the characteristic polynomial
//!   give the homogeneous solution (n^j lambda^n for a root of multiplicity
//!   > j, rho^n cos(n theta) and rho^n sin(n theta) for a complex pair), and
//!   undetermined coefficients give a particular solution.
//! * First-order recurrences a(n+1) = r(n) a(n) with a rational r whose
//!   roots are rational: a product, written with factorials (gamma functions).
//!
//! Start values fix the constants C1, C2, ...; the answer is checked against
//! the recurrence for several n before it is returned.

use crate::build::*;
use crate::calc::{self, simplify, subst};
use crate::cas::{self, R};
use crate::expr::{Expr, Func};
use crate::num::Number;
use crate::numeric;
use Expr::*;

fn int_value(e: &Expr) -> Option<i128> {
    let s = simplify(e);
    s.num()
        .filter(|n| n.is_exact() && n.is_integer())
        .and_then(|n| n.as_int())
}

/// a(n + s) in e: the shifts s
fn shifts(e: &Expr, a: &str, n: &str, out: &mut Vec<i128>) -> R<()> {
    if let Apply(f, args) = e {
        if f == a {
            if args.len() != 1 {
                return Err(format!(
                    "rsolve: {} takes one argument, as in {}({})",
                    a, a, n
                ));
            }
            let s = int_value(&sub(args[0].clone(), Expr::sym(n))).ok_or_else(|| {
                format!("rsolve: write the terms as {a}({n}), {a}({n} + 1), {a}({n} - 1), ...")
            })?;
            if !out.contains(&s) {
                out.push(s);
            }
            return Ok(());
        }
    }
    let mut err = Ok(());
    e.map_children(&mut |c| {
        if err.is_ok() {
            err = shifts(c, a, n, out);
        }
        c.clone()
    });
    err
}

fn tag(s: i128) -> String {
    format!("\u{1d44e}{}", s + 1000)
}

/// a(n + s) -> a tag symbol
fn tag_terms(e: &Expr, a: &str, n: &str) -> Expr {
    if let Apply(f, args) = e {
        if f == a && args.len() == 1 {
            if let Some(s) = int_value(&sub(args[0].clone(), Expr::sym(n))) {
                return Expr::sym(&tag(s));
            }
        }
    }
    e.map_children(&mut |c| tag_terms(c, a, n))
}

/// roots with multiplicities of a polynomial with exact coefficients
fn roots_mult(c: &[Expr]) -> Option<Vec<(Expr, usize)>> {
    let exact: Option<Vec<Number>> = c.iter().map(|e| e.num().filter(|n| n.is_exact())).collect();
    let mut out: Vec<(Expr, usize)> = vec![];
    match exact {
        Some(pc) => {
            let (roots, rest) = cas::rational_roots(&pc);
            for (r, m) in roots {
                out.push((Num(r), m));
            }
            if rest.len() > 1 {
                let rc: Vec<Expr> = rest.iter().cloned().map(Num).collect();
                let more = cas::poly_roots(&rc).ok()?;
                if more.len() != rest.len() - 1 {
                    return None;
                }
                out.extend(more.into_iter().map(|r| (r, 1)));
            }
        }
        None => {
            let more = cas::poly_roots(c).ok()?;
            let deg = c.len() - 1;
            if more.len() == deg {
                out.extend(more.into_iter().map(|r| (r, 1)));
            } else if deg == 2 && more.len() == 1 {
                out.push((more[0].clone(), 2));
            } else {
                return None;
            }
        }
    }
    Some(out)
}

fn re_im(e: &Expr) -> Option<(Expr, Expr)> {
    let t = "\u{1d456}";
    fn repl(e: &Expr, t: &str) -> Expr {
        if *e == Const(crate::expr::Const::I) {
            return Expr::sym(t);
        }
        e.map_children(&mut |c| repl(c, t))
    }
    let c = cas::poly_coeffs(&calc::expand(&repl(&calc::expand(e), t)), t)?;
    match c.len() {
        1 => Some((simplify(&c[0]), Expr::zero())),
        2 => Some((simplify(&c[0]), simplify(&c[1]))),
        _ => None,
    }
}

/// an angle in [0, pi], exact when it is a rational multiple of pi with a small denominator
pub(crate) fn angle(re: &Expr, im: &Expr) -> Expr {
    let (x, y) = (numeric::value(re), numeric::value(im));
    let th = y.atan2(x);
    let q = th / std::f64::consts::PI;
    for d in 1..=24i128 {
        let p = (q * d as f64).round();
        if (q * d as f64 - p).abs() < 1e-12 {
            return mul2(rat(p as i128, d), pi());
        }
    }
    if x > 0.0 {
        func(Func::Atan, div(im.clone(), re.clone()))
    } else {
        add2(func(Func::Atan, div(im.clone(), re.clone())), pi())
    }
}

/// homogeneous basis: n^j lambda^n (real), rho^n n^j cos/sin(n theta) (complex pairs)
fn basis(roots: &[(Expr, usize)], n: &Expr) -> Option<Vec<Expr>> {
    let mut out = vec![];
    let mut used = vec![false; roots.len()];
    for i in 0..roots.len() {
        if used[i] {
            continue;
        }
        used[i] = true;
        let (r, m) = &roots[i];
        let (a, b) = re_im(r)?;
        let bv = numeric::value(&b);
        if bv.abs() < 1e-14 {
            for j in 0..*m {
                out.push(mul2(
                    pow(n.clone(), Expr::int(j as i128)),
                    pow(r.clone(), n.clone()),
                ));
            }
            continue;
        }
        let av = numeric::value(&a);
        let j = (0..roots.len()).find(|&j| {
            !used[j]
                && re_im(&roots[j].0).is_some_and(|(a2, b2)| {
                    (numeric::value(&a2) - av).abs() < 1e-9
                        && (numeric::value(&b2) + bv).abs() < 1e-9
                })
        })?;
        used[j] = true;
        let (a, b) = if bv > 0.0 { (a, b) } else { (a, neg(b)) };
        let rho = simplify(&sqrt(add2(
            pow(a.clone(), Expr::int(2)),
            pow(b.clone(), Expr::int(2)),
        )));
        let th = angle(&a, &b);
        for k in 0..*m {
            let nk = pow(n.clone(), Expr::int(k as i128));
            let rn = pow(rho.clone(), n.clone());
            out.push(mul(vec![
                nk.clone(),
                rn.clone(),
                func(Func::Cos, mul2(th.clone(), n.clone())),
            ]));
            out.push(mul(vec![
                nk,
                rn,
                func(Func::Sin, mul2(th.clone(), n.clone())),
            ]));
        }
    }
    Some(out)
}

/// g(n) as terms (polynomial in n, base b) with g = sum poly * b^n
fn exp_poly_terms(g: &Expr, n: &str) -> Option<Vec<(Expr, Expr)>> {
    let g = calc::expand(g);
    let terms = match &g {
        Add(t) => t.clone(),
        o if o.is_zero() => vec![],
        o => vec![o.clone()],
    };
    let mut out: Vec<(Expr, Expr)> = vec![];
    for t in terms {
        let fs = match &t {
            Mul(f) => f.clone(),
            o => vec![o.clone()],
        };
        let mut base = Expr::one();
        let mut poly = vec![];
        for f in fs {
            match &f {
                Pow(b, p) if p.contains_sym(n) && !b.contains_sym(n) => {
                    let c = cas::poly_coeffs(p, n)?;
                    if c.len() != 2 {
                        return None;
                    }
                    base = mul2(base, pow((**b).clone(), c[1].clone()));
                    poly.push(pow((**b).clone(), c[0].clone()));
                }
                _ => {
                    if cas::poly_coeffs(&f, n).is_none() {
                        return None;
                    }
                    poly.push(f.clone());
                }
            }
        }
        let base = simplify(&base);
        let poly = mul(poly);
        match out
            .iter_mut()
            .find(|(b, _)| cas::is_zero(&sub(b.clone(), base.clone())))
        {
            Some(e) => e.1 = add2(e.1.clone(), poly),
            None => out.push((base, poly)),
        }
    }
    Some(out)
}

/// A recurrence taken apart: sum of coef[i] a(n + lo + i) = rhs
pub struct Linear {
    pub lo: i128,
    pub hi: i128,
    pub coef: Vec<Expr>,
    pub rhs: Expr,
    /// the equation with a(n + s) written as a tag symbol
    tagged: Expr,
}

/// The shifts and coefficients of an equation that is linear in a(n), a(n+1), ...
pub fn linear(eq: &Expr, a: &str, n: &str) -> R<Linear> {
    let mut sh = vec![];
    shifts(eq, a, n, &mut sh)?;
    if sh.is_empty() {
        return Err(format!("rsolve: the equation has no {}({}) terms", a, n));
    }
    sh.sort();
    let (lo, hi) = (sh[0], *sh.last().unwrap());
    if lo == hi {
        return Err(
            "rsolve: the recurrence needs at least two different terms, such as a(n+1) and a(n)"
                .into(),
        );
    }
    let tagged = tag_terms(eq, a, n);
    let mut coef: Vec<Expr> = vec![];
    for s in lo..=hi {
        let c = cas::poly_coeffs(&calc::expand(&tagged), &tag(s))
            .ok_or("rsolve: the recurrence must be linear in the terms")?;
        if c.len() > 2 {
            return Err("rsolve: the recurrence must be linear in the terms (no products or powers of them)".into());
        }
        coef.push(
            c.get(1)
                .cloned()
                .map(|c| simplify(&c))
                .unwrap_or(Expr::zero()),
        );
    }
    let mut rest = tagged.clone();
    for s in lo..=hi {
        rest = subst(&rest, &tag(s), &Expr::zero());
    }
    let g = simplify(&neg(rest));
    Ok(Linear {
        lo,
        hi,
        coef,
        rhs: g,
        tagged,
    })
}

/// Solve the recurrence lhs == 0 for a(n); starts = (n0, [a(n0), a(n0+1), ...])
pub fn rsolve(eq: &Expr, a: &str, n: &str, starts: Option<(i128, Vec<Expr>)>) -> R<Expr> {
    let Linear {
        lo,
        hi,
        coef,
        rhs: g,
        tagged,
    } = linear(eq, a, n)?;
    let order = (hi - lo) as usize;
    let constant = coef.iter().all(|c| !c.contains_sym(n));
    let general = if constant {
        constant_coeffs(&coef, &g, n, lo)?
    } else if order == 1 && g.is_zero() {
        first_order(&coef, n, lo, starts.as_ref())?
    } else {
        return Err("rsolve: coefficients that depend on n are solved only for first-order equations a(n+1) = r(n) a(n)".into());
    };
    let (y, cs) = general;
    let y = match starts {
        Some((n0, vals)) if !cs.is_empty() => {
            if vals.len() != cs.len() {
                return Err(format!(
                    "rsolve: give {} start values, {}({})..{}({})",
                    cs.len(),
                    a,
                    n0,
                    a,
                    n0 + cs.len() as i128 - 1
                ));
            }
            let mut mat = vec![];
            let mut rhs = vec![];
            for (j, v) in vals.iter().enumerate() {
                let at = subst(&y, n, &Expr::int(n0 + j as i128));
                let mut row = vec![];
                let mut r0 = at.clone();
                for c in &cs {
                    let cc = cas::poly_coeffs(&calc::expand(&at), c)
                        .ok_or("rsolve: could not fit the start values")?;
                    row.push(simplify(&cc.get(1).cloned().unwrap_or(Expr::zero())));
                    r0 = subst(&r0, c, &Expr::zero());
                }
                mat.push(row);
                rhs.push(vec![simplify(&sub(v.clone(), r0))]);
            }
            let sol = crate::linalg::solve(&mat, &rhs)
                .map_err(|_| "rsolve: the start values do not fix the constants".to_string())?;
            let mut y = y.clone();
            for (c, v) in cs.iter().zip(sol) {
                y = subst(&y, c, &simplify(&v[0]));
            }
            drop_float_noise(&tidy(&y))
        }
        _ => y,
    };
    // check: the recurrence holds for several n
    if !check(&tagged, &y, n, lo, hi) {
        return Err("rsolve: no solution found that satisfies the recurrence".into());
    }
    Ok(y)
}

fn tidy(y: &Expr) -> Expr {
    let s = simplify(y);
    let e = simplify(&calc::expand(&s));
    if e.size() < s.size() { e } else { s }
}

fn check(tagged: &Expr, y: &Expr, n: &str, lo: i128, hi: i128) -> bool {
    let mut e = tagged.clone();
    for s in lo..=hi {
        e = subst(&e, &tag(s), &subst(y, n, &add2(Expr::sym(n), Expr::int(s))));
    }
    let mut names = vec![n.to_string()];
    for s in e.symbols() {
        if !names.contains(&s) {
            names.push(s);
        }
    }
    let nm: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
    let c = numeric::compile(&e, &nm);
    let mut good = 0;
    for nn in [2.0, 3.0, 5.0, 6.0, 8.0] {
        let mut v = vec![nn];
        for j in 1..names.len() {
            v.push(0.3 + 0.21 * j as f64);
        }
        let r = numeric::run(&c, &v);
        let scale = 1.0
            + numeric::run(
                &numeric::compile(&subst(y, n, &Expr::int(nn as i128)), &nm),
                &v,
            )
            .abs();
        if !r.is_finite() {
            continue;
        }
        if r.abs() > 1e-8 * scale {
            return false;
        }
        good += 1;
    }
    good >= 3
}

/// constant coefficients: general solution with constants C1.. (as symbols)
fn constant_coeffs(coef: &[Expr], g: &Expr, n: &str, lo: i128) -> R<(Expr, Vec<String>)> {
    let nv = Expr::sym(n);
    let lam = "\u{1d706}";
    let cp: Vec<Expr> = coef.to_vec();
    let roots = roots_mult(&cp)
        .ok_or("rsolve: could not find the roots of the characteristic polynomial")?;
    let b = basis(&roots, &nv)
        .ok_or("rsolve: could not write the solutions of the characteristic polynomial")?;
    let _ = lam;
    let cs: Vec<String> = (1..=b.len()).map(|i| format!("C{}", i)).collect();
    let hom = add(b
        .iter()
        .zip(&cs)
        .map(|(f, c)| mul2(Expr::sym(c), f.clone()))
        .collect());
    // particular solution, one exponential base at a time
    let mut part = vec![];
    if !g.is_zero() {
        let terms = exp_poly_terms(g, n).ok_or(
            "rsolve: the right-hand side must be a sum of polynomials times powers such as 2^n",
        )?;
        for (base, poly) in terms {
            let m = roots
                .iter()
                .find(|(r, _)| cas::is_zero(&sub(r.clone(), base.clone())))
                .map(|(_, m)| *m)
                .unwrap_or(0);
            let deg = cas::poly_coeffs(&calc::expand(&poly), n)
                .map(|c| c.len() - 1)
                .unwrap_or(0);
            let names: Vec<String> = (0..=deg).map(|j| format!("\u{1d451}{}", j)).collect();
            let p_ans = mul2(
                pow(nv.clone(), Expr::int(m as i128)),
                add((0..=deg)
                    .map(|j| mul2(Expr::sym(&names[j]), pow(nv.clone(), Expr::int(j as i128))))
                    .collect()),
            );
            // sum_s c_s p(n+s) b^s = poly
            let mut lhs = vec![];
            for (i, c) in coef.iter().enumerate() {
                let s = lo + i as i128;
                lhs.push(mul(vec![
                    c.clone(),
                    subst(&p_ans, n, &add2(nv.clone(), Expr::int(s))),
                    pow(base.clone(), Expr::int(s)),
                ]));
            }
            let eq = calc::expand(&sub(add(lhs), poly.clone()));
            let rows_c =
                cas::poly_coeffs(&eq, n).ok_or("rsolve: could not find a particular solution")?;
            let mut mat = vec![];
            let mut rhs = vec![];
            for rc in rows_c {
                let mut row = vec![];
                let mut r0 = rc.clone();
                for nm in &names {
                    let cc = cas::poly_coeffs(&calc::expand(&rc), nm)
                        .ok_or("rsolve: no particular solution")?;
                    row.push(simplify(&cc.get(1).cloned().unwrap_or(Expr::zero())));
                    r0 = subst(&r0, nm, &Expr::zero());
                }
                mat.push(row);
                rhs.push(simplify(&neg(r0)));
            }
            let sol = solve_ls(mat, rhs, names.len())
                .ok_or("rsolve: no particular solution of that form")?;
            let mut p = p_ans;
            for (nm, v) in names.iter().zip(sol) {
                p = subst(&p, nm, &v);
            }
            part.push(mul2(simplify(&p), pow(base, nv.clone())));
        }
    }
    // shift so the solution is in terms of n itself (coefficients were for a(n+lo..))
    Ok((add2(hom, add(part)), cs))
}

fn solve_ls(mut rows: Vec<Vec<Expr>>, mut rhs: Vec<Expr>, n: usize) -> Option<Vec<Expr>> {
    let m = rows.len();
    let mut piv = vec![];
    let mut r = 0;
    for col in 0..n {
        let p = (r..m).find(|&i| !cas::is_zero(&rows[i][col]))?;
        rows.swap(r, p);
        rhs.swap(r, p);
        let pv = rows[r][col].clone();
        for i in 0..m {
            if i != r && !cas::is_zero(&rows[i][col]) {
                let f = simplify(&div(rows[i][col].clone(), pv.clone()));
                for j in col..n {
                    rows[i][j] = simplify(&sub(
                        rows[i][j].clone(),
                        mul2(f.clone(), rows[r][j].clone()),
                    ));
                }
                rhs[i] = simplify(&sub(rhs[i].clone(), mul2(f, rhs[r].clone())));
            }
        }
        piv.push((r, col));
        r += 1;
    }
    for i in r..m {
        if !cas::is_zero(&rhs[i]) {
            return None;
        }
    }
    let mut v = vec![Expr::zero(); n];
    for (row, col) in piv {
        v[col] = simplify(&div(rhs[row].clone(), rows[row][col].clone()));
    }
    Some(v)
}

/// c1(n) a(n+lo+1) + c0(n) a(n+lo) = 0: a(m+1) = r(m) a(m), r with integer roots
fn first_order(
    coef: &[Expr],
    n: &str,
    lo: i128,
    starts: Option<&(i128, Vec<Expr>)>,
) -> R<(Expr, Vec<String>)> {
    let nv = Expr::sym(n);
    // in terms of m = n + lo: r(m) = -c0/c1 evaluated at n = m - lo
    let r = simplify(&neg(div(coef[0].clone(), coef[1].clone())));
    let r = simplify(&subst(&r, n, &sub(nv.clone(), Expr::int(lo))));
    let (num, den) = calc::num_den(&calc::together(&r));
    let pn = cas::poly_coeffs(&calc::expand(&num), n)
        .ok_or("rsolve: r(n) must be a rational function of n")?;
    let pd = cas::poly_coeffs(&calc::expand(&den), n)
        .ok_or("rsolve: r(n) must be a rational function of n")?;
    let rn = roots_mult(&pn).ok_or("rsolve: could not factor r(n)")?;
    let rd = roots_mult(&pd).ok_or("rsolve: could not factor r(n)")?;
    let z = simplify(&div(pn.last().unwrap().clone(), pd.last().unwrap().clone()));
    let (n0, v0) = match starts {
        Some((n0, v)) if v.len() == 1 => (*n0, Some(v[0].clone())),
        Some(_) => return Err("rsolve: a first-order recurrence takes one start value".into()),
        None => (0, None),
    };
    // a(n) = a(n0) z^(n-n0) prod_{k=n0}^{n-1} prod (k - alpha) / prod (k - beta)
    let mut f = vec![pow(z.clone(), sub(nv.clone(), Expr::int(n0)))];
    for (roots, up) in [(&rn, true), (&rd, false)] {
        for (al, m) in roots {
            let p = rising(al, &nv, n0)?;
            let p = if up { p } else { div(Expr::one(), p) };
            f.extend(std::iter::repeat_n(p, *m));
        }
    }
    let prod = mul(f);
    match v0 {
        Some(v) => Ok((simplify(&mul2(v, prod)), vec![])),
        None => Ok((mul2(Expr::sym("C1"), simplify(&prod)), vec!["C1".into()])),
    }
}

/// prod_{k=n0}^{n-1} (k - alpha) for a rational alpha: factorials for a whole or
/// half number, gamma functions otherwise
fn rising(al: &Expr, n: &Expr, n0: i128) -> R<Expr> {
    let special = |f: &str, x: Expr| crate::special::apply(f, vec![x]);
    let q = simplify(al);
    let (p, d) = q
        .num()
        .filter(|v| v.is_exact())
        .and_then(|v| Some((v.numer()?, v.denom()?)))
        .ok_or(
            "rsolve: r(n) must factor into (n - number) pieces with whole or fraction numbers",
        )?;
    if d == 1 {
        if n0 - p - 1 < 0 {
            return Err(format!(
                "rsolve: start at n >= {} so that no factor is zero",
                p + 1
            ));
        }
        return Ok(div(
            special("factorial", sub(n.clone(), Expr::int(p + 1))),
            special("factorial", Expr::int(n0 - p - 1)),
        ));
    }
    // (1/2)(3/2)...(j - 1/2) = (2j)!/(4^j j!), with k - p/2 = (k - h) + 1/2
    let h = (p + 1) / 2;
    if d == 2 && n0 >= h {
        let half = |j: Expr| {
            div(
                special("factorial", mul2(Expr::int(2), j.clone())),
                mul2(pow(Expr::int(4), j.clone()), special("factorial", j)),
            )
        };
        return Ok(div(
            half(sub(n.clone(), Expr::int(h))),
            half(Expr::int(n0 - h)),
        ));
    }
    Ok(div(
        special("gamma", sub(n.clone(), q.clone())),
        special("gamma", sub(Expr::int(n0), q)),
    ))
}

/// A sum with decimal coefficients loses the terms whose coefficient is
/// rounding noise (below 1e-12 of the largest): 3.6e-15*r^n*sin(n*t) next to 25.0
fn drop_float_noise(e: &Expr) -> Expr {
    let Expr::Add(v) = e else { return e.clone() };
    let coef = |t: &Expr| -> Option<f64> {
        match t {
            Expr::Num(n) if !n.is_exact() => Some(n.to_f64().abs()),
            Expr::Mul(f) => f
                .iter()
                .find_map(|x| x.num().filter(|n| !n.is_exact()).map(|n| n.to_f64().abs())),
            _ => None,
        }
    };
    let big = v.iter().filter_map(coef).fold(0.0, f64::max);
    if big == 0.0 {
        return e.clone();
    }
    let kept: Vec<Expr> = v
        .iter()
        .filter(|t| coef(t).is_none_or(|c| c >= 1e-12 * big))
        .cloned()
        .collect();
    if kept.len() == v.len() {
        return e.clone();
    }
    crate::build::add(kept)
}
