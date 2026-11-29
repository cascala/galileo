//! Integration of rational functions with exact rational coefficients.
//!
//! The method is the one taught in a course on integration, made complete:
//!
//! 1. divide out the polynomial part;
//! 2. Hermite reduction (in the Ostrogradsky form) splits off the rational
//!    part, so what is left has a square-free denominator;
//! 3. that denominator is factored over the rationals and the fraction is
//!    split into partial fractions, one per irreducible factor;
//! 4. a linear factor gives a logarithm, a quadratic one a logarithm and an
//!    arctangent, and a factor of degree 3 or 4 is split over its roots in
//!    radicals, each real root giving a logarithm and each pair of complex
//!    roots a logarithm of a real quadratic and an arctangent.
//!
//! All arithmetic before step 4 is exact on rationals, so 1/(x^2+1)^2,
//! 1/((x^2+1)(x^2+4)) and 1/(x^4+1) come out exactly.

use crate::build::*;
use crate::calc::{self, simplify};
use crate::cas;
use crate::expr::{Const, Expr, Func};
use crate::num::Number;
use Expr::*;

type Poly = Vec<Number>;

fn trim(mut p: Poly) -> Poly {
    while p.len() > 1 && p.last().unwrap().is_zero() {
        p.pop();
    }
    if p.is_empty() {
        p.push(Number::zero());
    }
    p
}

fn is_zero_poly(p: &[Number]) -> bool {
    p.iter().all(|c| c.is_zero())
}

fn deg(p: &[Number]) -> usize {
    trim(p.to_vec()).len() - 1
}

fn padd(a: &[Number], b: &[Number]) -> Poly {
    let n = a.len().max(b.len());
    trim(
        (0..n)
            .map(|i| {
                let x = a.get(i).cloned().unwrap_or(Number::zero());
                x.add(b.get(i).cloned().unwrap_or(Number::zero()))
            })
            .collect(),
    )
}

fn pscale(a: &[Number], k: &Number) -> Poly {
    trim(a.iter().map(|c| c.mul(k)).collect())
}

fn psub(a: &[Number], b: &[Number]) -> Poly {
    padd(a, &pscale(b, &Number::int(-1)))
}

fn pmul(a: &[Number], b: &[Number]) -> Poly {
    let mut out = vec![Number::zero(); a.len() + b.len() - 1];
    for (i, x) in a.iter().enumerate() {
        for (j, y) in b.iter().enumerate() {
            out[i + j] = out[i + j].add(x.mul(y));
        }
    }
    trim(out)
}

fn pderiv(a: &[Number]) -> Poly {
    if a.len() <= 1 {
        return vec![Number::zero()];
    }
    trim(
        a.iter()
            .enumerate()
            .skip(1)
            .map(|(k, c)| c.mul(Number::int(k as i128)))
            .collect(),
    )
}

/// p = q d + r
fn pdivmod(p: &[Number], d: &[Number]) -> (Poly, Poly) {
    let d = trim(d.to_vec());
    let mut r = trim(p.to_vec());
    let dd = d.len() - 1;
    if r.len() < d.len() {
        return (vec![Number::zero()], r);
    }
    let lead = d.last().unwrap().clone();
    let mut q = vec![Number::zero(); r.len() - dd];
    while r.len() >= d.len() && !is_zero_poly(&r) {
        let shift = r.len() - d.len();
        let c = r.last().unwrap().div(&lead).unwrap();
        q[shift] = c.clone();
        for (i, di) in d.iter().enumerate() {
            r[i + shift] = r[i + shift].sub(c.mul(di));
        }
        r.pop();
        r = trim(r);
        if r.len() < d.len() {
            break;
        }
    }
    (trim(q), r)
}

fn monic(p: &[Number]) -> Poly {
    let p = trim(p.to_vec());
    let l = p.last().unwrap().clone();
    if l.is_zero() {
        return p;
    }
    p.iter().map(|c| c.div(&l).unwrap()).collect()
}

/// (s, t, g) with s a + t b = g, g monic
fn extgcd(a: &[Number], b: &[Number]) -> (Poly, Poly, Poly) {
    let (mut r0, mut r1) = (trim(a.to_vec()), trim(b.to_vec()));
    let (mut s0, mut s1) = (vec![Number::one()], vec![Number::zero()]);
    let (mut t0, mut t1) = (vec![Number::zero()], vec![Number::one()]);
    while !is_zero_poly(&r1) {
        let (q, r) = pdivmod(&r0, &r1);
        let s2 = psub(&s0, &pmul(&q, &s1));
        let t2 = psub(&t0, &pmul(&q, &t1));
        r0 = r1;
        r1 = r;
        s0 = s1;
        s1 = s2;
        t0 = t1;
        t1 = t2;
    }
    let l = r0.last().unwrap().clone();
    let inv = Number::one().div(&l).unwrap();
    (pscale(&s0, &inv), pscale(&t0, &inv), pscale(&r0, &inv))
}

fn pgcd(a: &[Number], b: &[Number]) -> Poly {
    extgcd(a, b).2
}

/// a^-1 mod m (a and m coprime)
fn pinv_mod(a: &[Number], m: &[Number]) -> Option<Poly> {
    let (s, _, g) = extgcd(a, m);
    if deg(&g) != 0 {
        return None;
    }
    Some(pdivmod(&s, m).1)
}

fn to_expr(p: &[Number], x: &Expr) -> Expr {
    add(p
        .iter()
        .enumerate()
        .filter(|(_, c)| !c.is_zero())
        .map(|(k, c)| mul2(Num(c.clone()), pow(x.clone(), Expr::int(k as i128))))
        .collect())
}

/// Solve the square linear system m v = rhs exactly
fn solve_exact(mut m: Vec<Vec<Number>>, mut rhs: Vec<Number>) -> Option<Vec<Number>> {
    let n = rhs.len();
    for col in 0..n {
        let piv = (col..n).find(|&r| !m[r][col].is_zero())?;
        m.swap(col, piv);
        rhs.swap(col, piv);
        let p = m[col][col].clone();
        for r in 0..n {
            if r != col && !m[r][col].is_zero() {
                let f = m[r][col].div(&p).unwrap();
                for c in col..n {
                    let v = m[col][c].mul(&f);
                    m[r][c] = m[r][c].sub(v);
                }
                let v = rhs[col].mul(&f);
                rhs[r] = rhs[r].sub(v);
            }
        }
    }
    Some((0..n).map(|i| rhs[i].div(&m[i][i]).unwrap()).collect())
}

/// Ostrogradsky: a/d = (b/d1)' + c/d2 with d1 = gcd(d, d'), d2 = d/d1
fn hermite(a: &[Number], d: &[Number]) -> Option<(Poly, Poly, Poly, Poly)> {
    let d1 = pgcd(d, &pderiv(d));
    let (d2, r) = pdivmod(d, &d1);
    if !is_zero_poly(&r) {
        return None;
    }
    if deg(&d1) == 0 {
        return Some((vec![Number::zero()], vec![Number::one()], a.to_vec(), d.to_vec()));
    }
    // h = d2 d1' / d1 is a polynomial
    let (h, r) = pdivmod(&pmul(&d2, &pderiv(&d1)), &d1);
    if !is_zero_poly(&r) {
        return None;
    }
    let (m, n) = (deg(&d1), deg(&d2));
    let size = m + n;
    // unknowns: b_0..b_{m-1}, c_0..c_{n-1}; a = b' d2 - b h + c d1
    let mut cols: Vec<Poly> = vec![];
    for j in 0..m {
        let mut e = vec![Number::zero(); j + 1];
        e[j] = Number::one();
        cols.push(psub(&pmul(&pderiv(&e), &d2), &pmul(&e, &h)));
    }
    for j in 0..n {
        let mut e = vec![Number::zero(); j + 1];
        e[j] = Number::one();
        cols.push(pmul(&e, &d1));
    }
    let mat: Vec<Vec<Number>> = (0..size)
        .map(|i| {
            cols.iter()
                .map(|c| c.get(i).cloned().unwrap_or(Number::zero()))
                .collect()
        })
        .collect();
    let rhs: Vec<Number> = (0..size)
        .map(|i| a.get(i).cloned().unwrap_or(Number::zero()))
        .collect();
    let v = solve_exact(mat, rhs)?;
    Some((trim(v[..m].to_vec()), d1, trim(v[m..].to_vec()), d2))
}

/// real and imaginary part of an expression that is linear in i after expansion
fn re_im(e: &Expr) -> Option<(Expr, Expr)> {
    let tag = "\u{1d456}";
    let t = replace_i(&calc::expand(e), tag);
    let c = cas::poly_coeffs(&calc::expand(&t), tag)?;
    match c.len() {
        1 => Some((simplify(&c[0]), Expr::zero())),
        2 => Some((simplify(&c[0]), simplify(&c[1]))),
        _ => None,
    }
}

fn replace_i(e: &Expr, tag: &str) -> Expr {
    if *e == Const(Const::I) {
        return Expr::sym(tag);
    }
    e.map_children(&mut |c| replace_i(c, tag))
}

/// integral of n/f for an irreducible monic f over the rationals, deg n < deg f
fn irreducible_piece(n: &[Number], f: &[Number], x: &Expr) -> Option<Expr> {
    if is_zero_poly(n) {
        return Some(Expr::zero());
    }
    match deg(f) {
        1 => Some(mul2(
            Num(n[0].clone()),
            func(Func::Log, add2(x.clone(), Num(f[0].clone()))),
        )),
        2 => Some(quadratic_piece(
            &Num(n.get(1).cloned().unwrap_or(Number::zero())),
            &Num(n[0].clone()),
            &Num(f[1].clone()),
            &Num(f[0].clone()),
            x,
        )),
        3 | 4 => roots_piece(n, f, x),
        _ => None,
    }
}

/// integral of (b x + c) / (x^2 + p x + q)
fn quadratic_piece(b: &Expr, c: &Expr, p: &Expr, q: &Expr, x: &Expr) -> Expr {
    let quad = add(vec![pow(x.clone(), Expr::int(2)), mul2(p.clone(), x.clone()), q.clone()]);
    let mut out = vec![];
    if !cas::is_zero(b) {
        out.push(mul2(div(b.clone(), Expr::int(2)), func(Func::Log, quad)));
    }
    let k = simplify(&sub(c.clone(), div(mul2(b.clone(), p.clone()), Expr::int(2))));
    if !cas::is_zero(&k) {
        let disc = simplify(&sub(mul2(Expr::int(4), q.clone()), pow(p.clone(), Expr::int(2))));
        let lin = add2(mul2(Expr::int(2), x.clone()), p.clone());
        let dv = crate::numeric::value(&disc);
        if dv > 0.0 {
            let s = cas::rsqrt(&disc);
            out.push(mul(vec![
                k,
                Expr::int(2),
                pow(s.clone(), Expr::int(-1)),
                func(Func::Atan, div(lin, s)),
            ]));
        } else {
            let s = cas::rsqrt(&neg(disc));
            out.push(mul(vec![
                k,
                pow(s.clone(), Expr::int(-1)),
                func(Func::Log, div(sub(lin.clone(), s.clone()), add2(lin, s))),
            ]));
        }
    }
    add(out)
}

/// n/f summed over the roots r of f: residue s(r) with s = n / f' mod f
fn roots_piece(n: &[Number], f: &[Number], x: &Expr) -> Option<Expr> {
    let coeffs: Vec<Expr> = f.iter().cloned().map(Num).collect();
    let roots = cas::poly_roots(&coeffs).ok()?;
    if roots.len() != deg(f) {
        return None;
    }
    let s = pdivmod(&pmul(n, &pinv_mod(&pderiv(f), f)?), f).1;
    let mut out = vec![];
    let mut used = vec![false; roots.len()];
    for i in 0..roots.len() {
        if used[i] {
            continue;
        }
        used[i] = true;
        let r = &roots[i];
        let (a, b) = re_im(r)?;
        let bv = crate::numeric::value(&b);
        let res = to_expr(&s, r);
        if bv.abs() < 1e-14 {
            if !b.is_zero() && !cas::is_zero(&b) {
                return None;
            }
            let c = simplify(&calc::expand(&res));
            out.push(mul2(c, func(Func::Log, sub(x.clone(), a))));
            continue;
        }
        // its conjugate
        let av = crate::numeric::value(&a);
        let j = (0..roots.len()).find(|&j| {
            !used[j]
                && re_im(&roots[j]).is_some_and(|(a2, b2)| {
                    (crate::numeric::value(&a2) - av).abs() < 1e-9
                        && (crate::numeric::value(&b2) + bv).abs() < 1e-9
                })
        })?;
        used[j] = true;
        let (ra, rb) = re_im(&res)?;
        let quad = simplify(&add(vec![
            pow(x.clone(), Expr::int(2)),
            mul(vec![Expr::int(-2), a.clone(), x.clone()]),
            add2(pow(a.clone(), Expr::int(2)), pow(b.clone(), Expr::int(2))),
        ]));
        if !cas::is_zero(&ra) {
            out.push(mul2(ra, func(Func::Log, quad)));
        }
        if !cas::is_zero(&rb) {
            out.push(mul(vec![
                Expr::int(-2),
                rb,
                func(Func::Atan, div(sub(x.clone(), a), b)),
            ]));
        }
    }
    Some(add(out))
}

/// Antiderivative of a rational function of x with exact rational coefficients
pub fn integrate_rational(e: &Expr, x: &str) -> Option<Expr> {
    let (num, den) = calc::num_den(&calc::together(e));
    if !den.contains_sym(x) {
        return None;
    }
    let exact = |c: Vec<Expr>| -> Option<Poly> {
        c.iter().map(|e| e.num().filter(|n| n.is_exact())).collect()
    };
    let pn = exact(cas::poly_coeffs(&calc::expand(&num), x)?)?;
    let pd = exact(cas::poly_coeffs(&calc::expand(&den), x)?)?;
    if deg(&pd) > 12 {
        return None;
    }
    let xv = Expr::sym(x);
    let (q, r) = pdivmod(&pn, &pd);
    let mut out = vec![];
    for (k, c) in q.iter().enumerate() {
        if !c.is_zero() {
            out.push(mul2(
                Num(c.div(Number::int(k as i128 + 1)).unwrap()),
                pow(xv.clone(), Expr::int(k as i128 + 1)),
            ));
        }
    }
    if is_zero_poly(&r) {
        return Some(add(out));
    }
    let (b, d1, c, d2) = hermite(&r, &pd)?;
    if !is_zero_poly(&b) {
        out.push(div(to_expr(&b, &xv), to_expr(&d1, &xv)));
    }
    if !is_zero_poly(&c) {
        // c / d2 with d2 square-free: partial fractions over the irreducible factors
        let lead = d2.last().unwrap().clone();
        let c = pscale(&c, &Number::one().div(&lead).unwrap());
        let d2 = monic(&d2);
        let factors = cas::irreducible_factors(&d2);
        let check = factors.iter().fold(vec![Number::one()], |acc, f| pmul(&acc, f));
        if !is_zero_poly(&psub(&check, &d2)) {
            return None;
        }
        for (i, f) in factors.iter().enumerate() {
            let others = factors
                .iter()
                .enumerate()
                .filter(|(j, _)| *j != i)
                .fold(vec![Number::one()], |acc, (_, g)| pmul(&acc, g));
            let ni = pdivmod(&pmul(&c, &pinv_mod(&others, f)?), f).1;
            out.push(irreducible_piece(&ni, f, &xv)?);
        }
    }
    Some(add(out))
}
