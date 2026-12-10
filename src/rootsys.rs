//! Sums over the common roots of a system of polynomial equations,
//! rootsum([f1, ..., fn], [x1, ..., xn], h).
//!
//! * An equation linear in one unknown (with a coefficient free of the unknowns) is solved
//!   for it and substituted, until one polynomial in one unknown is left: then the plain
//!   rootsum(p, t, h) applies.
//! * With rational coefficients the sum is a trace (Stickelberger): in the quotient ring
//!   Q[x1, ..., xn]/(f1, ..., fn), a finite-dimensional space when there are finitely many
//!   common roots, multiplication by h is a linear map, and its trace is the sum of h over
//!   the common roots, each counted with its multiplicity.

use crate::build::*;
use crate::calc::{self, simplify, subst};
use crate::cas;
use crate::expr::Expr;
use crate::groebner::{Mono, Order, Poly, Ring};
use num_rational::BigRational;
use num_traits::{One, Zero};

type R<T> = Result<T, String>;

/// One step of elimination: an equation linear in one unknown, solved and substituted.
/// Returns the equations left, the unknowns left, h after substitution and a description.
pub fn eliminate(
    fs: &[Expr],
    vars: &[String],
    h: &Expr,
) -> Option<(Vec<Expr>, Vec<String>, Expr, String)> {
    // a number in front first (y - m x - c: y = m x + c), then any coefficient free of
    // the unknowns
    for pass in 0..2 {
        for (i, f) in fs.iter().enumerate() {
            for (j, v) in vars.iter().enumerate() {
                let Some(c) = cas::poly_coeffs(&calc::expand(f), v) else {
                    continue;
                };
                if c.len() != 2 || cas::is_zero(&c[1]) || vars.iter().any(|w| c[1].contains_sym(w))
                {
                    continue;
                }
                if pass == 0 && c[1].num().is_none() {
                    continue;
                }
                let val = simplify(&neg(div(c[0].clone(), c[1].clone())));
                let rest: Vec<Expr> = fs
                    .iter()
                    .enumerate()
                    .filter(|(k, _)| *k != i)
                    .map(|(_, g)| simplify(&subst(g, v, &val)))
                    .collect();
                let vs: Vec<String> = vars
                    .iter()
                    .enumerate()
                    .filter(|(k, _)| *k != j)
                    .map(|(_, w)| w.clone())
                    .collect();
                let how = format!("{} = {}", v, crate::print::show(&val));
                return Some((rest, vs, simplify(&subst(h, v, &val)), how));
            }
        }
    }
    None
}

/// the sum of h = a/b over the common roots by the trace of multiplication, when every
/// coefficient is rational; Ok(None) when they are not
pub fn trace_sum(fs: &[Expr], vars: &[String], h: &Expr) -> R<Option<(Expr, usize)>> {
    let ring = Ring {
        p: None,
        order: Order::Grevlex,
    };
    let to_poly = |e: &Expr| -> Option<Poly> {
        let ts = crate::factor_cmd::terms_of(&calc::expand(e), vars)?;
        ring.poly(
            ts.into_iter()
                .map(|(m, c)| (m.into_iter().map(|k| k as u32).collect(), c))
                .collect(),
        )
        .ok()
    };
    let Some(polys) = fs.iter().map(to_poly).collect::<Option<Vec<_>>>() else {
        return Ok(None);
    };
    let (a, b) = calc::num_den(&calc::together(h));
    let (Some(pa), Some(pb)) = (to_poly(&a), to_poly(&b)) else {
        return Ok(None);
    };
    let g = ring.groebner(polys)?;
    if g.iter()
        .any(|f| f.len() == 1 && f[0].0.iter().all(|&k| k == 0))
    {
        return Err("rootsum: the equations have no common solution".into());
    }
    let n = vars.len();
    if !crate::groebner::zero_dimensional(&g, n) {
        return Err("rootsum: the equations have infinitely many common solutions".into());
    }
    let basis = standard_monomials(&g, n);
    if basis.len() > 200 {
        return Ok(None);
    }
    // the matrix of multiplication by p in the basis of standard monomials
    let matrix = |p: &Poly| -> Vec<Vec<BigRational>> {
        let mut m = vec![vec![BigRational::zero(); basis.len()]; basis.len()];
        for (col, mono) in basis.iter().enumerate() {
            let r = ring.mul_rem(p, &vec![(mono.clone(), BigRational::one())], &g);
            for (mm, c) in r {
                if let Some(row) = basis.iter().position(|x| *x == mm) {
                    m[row][col] = c;
                }
            }
        }
        m
    };
    let ma = matrix(&pa);
    let mb = matrix(&pb);
    // trace(M_a M_b^-1) = trace(M_b^-1 M_a): solve M_b X = M_a
    let to_e = |m: &Vec<Vec<BigRational>>| -> Vec<Vec<Expr>> {
        m.iter()
            .map(|r| {
                r.iter()
                    .map(|c| Expr::Num(crate::num::Number::from_big(c.clone())))
                    .collect()
            })
            .collect()
    };
    let x = if pb.len() == 1 && pb[0].0.iter().all(|&k| k == 0) {
        let c = Expr::Num(crate::num::Number::from_big(pb[0].1.clone()));
        to_e(&ma)
            .into_iter()
            .map(|r| r.into_iter().map(|v| div(v, c.clone())).collect())
            .collect()
    } else {
        crate::linalg::solve(&to_e(&mb), &to_e(&ma))
            .map_err(|_| "rootsum: the denominator of h is 0 at a common root".to_string())?
    };
    let tr = add((0..basis.len()).map(|i| x[i][i].clone()).collect());
    Ok(Some((simplify(&tr), basis.len())))
}

/// the monomials that no leading term divides: a basis of the quotient ring
fn standard_monomials(g: &[Poly], n: usize) -> Vec<Mono> {
    let lead: Vec<&Mono> = g
        .iter()
        .filter(|f| !f.is_empty())
        .map(|f| &f[0].0)
        .collect();
    let divides = |a: &Mono, b: &Mono| a.iter().zip(b).all(|(x, y)| x <= y);
    let mut out = vec![];
    let mut stack = vec![vec![0u32; n]];
    while let Some(m) = stack.pop() {
        if out.contains(&m) || lead.iter().any(|l| divides(l, &m)) || out.len() > 400 {
            continue;
        }
        for i in 0..n {
            let mut up = m.clone();
            up[i] += 1;
            stack.push(up);
        }
        out.push(m);
    }
    out.sort();
    out
}

/// sum of g(t)/(u + v t) over the roots t of p, g a polynomial and v a number: with
/// x0 = -u/v this is -(1/v) sum g(r)/(x0 - r) = -(1/v) N(x0)/p(x0), N = g p' mod p
/// (partial fractions read backwards). So d/dx of the logs in an integral gives back
/// the integrand.
pub fn pole_sum(p: &Expr, t: &str, f: &Expr) -> Option<Expr> {
    use crate::num::Number;
    let exact = |e: &Expr| -> Option<Vec<Number>> {
        cas::poly_coeffs(&calc::expand(e), t)?
            .iter()
            .map(|c| c.num().filter(|n| n.is_exact()))
            .collect()
    };
    let pc = exact(p)?;
    let (g, d) = calc::num_den(&calc::together(f));
    let gc = exact(&g)?;
    let dc = cas::poly_coeffs(&calc::expand(&d), t)?;
    if dc.len() != 2 || dc[1].num().is_none() || cas::is_zero(&dc[1]) {
        return None;
    }
    let v = dc[1].clone();
    let x0 = simplify(&neg(div(dc[0].clone(), v.clone())));
    if !x0.symbols().iter().any(|s| s != t) {
        return None;
    }
    let nc = crate::ratint::mul_mod(&gc, &crate::ratint::deriv_poly(&pc), &pc);
    let at = |c: &[Number]| {
        add(c
            .iter()
            .enumerate()
            .map(|(k, a)| mul2(Expr::Num(a.clone()), pow(x0.clone(), Expr::int(k as i128))))
            .collect())
    };
    Some(simplify(&neg(div(div(at(&nc), at(&pc)), v))))
}
