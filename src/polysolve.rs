//! Systems of polynomial equations with rational coefficients, solved through a Gröbner
//! basis. The basis decides the shape of the solution set before anything is solved:
//!
//! * a basis [1] proves that the equations have no common solution, real or complex;
//! * a basis without a pure power of every unknown among its leading terms means infinitely
//!   many solutions (left to elimination, which writes them as families);
//! * otherwise the solutions are finitely many, and the monomials no leading term divides
//!   (the standard monomials) are a basis of the quotient ring Q[x1..xn]/I. Their number
//!   counts the complex solutions with multiplicity.
//!
//! Then, in the quotient ring, multiplication by xk is a matrix. Its minimal polynomial is
//! the eliminant of xk; adding the squarefree parts of these eliminants gives the radical
//! ideal (Seidenberg's lemma), one point per solution. For a linear form u that takes a
//! different value at each solution (an unknown alone if that already works) the powers
//! 1, u, ..., u^(N-1) are a basis too (shape lemma), so u has an eliminant g of degree N
//! and every unknown is a polynomial in u: xk = hk(u). The solutions are then hk(r) for
//! the roots r of g, exact where the factors of g have degree 4 or less, otherwise numeric
//! and polished by Newton's method on the original equations.

use crate::build::*;
use crate::calc::simplify;
use crate::cnum::C;
use crate::expr::Expr;
use crate::groebner::{Echelon, Mono, Order, Poly, Ring, standard_monomials, zero_dimensional};
use crate::num::Number;
use num_bigint::BigInt;
use num_integer::Integer;
use num_rational::BigRational;
use num_traits::{One, Signed, ToPrimitive, Zero};
use std::collections::HashMap;

/// stop when the quotient ring is larger than this (that many solutions)
const MAX_SOLUTIONS: usize = 300;
/// an exact root longer than this is shown as a number
const MAX_EXACT_SIZE: usize = 250;

pub enum Outcome {
    /// the Gröbner basis is [1]
    NoSolution,
    /// infinitely many solutions
    Infinite,
    /// every solution, each once; `count` counts them with multiplicity
    Points { count: usize, sols: Vec<Vec<Expr>> },
}

/// The polynomials of eqs in the unknowns vars, when every coefficient is rational
pub fn to_polys(eqs: &[Expr], vars: &[String], ring: &Ring) -> Option<Vec<Poly>> {
    eqs.iter()
        .map(|e| {
            let ts = crate::factor_cmd::terms_of(e, vars)?;
            ring.poly(
                ts.into_iter()
                    .map(|(m, c)| (m.into_iter().map(|k| k as u32).collect(), c))
                    .collect(),
            )
            .ok()
        })
        .collect()
}

/// Solve eqs = 0 for vars; None when the coefficients are not all rational numbers or the
/// basis takes longer than `seconds`
pub fn solve(eqs: &[Expr], vars: &[String], seconds: f64) -> Option<Outcome> {
    let ring = Ring {
        p: None,
        order: Order::Grevlex,
    };
    let n = vars.len();
    let mut polys = to_polys(eqs, vars, &ring)?;
    if polys.iter().all(|p| p.is_empty()) {
        return Some(Outcome::Infinite);
    }
    let clock = crate::factorlab::Clock::start();
    let left = || seconds - clock.seconds().unwrap_or(0.0);
    let g = ring.groebner_within(polys.clone(), Some(left())).ok()?;
    if g.len() == 1 && g[0].len() == 1 && g[0][0].0.iter().all(|&e| e == 0) {
        return Some(Outcome::NoSolution);
    }
    if !zero_dimensional(&g, n) {
        return Some(Outcome::Infinite);
    }
    let mut q = Quotient::new(&ring, g, n)?;
    let count = q.basis.len();
    // the radical: add the squarefree part of each unknown's eliminant
    let mut added = false;
    for k in 0..n {
        let m = q.eliminant(&q.mult[k].clone())?;
        let sf = squarefree(&m);
        if sf.len() < m.len() {
            let mut t: Poly = vec![];
            for (d, c) in sf.iter().enumerate() {
                if !c.is_zero() {
                    let mut mono = vec![0u32; n];
                    mono[k] = d as u32;
                    t.push((mono, c.clone()));
                }
            }
            polys.push(ring.poly(t).ok()?);
            added = true;
        }
    }
    if added {
        let g = ring.groebner_within(polys, Some(left().max(0.5))).ok()?;
        q = Quotient::new(&ring, g, n)?;
    }
    // a separating linear form: an unknown alone, last unknown first, then mixtures
    let mut forms: Vec<Vec<i64>> = (0..n)
        .rev()
        .map(|k| (0..n).map(|j| (j == k) as i64).collect())
        .collect();
    for s in 1..=6i64 {
        forms.push((0..n).map(|j| 1 + ((j as i64 * (s + 1) + s) % 7)).collect());
    }
    let (form, gpoly, hs) = forms.into_iter().find_map(|c| q.shape(&c))?;
    let mut sols = roots_of_shape(&q, &gpoly, &hs, &form, eqs, vars)?;
    sols.sort_by(|a, b| {
        for (x, y) in a.iter().zip(b) {
            let (cx, cy) = (value(x), value(y));
            let o = cx.re.total_cmp(&cy.re).then(cx.im.total_cmp(&cy.im));
            if o.is_ne() {
                return o;
            }
        }
        std::cmp::Ordering::Equal
    });
    Some(Outcome::Points { count, sols })
}

/// the quotient ring: its basis of standard monomials and the matrices of multiplication by
/// each unknown (column j is x_k times basis[j])
struct Quotient {
    basis: Vec<Mono>,
    mult: Vec<Vec<Vec<BigRational>>>,
}

impl Quotient {
    fn new(ring: &Ring, g: Vec<Poly>, n: usize) -> Option<Quotient> {
        let basis = standard_monomials(&g, n, MAX_SOLUTIONS)?;
        let index: HashMap<&Mono, usize> = basis.iter().enumerate().map(|(i, m)| (m, i)).collect();
        let d = basis.len();
        let mut mult = vec![];
        for k in 0..n {
            let mut m = vec![vec![BigRational::zero(); d]; d];
            for (j, b) in basis.iter().enumerate() {
                let mut up = b.clone();
                up[k] += 1;
                let r = match index.get(&up) {
                    Some(&i) => vec![(basis[i].clone(), BigRational::one())],
                    None => ring.reduce(&vec![(up, BigRational::one())], &g),
                };
                for (mono, c) in r {
                    m[*index.get(&mono)?][j] = c;
                }
            }
            mult.push(m);
        }
        Some(Quotient { basis, mult })
    }

    fn one(&self) -> Vec<BigRational> {
        let mut v = vec![BigRational::zero(); self.basis.len()];
        v[0] = BigRational::one(); // the basis is sorted, so 1 comes first
        v
    }

    /// the minimal polynomial (coefficients from the constant up, monic) of the element
    /// whose multiplication matrix is m: the first power of it that depends on the lower ones
    fn eliminant(&self, m: &[Vec<BigRational>]) -> Option<Vec<BigRational>> {
        let mut ech = Echelon::new(self.basis.len());
        let mut v = self.one();
        for k in 0..=self.basis.len() {
            if let Some(c) = ech.express(&v) {
                let mut p: Vec<BigRational> = c.into_iter().map(|x| -x).collect();
                p.truncate(k);
                p.push(BigRational::one());
                return Some(p);
            }
            ech.push(v.clone());
            v = matvec(m, &v);
        }
        None
    }

    /// For u = sum c_k x_k: its eliminant g and each unknown as a polynomial in u, when u
    /// takes a different value at every solution (its powers span the quotient ring)
    fn shape(&self, c: &[i64]) -> Option<(Vec<i64>, Vec<BigRational>, Vec<Vec<BigRational>>)> {
        let d = self.basis.len();
        let mut mu = vec![vec![BigRational::zero(); d]; d];
        for (k, ck) in c.iter().enumerate() {
            if *ck == 0 {
                continue;
            }
            let ck = BigRational::from_integer((*ck).into());
            for i in 0..d {
                for j in 0..d {
                    if !self.mult[k][i][j].is_zero() {
                        mu[i][j] += &self.mult[k][i][j] * &ck;
                    }
                }
            }
        }
        let mut ech = Echelon::new(d);
        let mut v = self.one();
        for _ in 0..d {
            if ech.express(&v).is_some() {
                return None; // u has fewer values than there are solutions
            }
            ech.push(v.clone());
            v = matvec(&mu, &v);
        }
        let a = ech.express(&v)?;
        let mut g: Vec<BigRational> = a.into_iter().map(|x| -x).collect();
        g.push(BigRational::one());
        let one = self.one();
        let hs: Vec<Vec<BigRational>> = self
            .mult
            .iter()
            .map(|m| ech.express(&matvec(m, &one)))
            .collect::<Option<_>>()?;
        Some((c.to_vec(), g, hs))
    }
}

fn matvec(m: &[Vec<BigRational>], v: &[BigRational]) -> Vec<BigRational> {
    m.iter()
        .map(|row| {
            let mut s = BigRational::zero();
            for (a, b) in row.iter().zip(v) {
                if !a.is_zero() && !b.is_zero() {
                    s += a * b;
                }
            }
            s
        })
        .collect()
}

// ---------- univariate polynomials over Q, coefficients from the constant up ----------

fn trim(mut p: Vec<BigRational>) -> Vec<BigRational> {
    while p.last().is_some_and(|c| c.is_zero()) {
        p.pop();
    }
    p
}

fn rem(a: &[BigRational], b: &[BigRational]) -> Vec<BigRational> {
    let mut a = trim(a.to_vec());
    let b = trim(b.to_vec());
    let lb = b.last().unwrap().clone();
    while a.len() >= b.len() && !a.is_empty() {
        let f = a.last().unwrap().clone() / &lb;
        let s = a.len() - b.len();
        for (i, c) in b.iter().enumerate() {
            a[s + i] -= &f * c;
        }
        a.pop();
        a = trim(a);
    }
    a
}

fn gcd(a: &[BigRational], b: &[BigRational]) -> Vec<BigRational> {
    let (mut a, mut b) = (trim(a.to_vec()), trim(b.to_vec()));
    while !b.is_empty() {
        let r = rem(&a, &b);
        a = b;
        b = r;
    }
    a
}

fn quo(a: &[BigRational], b: &[BigRational]) -> Vec<BigRational> {
    let mut a = trim(a.to_vec());
    let b = trim(b.to_vec());
    let lb = b.last().unwrap().clone();
    if a.len() < b.len() {
        return vec![];
    }
    let mut q = vec![BigRational::zero(); a.len() - b.len() + 1];
    while a.len() >= b.len() && !a.is_empty() {
        let f = a.last().unwrap().clone() / &lb;
        let s = a.len() - b.len();
        for (i, c) in b.iter().enumerate() {
            a[s + i] -= &f * c;
        }
        q[s] = f;
        a.pop();
        a = trim(a);
    }
    q
}

/// p / gcd(p, p')
fn squarefree(p: &[BigRational]) -> Vec<BigRational> {
    let dp: Vec<BigRational> = p
        .iter()
        .enumerate()
        .skip(1)
        .map(|(k, c)| c * BigRational::from_integer(k.into()))
        .collect();
    let g = gcd(p, &dp);
    if g.len() <= 1 { p.to_vec() } else { quo(p, &g) }
}

fn to_integers(p: &[BigRational]) -> Vec<BigInt> {
    let l = p.iter().fold(BigInt::one(), |l, c| l.lcm(c.denom()));
    p.iter()
        .map(|c| (c * BigRational::from_integer(l.clone())).to_integer())
        .collect()
}

fn to_expr(p: &[BigRational], t: &str) -> Expr {
    add(p
        .iter()
        .enumerate()
        .filter(|(_, c)| !c.is_zero())
        .map(|(k, c)| {
            mul(vec![
                Expr::Num(Number::from_big(c.clone())),
                pow(Expr::sym(t), Expr::Num(Number::int(k as i128))),
            ])
        })
        .collect())
}

fn f64_of(c: &BigRational) -> f64 {
    c.to_f64().unwrap_or(f64::NAN)
}

fn horner(p: &[BigRational], z: C) -> C {
    let mut s = C::new(0.0, 0.0);
    for c in p.iter().rev() {
        s = s.mul(z).add(C::new(f64_of(c), 0.0));
    }
    s
}

/// all complex roots of a polynomial with float coefficients (Aberth's method), polished
fn complex_roots(p: &[f64]) -> Vec<C> {
    let n = p.len() - 1;
    if n == 0 {
        return vec![];
    }
    let lead = p[n];
    let a: Vec<f64> = p.iter().map(|c| c / lead).collect();
    let ev = |z: C| -> (C, C) {
        let (mut f, mut df) = (C::new(0.0, 0.0), C::new(0.0, 0.0));
        for c in a.iter().rev() {
            df = df.mul(z).add(f);
            f = f.mul(z).add(C::new(*c, 0.0));
        }
        (f, df)
    };
    // starting points on a circle of the size of the roots
    let r = a[..n]
        .iter()
        .enumerate()
        .map(|(k, c)| c.abs().powf(1.0 / (n - k) as f64))
        .fold(0.0, f64::max)
        .max(1e-3);
    let mut z: Vec<C> = (0..n)
        .map(|k| {
            let t = 2.0 * std::f64::consts::PI * k as f64 / n as f64 + 0.4;
            C::new(r * t.cos(), r * t.sin())
        })
        .collect();
    for _ in 0..800 {
        let mut moved: f64 = 0.0;
        for i in 0..n {
            let (f, df) = ev(z[i]);
            if f.abs() == 0.0 {
                continue;
            }
            let ratio = f.div(df);
            let mut s = C::new(0.0, 0.0);
            for j in 0..n {
                if j != i {
                    s = s.add(C::new(1.0, 0.0).div(z[i].sub(z[j])));
                }
            }
            let w = ratio.div(C::new(1.0, 0.0).sub(ratio.mul(s)));
            if w.re.is_finite() && w.im.is_finite() {
                z[i] = z[i].sub(w);
                moved = moved.max(w.abs() / (1.0 + z[i].abs()));
            }
        }
        if moved < 1e-15 {
            break;
        }
    }
    z
}

/// the solutions hk(r) over the roots r of g
fn roots_of_shape(
    q: &Quotient,
    g: &[BigRational],
    hs: &[Vec<BigRational>],
    form: &[i64],
    eqs: &[Expr],
    vars: &[String],
) -> Option<Vec<Vec<Expr>>> {
    let (_, factors) = crate::algfactor::factor_zpoly(&to_integers(g))?;
    let t = "u";
    let single = form.iter().filter(|c| **c != 0).count() == 1;
    let mut out = vec![];
    // for numeric roots: the transposed matrix of u and the vectors of the unknowns in
    // floats; a root r of g is an eigenvalue of M_u, and the left eigenvector holds the
    // values of the basis monomials at that solution (an eigenvector is far better
    // conditioned than the polynomials hk evaluated at r)
    let d = q.basis.len();
    let eigen = d <= MAX_EIGEN;
    let (mut mut_t, mut xv) = (vec![], vec![]);
    if eigen {
        let mut m = vec![vec![C::new(0.0, 0.0); d]; d];
        for (k, ck) in form.iter().enumerate() {
            for i in 0..d {
                for j in 0..d {
                    if *ck != 0 && !q.mult[k][i][j].is_zero() {
                        m[j][i] = m[j][i].add(C::new(*ck as f64 * f64_of(&q.mult[k][i][j]), 0.0));
                    }
                }
            }
        }
        mut_t = m;
        xv = q
            .mult
            .iter()
            .map(|mk| mk.iter().map(|row| f64_of(&row[0])).collect::<Vec<f64>>())
            .collect();
    }
    for (f, _) in factors {
        let p: Vec<BigRational> = f
            .iter()
            .map(|c| BigRational::from_integer(c.clone()))
            .collect();
        let d = p.len() - 1;
        // each unknown reduced mod the factor: a polynomial of degree < d in u
        let hp: Vec<Vec<BigRational>> = hs.iter().map(|h| trim(rem(h, &p))).collect();
        let mut done = false;
        if d <= 4 {
            if let Ok(rs) = crate::cas::solve(&to_expr(&p, t), t) {
                if rs.len() == d && rs.iter().all(|r| !crate::vcalc::has_float(r)) {
                    let pts: Vec<Vec<Expr>> = rs
                        .iter()
                        .map(|r| {
                            hp.iter()
                                .enumerate()
                                .map(|(k, h)| {
                                    // expanded, so every coordinate takes the same form
                                    let x = if single && form[k] != 0 {
                                        r.clone()
                                    } else {
                                        crate::calc::subst(&to_expr(h, t), t, r)
                                    };
                                    simplify(&crate::calc::expand(&x))
                                })
                                .collect()
                        })
                        .collect();
                    if pts.iter().flatten().all(|e| e.size() <= MAX_EXACT_SIZE) {
                        out.extend(pts);
                        done = true;
                    }
                }
            }
        }
        if !done {
            let pf: Vec<f64> = p.iter().map(f64_of).collect();
            for r in complex_roots(&pf) {
                let mut x: Vec<C> = match eigen.then(|| left_eigenvector(&mut_t, r)).flatten() {
                    Some(w) => xv
                        .iter()
                        .map(|e| {
                            w.iter()
                                .zip(e)
                                .fold(C::new(0.0, 0.0), |s, (a, b)| s.add(a.scale(*b)))
                        })
                        .collect(),
                    None => hp.iter().map(|h| horner(h, r)).collect(),
                };
                polish(eqs, vars, &mut x);
                out.push(x.into_iter().map(|z| number(z)).collect());
            }
        }
    }
    Some(out)
}

/// numeric solutions use eigenvectors up to this many solutions (the work grows as the 4th power)
const MAX_EIGEN: usize = 160;

/// the eigenvector of the (transposed) matrix for an eigenvalue near r, by inverse
/// iteration, scaled so its first entry (the monomial 1) is 1
fn left_eigenvector(mt: &[Vec<C>], r: C) -> Option<Vec<C>> {
    let d = mt.len();
    let mut lambda = r;
    let mut v: Vec<C> = (0..d).map(|i| C::new(1.0 + 0.1 * i as f64, 0.3)).collect();
    let mut last = f64::INFINITY;
    for _ in 0..6 {
        // shift a little off the estimate so the matrix is not exactly singular
        let eps = 1e-13 * (1.0 + lambda.abs());
        let shift = lambda.add(C::new(eps, eps));
        let mut a: Vec<Vec<C>> = mt.to_vec();
        for i in 0..d {
            a[i][i] = a[i][i].sub(shift);
        }
        let lu = lu_factor(a)?;
        for _ in 0..2 {
            v = lu_solve(&lu, &v);
            let m = v.iter().map(|z| z.abs()).fold(0.0, f64::max);
            if !(m.is_finite() && m > 0.0) {
                return None;
            }
            v = v.into_iter().map(|z| z.scale(1.0 / m)).collect();
        }
        // Rayleigh quotient: the eigenvalue this vector belongs to
        let av: Vec<C> = mt
            .iter()
            .map(|row| {
                row.iter()
                    .zip(&v)
                    .fold(C::new(0.0, 0.0), |s, (a, b)| s.add(a.mul(*b)))
            })
            .collect();
        let conj = |z: C| C::new(z.re, -z.im);
        let num = v
            .iter()
            .zip(&av)
            .fold(C::new(0.0, 0.0), |s, (a, b)| s.add(conj(*a).mul(*b)));
        let den = v.iter().fold(0.0, |s, a| s + a.abs().powi(2));
        lambda = num.scale(1.0 / den);
        let res = av
            .iter()
            .zip(&v)
            .map(|(a, b)| a.sub(lambda.mul(*b)).abs())
            .fold(0.0, f64::max);
        if res < 1e-14 * (1.0 + lambda.abs()) || res >= last {
            break;
        }
        last = res;
    }
    let v0 = v[0];
    if v0.abs() < 1e-300 {
        return None;
    }
    Some(v.into_iter().map(|z| z.div(v0)).collect())
}

struct Lu {
    a: Vec<Vec<C>>,
    perm: Vec<usize>,
}

fn lu_factor(mut a: Vec<Vec<C>>) -> Option<Lu> {
    let n = a.len();
    let mut perm: Vec<usize> = (0..n).collect();
    for c in 0..n {
        let p = (c..n).max_by(|&i, &j| a[i][c].abs().total_cmp(&a[j][c].abs()))?;
        a.swap(c, p);
        perm.swap(c, p);
        if a[c][c].abs() == 0.0 {
            a[c][c] = C::new(1e-300, 0.0);
        }
        for r in c + 1..n {
            let f = a[r][c].div(a[c][c]);
            a[r][c] = f;
            if f.abs() != 0.0 {
                for k in c + 1..n {
                    let s = f.mul(a[c][k]);
                    a[r][k] = a[r][k].sub(s);
                }
            }
        }
    }
    Some(Lu { a, perm })
}

fn lu_solve(lu: &Lu, b: &[C]) -> Vec<C> {
    let n = b.len();
    let mut y: Vec<C> = lu.perm.iter().map(|&i| b[i]).collect();
    for i in 0..n {
        for k in 0..i {
            let s = lu.a[i][k].mul(y[k]);
            y[i] = y[i].sub(s);
        }
    }
    for i in (0..n).rev() {
        for k in i + 1..n {
            let s = lu.a[i][k].mul(y[k]);
            y[i] = y[i].sub(s);
        }
        y[i] = y[i].div(lu.a[i][i]);
    }
    y
}

/// a complex number as an expression, real when the imaginary part is rounding noise
fn number(z: C) -> Expr {
    let tiny = 1e-12 * (1.0 + z.abs());
    let re = if z.re.abs() < tiny { 0.0 } else { z.re };
    if z.im.abs() <= tiny {
        Expr::Num(Number::Float(re))
    } else {
        from_gauss(Number::Float(re), Number::Float(z.im))
    }
}

/// the value of a (number) expression
pub fn value(e: &Expr) -> C {
    crate::cnum::ceval(e, &[]).unwrap_or(C::new(f64::NAN, 0.0))
}

/// Newton's method (Gauss-Newton when there are more equations than unknowns) on the
/// original equations, from a point found through the eliminant
fn polish(eqs: &[Expr], vars: &[String], x: &mut [C]) {
    let derivs: Vec<Vec<Expr>> = eqs
        .iter()
        .map(|e| vars.iter().map(|v| crate::calc::deriv(e, v)).collect())
        .collect();
    let at = |e: &Expr, x: &[C]| -> C {
        let env: Vec<(&str, C)> = vars
            .iter()
            .map(|v| v.as_str())
            .zip(x.iter().copied())
            .collect();
        crate::cnum::ceval(e, &env).unwrap_or(C::new(f64::NAN, 0.0))
    };
    let norm = |x: &[C]| eqs.iter().map(|e| at(e, x).abs().powi(2)).sum::<f64>();
    let mut best = norm(x);
    let n = vars.len();
    for _ in 0..8 {
        if !best.is_finite() || best == 0.0 {
            return;
        }
        let f: Vec<C> = eqs.iter().map(|e| at(e, x)).collect();
        let j: Vec<Vec<C>> = derivs
            .iter()
            .map(|row| row.iter().map(|d| at(d, x)).collect())
            .collect();
        // (J^H J) dx = -J^H f
        let conj = |z: C| C::new(z.re, -z.im);
        let mut a = vec![vec![C::new(0.0, 0.0); n + 1]; n];
        for r in 0..n {
            for c in 0..n {
                let mut s = C::new(0.0, 0.0);
                for k in 0..eqs.len() {
                    s = s.add(conj(j[k][r]).mul(j[k][c]));
                }
                a[r][c] = s;
            }
            let mut s = C::new(0.0, 0.0);
            for k in 0..eqs.len() {
                s = s.sub(conj(j[k][r]).mul(f[k]));
            }
            a[r][n] = s;
        }
        let Some(dx) = gauss_solve(a) else { return };
        let trial: Vec<C> = x.iter().zip(&dx).map(|(a, b)| a.add(*b)).collect();
        let v = norm(&trial);
        if v.is_finite() && v < best {
            best = v;
            x.copy_from_slice(&trial);
        } else {
            return;
        }
    }
}

fn gauss_solve(mut a: Vec<Vec<C>>) -> Option<Vec<C>> {
    let n = a.len();
    for c in 0..n {
        let p = (c..n).max_by(|&i, &j| a[i][c].abs().total_cmp(&a[j][c].abs()))?;
        if a[p][c].abs() < 1e-300 {
            return None;
        }
        a.swap(c, p);
        for r in 0..n {
            if r != c {
                let f = a[r][c].div(a[c][c]);
                for k in c..=n {
                    let s = f.mul(a[c][k]);
                    a[r][k] = a[r][k].sub(s);
                }
            }
        }
    }
    Some((0..n).map(|i| a[i][n].div(a[i][i])).collect())
}
