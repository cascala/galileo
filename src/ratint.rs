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
        return Some((
            vec![Number::zero()],
            vec![Number::one()],
            a.to_vec(),
            d.to_vec(),
        ));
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
        4 => quartic_piece(n, f, x)
            .or_else(|| roots_piece(n, f, x))
            .or_else(|| atan_piece(n, f, x)),
        3 => roots_piece(n, f, x).or_else(|| atan_piece(n, f, x)),
        _ => atan_piece(n, f, x)
            .or_else(|| roots_piece(n, f, x))
            .or_else(|| rootsum_piece(n, f, x)),
    }
}

/// the logs at roots with no radical form: rootsum(f(t), t, s(t) log(x - t)) with
/// s = n/f' at the roots, a polynomial of degree < deg f
fn rootsum_piece(n: &[Number], f: &[Number], x: &Expr) -> Option<Expr> {
    let name = ["t", "u", "w"].into_iter().find(|t| !x.contains_sym(t))?;
    let t = Expr::sym(name);
    let s = pdivmod(&pmul(n, &pinv_mod(&pderiv(f), f)?), f).1;
    let term = simplify(&mul2(
        to_expr(&s, &t),
        func(Func::Log, sub(x.clone(), t.clone())),
    ));
    Some(Expr::Apply("rootsum".into(), vec![to_expr(f, &t), t, term]))
}

/// integral of (b x + c) / (x^2 + p x + q)
fn quadratic_piece(b: &Expr, c: &Expr, p: &Expr, q: &Expr, x: &Expr) -> Expr {
    let quad = add(vec![
        pow(x.clone(), Expr::int(2)),
        mul2(p.clone(), x.clone()),
        q.clone(),
    ]);
    let mut out = vec![];
    if !cas::is_zero(b) {
        out.push(mul2(div(b.clone(), Expr::int(2)), func(Func::Log, quad)));
    }
    let k = simplify(&sub(
        c.clone(),
        div(mul2(b.clone(), p.clone()), Expr::int(2)),
    ));
    if !cas::is_zero(&k) {
        let disc = simplify(&sub(
            mul2(Expr::int(4), q.clone()),
            pow(p.clone(), Expr::int(2)),
        ));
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
/// An irreducible quartic whose resolvent cubic has no rational root: split it
/// over the reals as (y^2 + a y + b)(y^2 - a y + c) in the depressed variable
/// y = x + c3/4, where u = a^2 is the positive root of the resolvent cubic, and
/// do all the algebra in Q(a) (polynomials in a modulo the minimal relation),
/// so that the answer is written in u and a = sqrt(u) only.
fn quartic_piece(n: &[Number], f: &[Number], x: &Expr) -> Option<Expr> {
    if deg(f) != 4 {
        return None;
    }
    let lead = f[4].clone();
    let f = monic(f);
    let n: Poly = n.iter().map(|c| c.div(&lead).unwrap()).collect();
    // depress: x = y - c3/4
    let shift = f[3].div(&Number::int(4)).unwrap();
    let back = |p: &[Number]| -> Poly {
        // p(y - shift) by Horner
        let mut out: Poly = vec![Number::zero()];
        for c in p.iter().rev() {
            out = padd(&pmul(&out, &[shift.neg(), Number::one()]), &[c.clone()]);
        }
        trim(out)
    };
    let fy = back(&f);
    let ny = back(&n);
    let (pp, qq, rr) = (fy[2].clone(), fy[1].clone(), fy[0].clone());
    if qq.is_zero() {
        return None;
    }
    // resolvent: u^3 + 2p u^2 + (p^2 - 4r) u - q^2
    let two = Number::int(2);
    let cubic = vec![
        qq.mul(&qq).neg(),
        pp.mul(&pp).sub(Number::int(4).mul(&rr)),
        two.mul(&pp),
        Number::one(),
    ];
    let (rr0, _) = cas::rational_roots(&cubic);
    if !rr0.is_empty() {
        return None;
    }
    // u: the largest real root, as radicals
    let roots = cas::poly_roots(&cubic.iter().cloned().map(Num).collect::<Vec<_>>()).ok()?;
    let mut best: Option<(f64, Expr)> = None;
    for r in roots {
        let (_, im) = re_im(&r)?;
        if crate::numeric::value(&im).abs() > 1e-9 {
            continue;
        }
        let v = crate::numeric::value(&r);
        if v.is_finite() && best.as_ref().is_none_or(|(b, _)| v > *b) {
            best = Some((v, r));
        }
    }
    let (uv, uexpr) = best?;
    if uv <= 0.0 {
        return None;
    }
    // Q(a): polynomials in a modulo M(a) = cubic(a^2)
    let mut m: Poly = vec![Number::zero(); 7];
    for (k, c) in cubic.iter().enumerate() {
        m[2 * k] = c.clone();
    }
    let km = |a: &[Number], b: &[Number]| pdivmod(&pmul(a, b), &m).1;
    let av: Poly = vec![Number::zero(), Number::one()];
    let inv_a = pinv_mod(&av, &m)?;
    let u: Poly = km(&av, &av);
    let half = Number::rat(1, 2).unwrap();
    // b = (p + u - q/a)/2, c = (p + u + q/a)/2
    let pu = padd(&[pp.clone()], &u);
    let qa = pscale(&inv_a, &qq);
    let bq = pscale(&psub(&pu, &qa), &half);
    let cq = pscale(&padd(&pu, &qa), &half);
    let s = pdivmod(&pmul(&ny, &pinv_mod(&pderiv(&fy), &fy)?), &fy).1;
    let aval = uv.sqrt();
    let kval = |e: &[Number]| {
        e.iter()
            .enumerate()
            .map(|(k, c)| c.to_f64() * aval.powi(k as i32))
            .sum::<f64>()
    };
    // an element of Q(a) as f0(u) + a f1(u)
    let (us, as_) = (Expr::sym("\u{1d462}"), Expr::sym("\u{1d44e}"));
    let kexpr = |e: &[Number]| -> Expr {
        let mut even = vec![];
        let mut odd = vec![];
        for (k, c) in e.iter().enumerate() {
            if c.is_zero() {
                continue;
            }
            let t = mul2(Num(c.clone()), pow(us.clone(), Expr::int((k / 2) as i128)));
            if k % 2 == 0 {
                even.push(t)
            } else {
                odd.push(t)
            }
        }
        add2(add(even), mul2(as_.clone(), add(odd)))
    };
    let y = Expr::sym("\u{1d466}");
    let mut out = vec![];
    for (pq, cq) in [(av.clone(), bq), (pscale(&av, &Number::int(-1)), cq)] {
        // s mod y^2 + P y + C: coefficients in Q(a), from the top down
        let mut co: Vec<Poly> = s.iter().map(|c| vec![c.clone()]).collect();
        while co.len() > 2 {
            let top = co.pop().unwrap();
            let k = co.len();
            co[k - 1] = psub(&co[k - 1], &km(&top, &pq));
            co[k - 2] = psub(&co[k - 2], &km(&top, &cq));
        }
        while co.len() < 2 {
            co.push(vec![Number::zero()]);
        }
        let (beta, alpha) = (co[0].clone(), co[1].clone());
        let mm = pscale(&pq, &Number::rat(-1, 2).unwrap());
        let logc = padd(&beta, &km(&alpha, &mm));
        let g2 = psub(&cq, &pscale(&km(&pq, &pq), &Number::rat(1, 4).unwrap()));
        let quad = add(vec![
            pow(y.clone(), Expr::int(2)),
            mul2(kexpr(&pq), y.clone()),
            kexpr(&cq),
        ]);
        if !is_zero_poly(&logc) {
            out.push(mul2(kexpr(&logc), func(Func::Log, quad.clone())));
        }
        if is_zero_poly(&alpha) {
            continue;
        }
        let gv = kval(&g2);
        let ym = sub(y.clone(), kexpr(&mm));
        if gv > 0.0 {
            let g = sqrt(kexpr(&g2));
            out.push(mul(vec![
                Expr::int(-2),
                kexpr(&alpha),
                g.clone(),
                func(Func::Atan, div(ym, g)),
            ]));
        } else if gv < 0.0 {
            let d = sqrt(kexpr(&pscale(&g2, &Number::int(-1))));
            out.push(mul(vec![
                kexpr(&alpha),
                d.clone(),
                func(Func::Log, div(sub(ym.clone(), d.clone()), add2(ym, d))),
            ]));
        } else {
            return None;
        }
    }
    // simplify with u and a as names, then put their values in without simplifying again
    let r = simplify(&add(out));
    let r = if shift.is_zero() {
        r
    } else {
        calc::subst(&r, "\u{1d466}", &add2(x.clone(), Num(shift)))
    };
    let r = put(&r, "\u{1d466}", x);
    let r = put(&r, "\u{1d44e}", &sqrt(uexpr.clone()));
    Some(put(&r, "\u{1d462}", &uexpr))
}

/// replace a name by a value, leaving the rest as it is
fn put(e: &Expr, name: &str, by: &Expr) -> Expr {
    match e {
        Sym(s) if s == name => by.clone(),
        _ => e.map_children(&mut |c| put(c, name, by)),
    }
}

fn roots_piece(n: &[Number], f: &[Number], x: &Expr) -> Option<Expr> {
    let coeffs: Vec<Expr> = f.iter().cloned().map(Num).collect();
    let roots = match binomial_roots(f) {
        Some(r) => r,
        None => cas::poly_roots(&coeffs).ok()?,
    };
    if roots.len() != deg(f) || roots.iter().any(calc::has_decimal) {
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
        let check = factors
            .iter()
            .fold(vec![Number::one()], |acc, f| pmul(&acc, f));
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

// ---------- residues +-i a: sums of arctangents of polynomials ----------
//
// When every residue n(r)/f'(r) of n/f is a purely imaginary rational i a, the log part is
// a (log(P + iQ) - log(P - iQ)) i with P + iQ = gcd(f, n - i a f') over Q(i), and the
// real form is a sum of arctangents of polynomials (Rioboo's conversion, so the result
// has no jumps).

/// polynomials over Q(i): (real part, imaginary part) of each coefficient
type GPoly = Vec<(Number, Number)>;

fn gtrim(mut p: GPoly) -> GPoly {
    while p.len() > 1 && p.last().is_some_and(|(a, b)| a.is_zero() && b.is_zero()) {
        p.pop();
    }
    p
}

fn gmul_c(a: &(Number, Number), b: &(Number, Number)) -> (Number, Number) {
    (
        a.0.mul(b.0.clone()).sub(a.1.mul(b.1.clone())),
        a.0.mul(b.1.clone()).add(a.1.mul(b.0.clone())),
    )
}

fn ginv_c(a: &(Number, Number)) -> Option<(Number, Number)> {
    let n = a.0.mul(a.0.clone()).add(a.1.mul(a.1.clone()));
    if n.is_zero() {
        return None;
    }
    Some((a.0.div(&n)?, a.1.neg().div(&n)?))
}

fn gzero(p: &GPoly) -> bool {
    p.iter().all(|(a, b)| a.is_zero() && b.is_zero())
}

fn gmod(p: &GPoly, d: &GPoly) -> Option<GPoly> {
    let mut r = gtrim(p.clone());
    let d = gtrim(d.clone());
    let inv = ginv_c(d.last()?)?;
    while r.len() >= d.len() && !gzero(&r) {
        let k = r.len() - d.len();
        let c = gmul_c(r.last()?, &inv);
        for (i, di) in d.iter().enumerate() {
            let t = gmul_c(&c, di);
            r[i + k] = (r[i + k].0.sub(t.0), r[i + k].1.sub(t.1));
        }
        r.pop();
        r = gtrim(r);
    }
    Some(r)
}

fn ggcd(a: &GPoly, b: &GPoly) -> Option<GPoly> {
    let (mut a, mut b) = (gtrim(a.clone()), gtrim(b.clone()));
    while !gzero(&b) {
        let r = gmod(&a, &b)?;
        a = b;
        b = r;
    }
    let inv = ginv_c(a.last()?)?;
    Some(a.iter().map(|c| gmul_c(c, &inv)).collect())
}

/// Rioboo's LogToAtan: f with f' = (i log((A + iB)/(A - iB)))'
fn log_to_atan(a: &[Number], b: &[Number], x: &Expr, depth: usize) -> Option<Expr> {
    if depth > 20 || is_zero_poly(b) {
        return None;
    }
    let (q, r) = pdivmod(a, b);
    if is_zero_poly(&r) {
        return Some(mul2(Expr::int(2), func(Func::Atan, to_expr(&q, x))));
    }
    if deg(a) < deg(b) {
        let nb: Poly = b.iter().map(|c| c.neg()).collect();
        return log_to_atan(&nb, a, x, depth + 1);
    }
    // B D - A C = G
    let na: Poly = a.iter().map(|c| c.neg()).collect();
    let (d, c, g) = extgcd(b, &na);
    let top = padd(&pmul(a, &d), &pmul(b, &c));
    let (q, r) = pdivmod(&top, &g);
    if !is_zero_poly(&r) {
        return None;
    }
    let rest = log_to_atan(&d, &c, x, depth + 1)?;
    Some(add2(
        mul2(Expr::int(2), func(Func::Atan, to_expr(&q, x))),
        rest,
    ))
}

fn atan_piece(n: &[Number], f: &[Number], x: &Expr) -> Option<Expr> {
    let fd = pderiv(f);
    let fl: Vec<f64> = f.iter().map(|c| c.to_f64()).collect();
    let roots = crate::control::roots(&fl)?;
    let ev = |p: &[Number], z: &crate::cnum::C| -> crate::cnum::C {
        let mut acc = crate::cnum::C { re: 0.0, im: 0.0 };
        for c in p.iter().rev() {
            acc = crate::cnum::C {
                re: acc.re * z.re - acc.im * z.im + c.to_f64(),
                im: acc.re * z.im + acc.im * z.re,
            };
        }
        acc
    };
    // the residues, as rationals i a with small denominators
    let mut alphas: Vec<Number> = vec![];
    for z in &roots {
        let z = &crate::cnum::C { re: z.0, im: z.1 };
        let (nv, dv) = (ev(n, z), ev(&fd, z));
        let m = dv.re * dv.re + dv.im * dv.im;
        let (re, im) = (
            (nv.re * dv.re + nv.im * dv.im) / m,
            (nv.im * dv.re - nv.re * dv.im) / m,
        );
        if re.abs() > 1e-9 * (1.0 + im.abs()) {
            return None;
        }
        let q = (1..=60).find_map(|den: i128| {
            let num = (im * den as f64).round();
            if (im * den as f64 - num).abs() < 1e-8 {
                Number::int(num as i128).div(Number::int(den))
            } else {
                None
            }
        })?;
        if q.is_zero() {
            return None;
        }
        if !q.is_negative() && !alphas.contains(&q) {
            alphas.push(q);
        }
    }
    let mut out = vec![];
    let fg: GPoly = f.iter().map(|c| (c.clone(), Number::zero())).collect();
    for a in alphas {
        // gcd(f, n - i a f')
        let h: GPoly = (0..n.len().max(fd.len()))
            .map(|i| {
                let ni = n.get(i).cloned().unwrap_or_else(Number::zero);
                let di = fd.get(i).cloned().unwrap_or_else(Number::zero);
                (ni, di.mul(a.clone()).neg())
            })
            .collect();
        let g = ggcd(&fg, &h)?;
        if g.len() < 2 {
            return None;
        }
        let p: Poly = trim(g.iter().map(|c| c.0.clone()).collect());
        let q: Poly = trim(g.iter().map(|c| c.1.clone()).collect());
        // a i (log(P + iQ) - log(P - iQ)) = a LogToAtan(P, Q)
        out.push(mul2(Num(a), log_to_atan(&p, &q, x, 0)?));
    }
    if out.is_empty() {
        return None;
    }
    Some(add(out))
}

/// the roots of x^n + 1, e^(i pi (2k + 1)/n), in radicals by halving angles
fn binomial_roots(f: &[Number]) -> Option<Vec<Expr>> {
    let n = deg(f);
    if n < 5 || !f[0].is_one() || !f[n].is_one() || f[1..n].iter().any(|c| !c.is_zero()) {
        return None;
    }
    let mut out = vec![];
    for k in 0..n as i128 {
        let (c, s) = cos_sin(2 * k + 1, n as i128)?;
        out.push(add2(c, mul2(Expr::Const(crate::expr::Const::I), s)));
    }
    Some(out)
}

/// cos and sin of p pi/q in radicals: known values, else cos t = +-sqrt((1 + cos 2t)/2)
fn cos_sin(p: i128, q: i128) -> Option<(Expr, Expr)> {
    let t = mul2(rat(p, q), Expr::Const(crate::expr::Const::Pi));
    let (c, s) = (
        simplify(&func(Func::Cos, t.clone())),
        simplify(&func(Func::Sin, t)),
    );
    let trig = |e: &Expr| e.contains_func(Func::Cos) || e.contains_func(Func::Sin);
    if !trig(&c) && !trig(&s) {
        return Some((c, s));
    }
    if q % 2 != 0 || q > 64 {
        return None;
    }
    let (c2, _) = cos_sin(p, q / 2)?;
    let th = p as f64 * std::f64::consts::PI / q as f64;
    let half = |sign: i128| {
        simplify(&sqrt(div(
            add2(Expr::one(), mul2(Expr::int(sign), c2.clone())),
            Expr::int(2),
        )))
    };
    let sg = |v: f64| if v < 0.0 { Expr::int(-1) } else { Expr::one() };
    Some((mul2(sg(th.cos()), half(1)), mul2(sg(th.sin()), half(-1))))
}
/// n/d as a polynomial modulo p (exact coefficients, ascending): n times the inverse of d
/// modulo p, reduced; None when d and p share a factor
pub fn reduce_mod(n: &[Number], d: &[Number], p: &[Number]) -> Option<Vec<Number>> {
    let inv = pinv_mod(&pdivmod(d, p).1, p)?;
    Some(pdivmod(&pmul(n, &inv), p).1)
}

/// a b modulo p (exact coefficients, ascending)
pub fn mul_mod(a: &[Number], b: &[Number], p: &[Number]) -> Vec<Number> {
    pdivmod(&pmul(a, b), p).1
}

/// the derivative of a polynomial (exact coefficients, ascending)
pub fn deriv_poly(p: &[Number]) -> Vec<Number> {
    pderiv(p)
}
