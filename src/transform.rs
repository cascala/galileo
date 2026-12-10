//! Integral transforms: the Fourier transform and its inverse, the
//! z-transform and its inverse, and convolution.
//!
//! Conventions: F(w) = integral over the whole line of f(t) e^(-i w t) dt,
//! with w the angular frequency, and f(t) = (1/2 pi) integral of
//! F(w) e^(i w t) dw. The z-transform is the one-sided
//! F(z) = sum over n >= 0 of f(n) z^(-n).
//!
//! The Fourier transform works term by term with the rules a course uses:
//! linearity, t^n f <-> i^n F^(n), e^(i b t) f <-> F(w - b) (sines and cosines
//! are written as exponentials first), Gaussians (completing the square),
//! one-sided signals heaviside(t) f(t) through the Laplace transform at
//! s = i w, e^(-a |t|), dirac, constants, 1/t^n, and rational functions by
//! residues.

use crate::build::*;
use crate::calc::{self, simplify, subst};
use crate::cas::{self, R};
use crate::expr::{Const, Expr, Func};
use crate::numeric;
use Expr::*;

fn i() -> Expr {
    Const(Const::I)
}

fn is_app(e: &Expr, name: &str) -> Option<Expr> {
    match e {
        Apply(f, a) if f == name && a.len() == 1 => Some(a[0].clone()),
        _ => None,
    }
}

/// sin(u), cos(u) with u containing t -> exponentials
pub fn euler(e: &Expr, t: &str) -> Expr {
    let e = e.map_children(&mut |c| euler(c, t));
    match &e {
        Func(Func::Sin, u) if u.contains_sym(t) => div(
            sub(
                exp(mul2(i(), (**u).clone())),
                exp(mul2(neg(i()), (**u).clone())),
            ),
            mul2(Expr::int(2), i()),
        ),
        Func(Func::Cos, u) if u.contains_sym(t) => div(
            add2(
                exp(mul2(i(), (**u).clone())),
                exp(mul2(neg(i()), (**u).clone())),
            ),
            Expr::int(2),
        ),
        Func(Func::Sinh, u) if u.contains_sym(t) => div(
            sub(exp((**u).clone()), exp(neg((**u).clone()))),
            Expr::int(2),
        ),
        Func(Func::Cosh, u) if u.contains_sym(t) => div(
            add2(exp((**u).clone()), exp(neg((**u).clone()))),
            Expr::int(2),
        ),
        _ => e,
    }
}

/// exp(i u) -> cos(u) + i sin(u), so real results print with sin and cos
pub fn de_euler(e: &Expr) -> Expr {
    let e = e.map_children(&mut |c| de_euler(c));
    if let Pow(b, p) = &e {
        if **b == Const(Const::E) {
            if let Some((re, im)) = re_im(p) {
                if !cas::is_zero(&im) {
                    let mag = if cas::is_zero(&re) {
                        Expr::one()
                    } else {
                        exp(re)
                    };
                    return mul2(
                        mag,
                        add2(func(Func::Cos, im.clone()), mul2(i(), func(Func::Sin, im))),
                    );
                }
            }
        }
    }
    e
}

fn re_im(e: &Expr) -> Option<(Expr, Expr)> {
    let tg = "\u{1d456}";
    fn repl(e: &Expr, t: &str) -> Expr {
        if *e == Const(Const::I) {
            return Expr::sym(t);
        }
        e.map_children(&mut |c| repl(c, t))
    }
    let c = cas::poly_coeffs(&calc::expand(&repl(&calc::expand(e), tg)), tg)?;
    match c.len() {
        1 => Some((simplify(&c[0]), Expr::zero())),
        2 => Some((simplify(&c[0]), simplify(&c[1]))),
        _ => None,
    }
}

/// the simplest of a few equivalent forms
fn best(e: &Expr) -> Expr {
    let a = simplify(e);
    let mut pick = a.clone();
    let de = de_euler(&a);
    let (nn, dd) = calc::num_den(&calc::together(&a));
    let nd = simplify(&div(
        simplify(&calc::expand(&de_euler(&calc::expand(&nn)))),
        simplify(&calc::expand(&de_euler(&calc::expand(&dd)))),
    ));
    for b in [
        simplify(&calc::expand(&de)),
        simplify(&calc::together(&simplify(&de))),
        nd,
    ] {
        if b.size() < pick.size() || (pick.contains_const_i() && !b.contains_const_i()) {
            pick = b;
        }
    }
    let f = calc::factor(&pick);
    if f.size() < pick.size() { f } else { pick }
}

fn factors_of(e: &Expr) -> Vec<Expr> {
    match e {
        Mul(f) => f.clone(),
        o => vec![o.clone()],
    }
}

/// Fourier transform of f(t), as a function of w
pub fn fourier(f: &Expr, t: &str, w: &str) -> R<Expr> {
    let e = calc::expand(&euler(f, t));
    let terms = match &e {
        Add(v) => v.clone(),
        o => vec![o.clone()],
    };
    let mut out = vec![];
    for term in terms {
        if let Some(r) = ft_term(&term, t, w, 0) {
            out.push(r);
            continue;
        }
        // |t| and sign(t): the two half-lines, heaviside(t) g(t) + heaviside(-t) g(-t) form
        let tv = Expr::sym(t);
        let (ab, sg) = (
            func(Func::Abs, tv.clone()),
            crate::special::apply("sign", vec![tv.clone()]),
        );
        if has(&term, &ab) || has(&term, &sg) {
            let hv = |x: Expr| crate::special::apply("heaviside", vec![x]);
            let right = replace(&replace(&term, &ab, &tv), &sg, &Expr::one());
            let left = replace(&replace(&term, &ab, &neg(tv.clone())), &sg, &Expr::int(-1));
            let halves = [
                mul2(hv(tv.clone()), simplify(&right)),
                mul2(hv(neg(tv.clone())), simplify(&left)),
            ];
            if let (Some(a), Some(b)) = (ft_term(&halves[0], t, w, 0), ft_term(&halves[1], t, w, 0))
            {
                out.push(add2(a, b));
                continue;
            }
        }
        out.push(ft_term(&term, t, w, 0).ok_or_else(|| {
            format!(
                "fourier: no transform found for {} (known: polynomials times Gaussians, e^(-a|t|), heaviside(t) times what laplace knows, dirac, constants, sines and cosines, 1/t^n, rational functions)",
                crate::print::show(&term)
            )
        })?);
    }
    let r = simplify(&add(out));
    Ok(absify(&best(&r), w))
}

/// heaviside(w) A(w) + heaviside(-w) A(-w) -> A(abs(w))
fn absify(e: &Expr, w: &str) -> Expr {
    let wv = Expr::sym(w);
    let hp = crate::special::apply("heaviside", vec![wv.clone()]);
    let hm = crate::special::apply("heaviside", vec![neg(wv.clone())]);
    let tg = "\u{1d43b}";
    let tm = "\u{1d43c}";
    let r = replace(&replace(e, &hp, &Expr::sym(tg)), &hm, &Expr::sym(tm));
    if !r.contains_sym(tg) || !r.contains_sym(tm) {
        return e.clone();
    }
    let Some(cp) = cas::poly_coeffs(&calc::expand(&r), tg) else {
        return e.clone();
    };
    if cp.len() != 2 {
        return e.clone();
    }
    let Some(cm) = cas::poly_coeffs(&calc::expand(&cp[0]), tm) else {
        return e.clone();
    };
    if cm.len() != 2 || cp[1].contains_sym(tm) {
        return e.clone();
    }
    // free part P, a(w) for w > 0, b(w) for w < 0
    let (free, a, b) = (simplify(&cm[0]), simplify(&cp[1]), simplify(&cm[1]));
    // a common phase e^(i c w): the imaginary part of the w coefficient in a's exponent
    let mut phase = Expr::zero();
    let mut exps = vec![];
    exponents(&a, &mut exps);
    for ex in exps {
        if let Some(cs) = cas::poly_coeffs(&calc::expand(&ex), w) {
            if cs.len() == 2 {
                if let Some((_, im)) = re_im(&cs[1]) {
                    phase = simplify(&im);
                    break;
                }
            }
        }
    }
    let unphase = |x: &Expr| {
        if cas::is_zero(&phase) {
            x.clone()
        } else {
            simplify(&mul2(
                x.clone(),
                exp(mul(vec![neg(i()), phase.clone(), wv.clone()])),
            ))
        }
    };
    let (a0, b0) = (unphase(&a), unphase(&b));
    // F = E(|w|) + sign(w) O(|w|), E(u) = (a(u) + b(-u))/2, O(u) = (a(u) - b(-u))/2
    let ab = func(Func::Abs, wv.clone());
    let br = subst(&b0, w, &neg(wv.clone()));
    let even = best(&subst(
        &simplify(&div(add2(a0.clone(), br.clone()), Expr::int(2))),
        w,
        &ab,
    ));
    let odd = best(&subst(&simplify(&div(sub(a0, br), Expr::int(2))), w, &ab));
    let sg = crate::special::apply("sign", vec![wv.clone()]);
    let odd_part = if cas::is_zero(&odd) {
        Expr::zero()
    } else {
        sign_abs(&simplify(&mul2(sg, odd)), w)
    };
    let mut body = simplify(&add2(even, odd_part));
    if !cas::is_zero(&phase) {
        body = mul2(exp(mul(vec![i(), phase.clone(), wv.clone()])), body);
    }
    let out = if cas::is_zero(&free) {
        body
    } else {
        add2(free, body)
    };
    simplify(&out)
}

/// sign(w) abs(w) -> w among the factors of a product
fn sign_abs(e: &Expr, w: &str) -> Expr {
    let Mul(fs) = e else { return e.clone() };
    let wv = Expr::sym(w);
    let sg = crate::special::apply("sign", vec![wv.clone()]);
    let ab = func(Func::Abs, wv.clone());
    let (Some(a), Some(b)) = (
        fs.iter().position(|f| *f == sg),
        fs.iter().position(|f| *f == ab),
    ) else {
        return e.clone();
    };
    let mut rest: Vec<Expr> = fs
        .iter()
        .enumerate()
        .filter(|(k, _)| *k != a && *k != b)
        .map(|(_, f)| f.clone())
        .collect();
    rest.push(wv);
    simplify(&mul(rest))
}

fn exponents(e: &Expr, out: &mut Vec<Expr>) {
    if let Pow(b, p) = e {
        if **b == Const(Const::E) {
            out.push((**p).clone());
        }
    }
    e.map_children(&mut |c| {
        exponents(c, out);
        c.clone()
    });
}

fn rational_in(e: &Expr, t: &str) -> bool {
    if !e.contains_sym(t) {
        return true;
    }
    match e {
        Sym(_) => true,
        Add(v) | Mul(v) => v.iter().all(|x| rational_in(x, t)),
        Pow(b, p) => p.num().is_some_and(|n| n.is_integer()) && rational_in(b, t),
        _ => false,
    }
}

fn has(e: &Expr, pat: &Expr) -> bool {
    let mut found = e == pat;
    if !found {
        e.map_children(&mut |c| {
            found = found || has(c, pat);
            c.clone()
        });
    }
    found
}

fn replace(e: &Expr, pat: &Expr, by: &Expr) -> Expr {
    if e == pat {
        return by.clone();
    }
    e.map_children(&mut |c| replace(c, pat, by))
}

fn ft_term(term: &Expr, t: &str, w: &str, depth: usize) -> Option<Expr> {
    if depth > 8 {
        return None;
    }
    let wv = Expr::sym(w);
    let tv = Expr::sym(t);
    let two_pi = mul2(Expr::int(2), pi());
    let dirac = |x: Expr| crate::special::apply("dirac", vec![x]);
    if !term.contains_sym(t) {
        return Some(mul(vec![term.clone(), two_pi, dirac(wv)]));
    }
    let fs = factors_of(term);
    let (c, v): (Vec<Expr>, Vec<Expr>) = fs.into_iter().partition(|f| !f.contains_sym(t));
    let c = mul(c);
    // exponent, polynomial part, the rest
    let mut ex = Expr::zero();
    let mut poly = Expr::one();
    let mut rest = vec![];
    for f in v {
        match &f {
            Pow(b, p) if **b == Const(Const::E) => ex = add2(ex, (**p).clone()),
            Pow(b, p)
                if **b == tv && p.num().is_some_and(|n| n.is_integer() && !n.is_negative()) =>
            {
                poly = mul2(poly, f.clone())
            }
            Sym(s) if s == t => poly = mul2(poly, f.clone()),
            _ => rest.push(f),
        }
    }
    let rest = mul(rest);
    // a rational function of t: by residues (the t^n rule would differentiate heaviside(w))
    if cas::is_zero(&ex) && !poly.is_one() && rest.contains_sym(t) && rational_in(&rest, t) {
        if let Some(r) = rational_ft(&mul(vec![c.clone(), poly.clone(), rest.clone()]), t, w) {
            return Some(r);
        }
    }
    // t^n g <-> i^n d^n/dw^n G
    if !poly.is_one() {
        let n = cas::poly_coeffs(&poly, t)?.len() - 1;
        let g = ft_term(
            &mul(vec![c.clone(), exp(ex.clone()), rest.clone()]),
            t,
            w,
            depth + 1,
        )?;
        let mut d = g;
        for _ in 0..n {
            d = calc::deriv(&d, w);
        }
        return Some(simplify(&mul2(pow(i(), Expr::int(n as i128)), d)));
    }
    // e^(i b t) g <-> G(w - b)
    let ex = calc::expand(&ex);
    if let Some(ec) = cas::poly_coeffs(&ex, t) {
        if ec.len() >= 2 {
            if let Some((re1, im1)) = re_im(&ec[1]) {
                if !cas::is_zero(&im1) {
                    let shifted = add(vec![
                        ec[0].clone(),
                        mul2(re1.clone(), tv.clone()),
                        ec.get(2)
                            .map(|c2| mul2(c2.clone(), pow(tv.clone(), Expr::int(2))))
                            .unwrap_or(Expr::zero()),
                    ]);
                    let g = ft_term(
                        &mul(vec![c.clone(), exp(shifted), rest.clone()]),
                        t,
                        w,
                        depth + 1,
                    )?;
                    return Some(subst(&g, w, &sub(wv.clone(), im1)));
                }
            }
        }
        // a Gaussian: e^(c2 t^2 + c1 t + c0), c2 < 0
        if ec.len() == 3 && rest.is_one() {
            let alpha = simplify(&neg(ec[2].clone()));
            let b = sub(ec[1].clone(), mul2(i(), wv.clone()));
            let r = mul(vec![
                c.clone(),
                sqrt(div(pi(), alpha.clone())),
                exp(add2(
                    ec[0].clone(),
                    div(pow(b, Expr::int(2)), mul2(Expr::int(4), alpha)),
                )),
            ]);
            return Some(simplify(&r));
        }
        if ec.len() > 3 {
            return None;
        }
    }
    let ex_t = ex.contains_sym(t);
    // one-sided: heaviside(t - a) g(t) = e^(-i w a) FT[heaviside(t) g(t + a)]
    let rfs = factors_of(&rest);
    for (k, f) in rfs.iter().enumerate() {
        if let Some(arg) = is_app(f, "heaviside") {
            let others: Vec<Expr> = rfs
                .iter()
                .enumerate()
                .filter(|(j, _)| *j != k)
                .map(|(_, g)| g.clone())
                .collect();
            let g = mul2(mul(others), exp(ex.clone()));
            let lc = cas::poly_coeffs(&arg, t)?;
            if lc.len() != 2 {
                return None;
            }
            let sgn = numeric::value(&lc[1]);
            if !sgn.is_finite() {
                return None;
            }
            let a = simplify(&neg(div(lc[0].clone(), lc[1].clone())));
            let ga = simplify(&subst(&g, t, &add2(tv.clone(), a.clone())));
            let s = "\u{1d460}";
            let r = if sgn > 0.0 {
                if ga.contains_sym(t) || !ga.is_one() {
                    let lap = crate::laplace::laplace(&ga, t, s).ok()?;
                    subst(&lap, s, &mul2(i(), wv.clone()))
                } else {
                    // heaviside(t - a): pi dirac(w) + e^(-i w a)/(i w); dirac(w) e^(-i w a) = dirac(w)
                    let phase = if cas::is_zero(&a) {
                        Expr::one()
                    } else {
                        exp(mul(vec![neg(i()), wv.clone(), a.clone()]))
                    };
                    return Some(mul2(
                        c,
                        add2(
                            mul2(pi(), dirac(wv.clone())),
                            div(phase, mul2(i(), wv.clone())),
                        ),
                    ));
                }
            } else {
                // heaviside(a - t): reflect
                let gr = simplify(&subst(&ga, t, &neg(tv.clone())));
                if gr.is_one() {
                    let phase = if cas::is_zero(&a) {
                        Expr::one()
                    } else {
                        exp(mul(vec![neg(i()), wv.clone(), a.clone()]))
                    };
                    return Some(mul2(
                        c,
                        add2(
                            mul2(pi(), dirac(wv.clone())),
                            div(phase, mul2(neg(i()), wv.clone())),
                        ),
                    ));
                } else {
                    let lap = crate::laplace::laplace(&gr, t, s).ok()?;
                    subst(&lap, s, &mul2(neg(i()), wv.clone()))
                }
            };
            let phase = if cas::is_zero(&a) {
                Expr::one()
            } else {
                exp(mul(vec![neg(i()), wv.clone(), a]))
            };
            return Some(mul(vec![c, phase, r]));
        }
        if let Some(arg) = is_app(f, "dirac") {
            let lc = cas::poly_coeffs(&arg, t)?;
            if lc.len() != 2 {
                return None;
            }
            let a = simplify(&neg(div(lc[0].clone(), lc[1].clone())));
            let others: Vec<Expr> = rfs
                .iter()
                .enumerate()
                .filter(|(j, _)| *j != k)
                .map(|(_, g)| g.clone())
                .collect();
            let g = mul2(mul(others), exp(ex.clone()));
            let scale = div(Expr::one(), func(Func::Abs, lc[1].clone()));
            return Some(mul(vec![
                c,
                scale,
                subst(&g, t, &a),
                exp(mul(vec![neg(i()), wv.clone(), a])),
            ]));
        }
    }
    // e^(-a |t|)
    if ex_t {
        let tg = "\u{1d44e}";
        let ab = func(Func::Abs, tv.clone());
        let r = replace(&ex, &ab, &Expr::sym(tg));
        if rest.is_one()
            && cas::poly_coeffs(&calc::expand(&r), tg)
                .is_some_and(|ac| ac.len() == 2 && !ac[1].contains_sym(t))
        {
            let ac = cas::poly_coeffs(&calc::expand(&r), tg)?;
            if ac.len() == 2 && ac[0].contains_sym(t) {
                // e^(-a|t| + i b t) <-> G(w - b)
                let lc = cas::poly_coeffs(&calc::expand(&ac[0]), t)?;
                let (re1, im1) = re_im(lc.get(1)?)?;
                if lc.len() != 2 || !cas::is_zero(&re1) {
                    return None;
                }
                let base = add2(lc[0].clone(), mul2(ac[1].clone(), ab.clone()));
                let g = ft_term(&mul2(c, exp(base)), t, w, depth + 1)?;
                return Some(subst(&g, w, &sub(wv.clone(), im1)));
            }
            if ac.len() == 2 {
                let a = simplify(&neg(ac[1].clone()));
                return Some(mul(vec![
                    c,
                    exp(ac[0].clone()),
                    div(
                        mul2(Expr::int(2), a.clone()),
                        add2(pow(a, Expr::int(2)), pow(wv.clone(), Expr::int(2))),
                    ),
                ]));
            }
        }
        return None;
    }
    // rational functions of t
    rational_ft(&mul2(c, rest), t, w)
}

/// 1/t^n and rational functions with poles off the real line, by residues
fn rational_ft(f: &Expr, t: &str, w: &str) -> Option<Expr> {
    let wv = Expr::sym(w);
    let (n, d) = calc::num_den(&calc::together(f));
    let pn = cas::poly_coeffs(&calc::expand(&n), t)?;
    let pd = cas::poly_coeffs(&calc::expand(&d), t)?;
    let sign = |x: Expr| crate::special::apply("sign", vec![x]);
    let hv = |x: Expr| crate::special::apply("heaviside", vec![x]);
    // c / t^m: FT[1/t] = -i pi sign(w), and each extra 1/t integrates once more
    if pd.iter().take(pd.len() - 1).all(cas::is_zero) && pn.len() == 1 {
        let m = (pd.len() - 1) as i128;
        let c = div(pn[0].clone(), pd.last().unwrap().clone());
        let fact = Expr::Num(crate::num::Number::from_bigint(cas::range_product(
            0,
            m - 1,
        )));
        return Some(mul(vec![
            c,
            neg(mul2(i(), pi())),
            pow(mul2(neg(i()), wv.clone()), Expr::int(m - 1)),
            pow(fact, Expr::int(-1)),
            sign(wv),
        ]));
    }
    // the denominator at least one degree higher (Jordan's lemma); ruled out: polynomials
    if pd.len() < pn.len() + 1 {
        return None;
    }
    // c / (t^2 + a^2) with a symbolic a > 0
    if pd.len() == 3 && pn.len() == 1 && cas::is_zero(&pd[1]) {
        let a2 = simplify(&div(pd[0].clone(), pd[2].clone()));
        let a = simplify(&sqrt(a2.clone()));
        let c = div(pn[0].clone(), pd[2].clone());
        if numeric::value(&a2).is_nan() || numeric::value(&a2) > 0.0 {
            return Some(mul(vec![
                c,
                pi(),
                pow(a.clone(), Expr::int(-1)),
                exp(neg(mul2(a, func(Func::Abs, wv)))),
            ]));
        }
        return None;
    }
    // residues of f(z) e^(-i w z): w > 0 closes below, w < 0 above
    let roots = roots_with_multiplicity(&pd)?;
    // all poles on one vertical line Re z = alpha: f(t) = g(t - alpha), F = e^(-i w alpha) G
    let reals: Vec<Expr> = roots
        .iter()
        .map(|(r, _)| re_im(r).map(|(re, _)| simplify(&re)))
        .collect::<Option<_>>()?;
    if !cas::is_zero(&reals[0])
        && reals
            .iter()
            .all(|r| cas::is_zero(&sub(r.clone(), reals[0].clone())))
    {
        let alpha = reals[0].clone();
        let g = simplify(&calc::together(&subst(
            f,
            t,
            &add2(Expr::sym(t), alpha.clone()),
        )));
        let gw = rational_ft(&g, t, w)?;
        return Some(mul2(exp(mul(vec![neg(i()), wv.clone(), alpha])), gw));
    }
    let z = "\u{1d467}";
    let zv = Expr::sym(z);
    let poly = |p: &[Expr]| {
        add(p
            .iter()
            .enumerate()
            .map(|(k, c)| mul2(c.clone(), pow(zv.clone(), Expr::int(k as i128))))
            .collect())
    };
    let (mut up, mut down) = (vec![], vec![]);
    for (r, m) in &roots {
        let (_, im) = re_im(r)?;
        let iv = numeric::value(&im);
        if !iv.is_finite() || iv.abs() < 1e-12 {
            return None;
        }
        // (z - r)^m f(z) e^(-i w z): divide the denominator by (z - r) m times
        let mut q = pd.clone();
        for _ in 0..*m {
            q = synthetic(&q, r);
        }
        let mut h = div(
            mul2(poly(&pn), exp(mul(vec![neg(i()), wv.clone(), zv.clone()]))),
            poly(&q),
        );
        for _ in 1..*m {
            h = calc::deriv(&h, z);
        }
        let fact = Expr::Num(crate::num::Number::from_bigint(cas::range_product(
            1,
            *m as i128 - 1,
        )));
        let res = simplify(&div(subst(&h, z, r), fact));
        if iv > 0.0 {
            up.push(res)
        } else {
            down.push(res)
        }
    }
    let two_pi_i = mul(vec![Expr::int(2), pi(), i()]);
    let pos = simplify(&mul2(neg(two_pi_i.clone()), add(down)));
    let negv = simplify(&mul2(two_pi_i, add(up)));
    Some(add2(
        mul2(best(&pos), hv(wv.clone())),
        mul2(best(&negv), hv(neg(wv))),
    ))
}

/// divide a polynomial (coefficients from the constant up) by (z - r), dropping the remainder
fn synthetic(p: &[Expr], r: &Expr) -> Vec<Expr> {
    let n = p.len() - 1;
    let mut q = vec![Expr::zero(); n];
    let mut carry = Expr::zero();
    for k in (1..=n).rev() {
        carry = simplify(&add2(p[k].clone(), mul2(carry, r.clone())));
        q[k - 1] = carry.clone();
    }
    q
}

/// the roots of a polynomial with their multiplicities: exact over the irreducible
/// factors when the coefficients are rational, else only when the roots are distinct
fn roots_with_multiplicity(pd: &[Expr]) -> Option<Vec<(Expr, usize)>> {
    let nums: Option<Vec<crate::num::Number>> = pd
        .iter()
        .map(|c| c.num().filter(|n| n.is_exact()))
        .collect();
    if let Some(nums) = nums {
        let mut groups: Vec<(Vec<crate::num::Number>, usize)> = vec![];
        for f in cas::irreducible_factors(&nums) {
            match groups.iter_mut().find(|(g, _)| *g == f) {
                Some(g) => g.1 += 1,
                None => groups.push((f, 1)),
            }
        }
        let mut out = vec![];
        for (f, m) in groups {
            let fe: Vec<Expr> = f.into_iter().map(Expr::Num).collect();
            let rs = cas::poly_roots(&fe).ok()?;
            if rs.len() != fe.len() - 1 {
                return None;
            }
            out.extend(rs.into_iter().map(|r| (r, m)));
        }
        return Some(out);
    }
    let roots = cas::poly_roots(pd).ok()?;
    if roots.len() != pd.len() - 1 {
        return None;
    }
    Some(roots.into_iter().map(|r| (r, 1)).collect())
}

/// f(t) = (1/2 pi) FT[F](-t)
pub fn ifourier(big: &Expr, w: &str, t: &str) -> R<Expr> {
    let f = fourier(big, w, t)?;
    let r = div(subst(&f, t, &neg(Expr::sym(t))), mul2(Expr::int(2), pi()));
    Ok(absify(&best(&r), t))
}

/// k when e is n + k for a whole number k
fn shift_of(e: &Expr, n: &str) -> Option<i128> {
    let c = cas::poly_coeffs(e, n)?;
    if c.len() != 2 || !c[1].is_one() {
        return None;
    }
    c[0].num()
        .filter(|k| k.is_exact() && k.is_integer())
        .and_then(|k| k.as_int())
}

/// shift rules: an unknown sequence y(n + k) and a delayed step heaviside(n - k),
/// times constants
fn ztrans_shift(term: &Expr, n: &str, z: &str) -> Option<Expr> {
    let fs = factors_of(term);
    let (consts, rest): (Vec<Expr>, Vec<Expr>) = fs.into_iter().partition(|f| !f.contains_sym(n));
    let [g] = rest.as_slice() else { return None };
    let zv = Expr::sym(z);
    let c = mul(consts);
    match g {
        Apply(h, a) if h == "heaviside" && a.len() == 1 => {
            let k = shift_of(&a[0], n)?;
            if k > 0 || k == 0 {
                return None; // heaviside(n) and heaviside(n + k) are 1 for n >= 0: the usual rule
            }
            // u(n - m) = z^(-m) z/(z - 1)
            Some(mul2(
                c,
                div(pow(zv.clone(), Expr::int(1 + k)), sub(zv, Expr::one())),
            ))
        }
        Apply(y, a)
            if a.len() == 1
                && !crate::special::is_special(y, 1)
                && !crate::special::is_held_logic(y, 1)
                && y != "factorial" =>
        {
            let k = shift_of(&a[0], n)?;
            let big = Expr::Apply(y.to_uppercase(), vec![zv.clone()]);
            if k >= 0 {
                // y(n + k) -> z^k Y(z) - y(0) z^k - y(1) z^(k-1) - ... - y(k-1) z
                let mut t = vec![mul2(pow(zv.clone(), Expr::int(k)), big)];
                for j in 0..k {
                    t.push(neg(mul2(
                        Expr::Apply(y.clone(), vec![Expr::int(j)]),
                        pow(zv.clone(), Expr::int(k - j)),
                    )));
                }
                Some(mul2(c, add(t)))
            } else {
                // y(n - m) -> z^(-m) Y(z), with y zero before n = 0
                Some(mul2(c, mul2(pow(zv, Expr::int(k)), big)))
            }
        }
        _ => None,
    }
}

/// z-transform: sum over n >= 0 of f(n) z^-n
pub fn ztrans(f: &Expr, n: &str, z: &str) -> R<Expr> {
    // one sine or cosine per term is done directly; products of them as exponentials
    let one_trig = |e: &Expr| -> bool {
        let terms = match e {
            Add(v) => v.clone(),
            o => vec![o.clone()],
        };
        terms.iter().all(|t| {
            factors_of(t)
                .iter()
                .filter(|f| matches!(f, Func(Func::Sin | Func::Cos, a) if a.contains_sym(n)))
                .count()
                <= 1
        })
    };
    let ex = crate::extra_cmd::trig_reduce(&calc::expand(f));
    let e = if one_trig(&ex) {
        ex
    } else {
        calc::expand(&euler(f, n))
    };
    let terms = match &e {
        Add(v) => v.clone(),
        o => vec![o.clone()],
    };
    let zv = Expr::sym(z);
    let mut out = vec![];
    for term in terms {
        if let Some(r) = ztrans_shift(&term, n, z) {
            out.push(r);
            continue;
        }
        let fs = factors_of(&term);
        let mut base = Expr::one();
        let mut coef = vec![];
        let mut poly = Expr::one();
        let mut fact = false;
        let mut bad = false;
        let mut trig: Option<(Func, Expr)> = None;
        for f in fs {
            match &f {
                _ if !f.contains_sym(n) => coef.push(f.clone()),
                Pow(b, p) if !b.contains_sym(n) => match cas::poly_coeffs(p, n) {
                    Some(c) if c.len() == 2 => {
                        base = mul2(base, pow((**b).clone(), c[1].clone()));
                        coef.push(pow((**b).clone(), c[0].clone()));
                    }
                    _ => bad = true,
                },
                Pow(b, p)
                    if is_app(b, "factorial").is_some_and(|a| a == Expr::sym(n))
                        && p.num().is_some_and(|k| k.is_minus_one()) =>
                {
                    fact = true
                }
                Apply(h, a) if h == "heaviside" && a.len() == 1 && a[0] == Expr::sym(n) => {}
                Func(g @ (Func::Sin | Func::Cos), a) if trig.is_none() => {
                    match cas::poly_coeffs(a, n) {
                        Some(c) if c.len() == 2 => {
                            // cos(th n + ph) = cos(ph) cos(th n) - sin(ph) sin(th n)
                            trig = Some((*g, c[1].clone()));
                            if !cas::is_zero(&c[0]) {
                                let (cp, sp) =
                                    (func(Func::Cos, c[0].clone()), func(Func::Sin, c[0].clone()));
                                let th_n = mul2(c[1].clone(), Expr::sym(n));
                                let rewritten = if *g == Func::Cos {
                                    sub(
                                        mul2(cp, func(Func::Cos, th_n.clone())),
                                        mul2(sp, func(Func::Sin, th_n)),
                                    )
                                } else {
                                    add2(
                                        mul2(sp, func(Func::Cos, th_n.clone())),
                                        mul2(cp, func(Func::Sin, th_n)),
                                    )
                                };
                                let others: Vec<Expr> =
                                    factors_of(&term).into_iter().filter(|x| x != &f).collect();
                                return ztrans(
                                    &add2(mul2(mul(others.clone()), rewritten), Expr::zero()),
                                    n,
                                    z,
                                );
                            }
                        }
                        _ => bad = true,
                    }
                }
                _ if cas::poly_coeffs(&f, n).is_some() => poly = mul2(poly, f.clone()),
                _ => bad = true,
            }
        }
        if bad {
            return Err(format!(
                "ztrans: no transform found for {} (known: polynomials times powers b^n, sines and cosines of n, b^n/factorial(n))",
                crate::print::show(&term)
            ));
        }
        let base = simplify(&base);
        if fact {
            if !poly.is_one() {
                return Err("ztrans: b^n/factorial(n) only without a polynomial factor".into());
            }
            out.push(mul2(mul(coef), exp(div(base, zv.clone()))));
            continue;
        }
        // (-z d/dz)^p z/(z - b)
        let pc = cas::poly_coeffs(&calc::expand(&poly), n).unwrap();
        // the transform of 1, cos(th n) or sin(th n), at z/b
        let zb = div(zv.clone(), base.clone());
        let mut g = match &trig {
            None => div(zv.clone(), sub(zv.clone(), base.clone())),
            Some((g, th)) => {
                let den = add(vec![
                    pow(zb.clone(), Expr::int(2)),
                    mul(vec![Expr::int(-2), zb.clone(), func(Func::Cos, th.clone())]),
                    Expr::one(),
                ]);
                let top = if *g == Func::Cos {
                    mul2(zb.clone(), sub(zb.clone(), func(Func::Cos, th.clone())))
                } else {
                    mul2(zb.clone(), func(Func::Sin, th.clone()))
                };
                simplify(&calc::together(&div(top, den)))
            }
        };
        let mut acc = vec![];
        for c in pc {
            acc.push(mul2(c, g.clone()));
            g = simplify(&mul2(neg(zv.clone()), calc::deriv(&g, z)));
        }
        out.push(mul2(mul(coef), add(acc)));
    }
    let r = simplify(&calc::together(&simplify(&add(out))));
    Ok(best(&calc::together(&best(&r))))
}

/// inverse z-transform of a rational F(z): residues of F(z) z^(n-1); the
/// value at n = 0 (lim F(z) as z -> inf) comes back separately when the
/// formula does not give it
pub fn iztrans(big: &Expr, z: &str, n: &str) -> R<(Expr, Option<Expr>)> {
    use crate::num::Number;
    let err =
        || "iztrans: F must be a rational function of z with numeric coefficients".to_string();
    let (num, den) = calc::num_den(&calc::together(big));
    let pn = cas::poly_coeffs(&calc::expand(&num), z).ok_or_else(err)?;
    let pd = cas::poly_coeffs(&calc::expand(&den), z).ok_or_else(err)?;
    if pn.len() > pd.len() {
        return Err("iztrans: F must vanish or stay bounded as z -> inf (degree of the numerator at most that of the denominator)".into());
    }
    let nv = Expr::sym(n);
    let zv = Expr::sym(z);
    let exact: Option<Vec<Number>> = pd
        .iter()
        .map(|e| e.num().filter(|x| x.is_exact()))
        .collect();
    // poles with multiplicity
    let mut poles: Vec<(Expr, usize)> = vec![];
    if let Some(pe) = &exact {
        let (rr, rest) = cas::rational_roots(pe);
        for (r, m) in rr {
            poles.push((Num(r), m));
        }
        if rest.len() > 1 {
            let rc: Vec<Expr> = rest.iter().cloned().map(Num).collect();
            for r in cas::poly_roots(&rc)? {
                poles.push((r, 1));
            }
        }
    } else {
        for r in cas::poly_roots(&pd)? {
            poles.push((r, 1));
        }
    }
    let zn1 = pow(zv.clone(), sub(nv.clone(), Expr::one()));
    let dpd: Vec<Expr> = pd
        .iter()
        .enumerate()
        .skip(1)
        .map(|(k, c)| mul2(Expr::int(k as i128), c.clone()))
        .collect();
    let at = |p: &[Expr], x: &Expr| {
        add(p
            .iter()
            .enumerate()
            .map(|(k, c)| mul2(c.clone(), pow(x.clone(), Expr::int(k as i128))))
            .collect())
    };
    let mut terms = vec![];
    let mut done = vec![false; poles.len()];
    for idx in 0..poles.len() {
        if done[idx] {
            continue;
        }
        done[idx] = true;
        let (p, m) = &poles[idx];
        // a simple complex pole and its conjugate: 2 Re(c p^(n-1)) in polar form
        if *m == 1 {
            if let Some((pa, pb)) = re_im(p).filter(|(_, b)| numeric::value(b).abs() > 1e-12) {
                let (av, bv) = (numeric::value(&pa), numeric::value(&pb));
                let partner = (0..poles.len()).find(|&j| {
                    !done[j]
                        && poles[j].1 == 1
                        && re_im(&poles[j].0).is_some_and(|(a2, b2)| {
                            (numeric::value(&a2) - av).abs() < 1e-9
                                && (numeric::value(&b2) + bv).abs() < 1e-9
                        })
                });
                if let Some(j) = partner {
                    done[j] = true;
                    let c = simplify(&calc::expand(&div(at(&pn, p), at(&dpd, p))));
                    if let Some((ca, cb)) = re_im(&c) {
                        let rho = simplify(&sqrt(add2(
                            pow(pa.clone(), Expr::int(2)),
                            pow(pb.clone(), Expr::int(2)),
                        )));
                        let th = crate::recur::angle(&pa, &pb);
                        let k = sub(nv.clone(), Expr::one());
                        let ang = mul2(th, k.clone());
                        terms.push(simplify(&mul(vec![
                            Expr::int(2),
                            pow(rho, k),
                            sub(
                                mul2(ca, func(Func::Cos, ang.clone())),
                                mul2(cb, func(Func::Sin, ang)),
                            ),
                        ])));
                        continue;
                    }
                }
            }
        }
        if *m == 1 {
            // N(p) p^(n-1) / Q'(p)
            let c = simplify(&div(at(&pn, p), at(&dpd, p)));
            let a = simplify(&mul2(c.clone(), subst(&zn1, z, p)));
            let b = simplify(&mul2(
                simplify(&div(c, p.clone())),
                pow(p.clone(), nv.clone()),
            ));
            terms.push(if b.size() < a.size() { b } else { a });
            continue;
        }
        // a rational pole of order m: R = Q/(z - p)^m exactly, then the (m-1)th derivative
        let pe = exact.as_ref().ok_or_else(err)?;
        let pr = p.num().ok_or_else(err)?.clone();
        let mut rq: Vec<Number> = pe.clone();
        for _ in 0..*m {
            // synthetic division by (z - p)
            let deg = rq.len() - 1;
            let mut q = vec![Number::zero(); deg];
            let mut carry = Number::zero();
            for k in (0..=deg).rev() {
                let v = rq[k].add(carry.mul(&pr));
                if k > 0 {
                    q[k - 1] = v.clone();
                }
                carry = v;
            }
            rq = q;
        }
        let rexpr: Vec<Expr> = rq.into_iter().map(Num).collect();
        let core = div(mul2(at(&pn, &zv), zn1.clone()), at(&rexpr, &zv));
        let mut d = core;
        for _ in 1..*m {
            d = calc::deriv(&d, z);
        }
        let fact = Expr::Num(Number::from_bigint(cas::range_product(0, *m as i128 - 1)));
        terms.push(simplify(&div(subst(&d, z, p), fact)));
    }
    let raw = simplify(&add(terms));
    // complex poles: p^n = rho^n (cos(n theta) + i sin(n theta))
    let real = simplify(&calc::expand(&polar_powers(&raw, n)));
    let f = if real.size() < raw.size() || !real.contains_const_i() {
        real
    } else {
        raw
    };
    let f = best(&f);
    // value at 0
    let f0 = cas::limit(big, z, &cas::Point::PosInf).ok();
    let at0 = simplify(&subst(&f, n, &Expr::zero()));
    let extra = match f0 {
        Some(v) if !cas::is_zero(&sub(v.clone(), at0)) => Some(v),
        _ => None,
    };
    Ok((f, extra))
}

/// p^n with a complex constant p -> |p|^n (cos(n arg p) + i sin(n arg p))
fn polar_powers(e: &Expr, n: &str) -> Expr {
    let e = e.map_children(&mut |c| polar_powers(c, n));
    if let Pow(b, p) = &e {
        if !b.contains_sym(n) && p.contains_sym(n) && b.contains_const_i() {
            if let Some((re, im)) = re_im(b) {
                if !cas::is_zero(&im) {
                    let rho = simplify(&sqrt(add2(
                        pow(re.clone(), Expr::int(2)),
                        pow(im.clone(), Expr::int(2)),
                    )));
                    let th = crate::recur::angle(&re, &im);
                    let a = mul2(th, (**p).clone());
                    return mul2(
                        pow(rho, (**p).clone()),
                        add2(func(Func::Cos, a.clone()), mul2(i(), func(Func::Sin, a))),
                    );
                }
            }
        }
    }
    e
}

/// discrete convolution of two lists of numbers (polynomial multiplication)
pub fn conv_lists(a: &[Expr], b: &[Expr]) -> Vec<Expr> {
    if a.is_empty() || b.is_empty() {
        return vec![];
    }
    let mut out = vec![Expr::zero(); a.len() + b.len() - 1];
    for (j, x) in a.iter().enumerate() {
        for (k, y) in b.iter().enumerate() {
            out[j + k] = add2(out[j + k].clone(), mul2(x.clone(), y.clone()));
        }
    }
    out.into_iter().map(|e| simplify(&e)).collect()
}

/// (f * g)(t) = integral from 0 to t of f(u) g(t - u) du
pub fn conv_fn(f: &Expr, g: &Expr, t: &str) -> R<Expr> {
    let u = "\u{1d70f}";
    let uv = Expr::sym(u);
    let tv = Expr::sym(t);
    let integrand = simplify(&mul2(
        subst(f, t, &uv),
        subst(g, t, &sub(tv.clone(), uv.clone())),
    ));
    let big = cas::antiderivative(&calc::expand(&integrand), u)
        .or_else(|| cas::antiderivative(&integrand, u))
        .ok_or("conv: no antiderivative found for the convolution integral")?;
    let r = sub(subst(&big, u, &tv), subst(&big, u, &Expr::zero()));
    Ok(best(&r))
}

// ---------- commands ----------

use crate::eval::Session;
use crate::parser::Node;

fn ident(n: &Node, what: &str) -> R<String> {
    match n {
        Node::Ident(s) => Ok(s.clone()),
        _ => Err(format!("{} must be a variable name", what)),
    }
}

fn list_of(e: &Expr) -> Option<Vec<Expr>> {
    match e {
        Matrix(m) if m.len() == 1 => Some(m[0].clone()),
        Matrix(m) if !m.is_empty() && m.iter().all(|r| r.len() == 1) => {
            Some(m.iter().map(|r| r[0].clone()).collect())
        }
        _ => None,
    }
}

impl Session {
    pub(crate) fn transform_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        Some(match (f, args.len()) {
            ("fourier", 3) => self.fourier_transform(args, false),
            ("fourier", _) => Err(
                "usage: fourier(f, t, w), the Fourier transform; the Fourier series of f on [-L, L] is fourierseries(f, x, L, N)".into(),
            ),
            ("ifourier", _) => self.fourier_transform(args, true),
            ("ztrans", _) => self.ztrans_cmd(args),
            ("iztrans", _) => self.iztrans_cmd(args),
            ("conv", _) => self.conv_cmd(args),
            ("deconv", _) => self.deconv_cmd(args),
            _ => return None,
        })
    }

    fn fourier_transform(&mut self, args: &[Node], inverse: bool) -> R<Expr> {
        let (name, a, b) = if inverse {
            ("ifourier", "w", "t")
        } else {
            ("fourier", "t", "w")
        };
        let [f, x, y] = args else {
            return Err(format!("usage: {name}(f, {a}, {b})"));
        };
        let x = ident(x, &format!("{name}: {a}"))?;
        let y = ident(y, &format!("{name}: {b}"))?;
        let fx = crate::eval::equation_lhs(&self.eval_hidden(f, std::slice::from_ref(&x))?);
        let r = if inverse {
            ifourier(&fx, &x, &y)?
        } else {
            fourier(&fx, &x, &y)?
        };
        if inverse {
            self.note(format!("{y} side: f({y}) = (1/2π) ∫ F({x}) e^(i{x}{y}) d{x}, found as the forward transform read backwards (fourier of F, with {y} -> -{y}, over 2π)."));
        } else {
            self.note(format!("F({y}) = ∫ f({x}) e^(−i{y}{x}) d{x} over the whole line ({y} is the angular frequency; the inverse has 1/2π in front). Rules used term by term: linearity, {x}^n f ↦ i^n dⁿF/d{y}ⁿ, e^(ib{x}) f ↦ F({y} − b) (sines and cosines as exponentials), e^(−a{x}^2) ↦ sqrt(π/a) e^(−{y}^2/(4a)), heaviside({x}) f ↦ the Laplace transform at s = i{y}, e^(−a|{x}|) ↦ 2a/(a^2 + {y}^2), dirac({x} − a) ↦ e^(−i{y}a), 1 ↦ 2π dirac({y}), and residues for rational functions. Parameters such as a are taken positive where the integral needs it."));
        }
        Ok(r)
    }

    fn ztrans_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let [f, n, z] = args else {
            return Err("usage: ztrans(f, n, z)".into());
        };
        let n = ident(n, "ztrans: n")?;
        let z = ident(z, "ztrans: z")?;
        let fx = crate::eval::equation_lhs(&self.eval_hidden(f, std::slice::from_ref(&n))?);
        let r = ztrans(&fx, &n, &z)?;
        self.note(format!("F({z}) = Σ f({n}) {z}^(−{n}) over {n} = 0, 1, 2, ... (one-sided). From the geometric series: b^{n} ↦ {z}/({z} − b), and {n}·f ↦ −{z} dF/d{z}; sines and cosines are written as exponentials first. It converges for |{z}| larger than every |b|."));
        Ok(r)
    }

    fn iztrans_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let [f, z, n] = args else {
            return Err("usage: iztrans(F, z, n)".into());
        };
        let z = ident(z, "iztrans: z")?;
        let n = ident(n, "iztrans: n")?;
        let fx = self.eval_hidden(f, std::slice::from_ref(&z))?;
        let (r, at0) = iztrans(&fx, &z, &n)?;
        let extra = match &at0 {
            Some(v) => format!(
                " The formula holds for {n} >= 1; at {n} = 0 the value is {} (the limit of F as {z} -> inf).",
                crate::print::show(v)
            ),
            None => String::new(),
        };
        self.note(format!("f({n}) is the sum of the residues of F({z}) {z}^({n}−1) at the poles of F: a simple pole p gives c p^{n}, a double pole a multiple of {n} p^({n}−1), and a complex pair gives powers times cos and sin.{extra}"));
        Ok(r)
    }

    fn conv_cmd(&mut self, args: &[Node]) -> R<Expr> {
        match args {
            [a, b] => {
                let (va, vb) = (self.eval(a)?, self.eval(b)?);
                let (Some(la), Some(lb)) = (list_of(&va), list_of(&vb)) else {
                    return Err(
                        "conv(a, b) takes two vectors, or conv(f, g, t) two functions of t".into(),
                    );
                };
                self.note("The convolution c(k) = Σ a(j) b(k − j + 1): the coefficients of the product of the polynomials with coefficients a and b.");
                Ok(row(conv_lists(&la, &lb)))
            }
            [f, g, t] => {
                let t = ident(t, "conv: t")?;
                let fx = self.eval_hidden(f, std::slice::from_ref(&t))?;
                let gx = self.eval_hidden(g, std::slice::from_ref(&t))?;
                let r = match conv_fn(&fx, &gx, &t) {
                    Ok(r) => r,
                    Err(e) => {
                        // steps and pulses: through the Laplace transform, F(s) G(s)
                        let s = "s_conv";
                        let via = crate::laplace::laplace(&fx, &t, s)
                            .and_then(|a| {
                                crate::laplace::laplace(&gx, &t, s).map(|b| simplify(&mul2(a, b)))
                            })
                            .and_then(|h| crate::laplace::ilaplace(&h, s, &t));
                        match via {
                            Ok(r) if !r.contains_sym(s) => r,
                            _ => return Err(e),
                        }
                    }
                };
                self.note(format!("(f * g)({t}) = ∫ f(u) g({t} − u) du from u = 0 to {t}: the convolution of two signals that start at {t} = 0, whose Laplace transform is F(s) G(s)."));
                Ok(r)
            }
            _ => Err("usage: conv(a, b) for vectors, conv(f, g, t) for functions of t".into()),
        }
    }

    fn deconv_cmd(&mut self, args: &[Node]) -> R<Expr> {
        let [a, b] = args else {
            return Err("usage: deconv(c, b): the q and r with c = conv(b, q) + r".into());
        };
        let (va, vb) = (self.eval(a)?, self.eval(b)?);
        let (Some(c), Some(d)) = (list_of(&va), list_of(&vb)) else {
            return Err("deconv(c, b) takes two vectors".into());
        };
        // coefficients from the highest power down, as conv uses them
        if d.is_empty() || cas::is_zero(&d[0]) {
            return Err("deconv: the first entry of b must not be 0".into());
        }
        if c.len() < d.len() {
            let r = row(c.clone());
            return Ok(Expr::Obj(std::rc::Rc::new(crate::expr::Obj::List(vec![
                row(vec![Expr::zero()]),
                r,
            ]))));
        }
        let mut r: Vec<Expr> = c.clone();
        let mut q = vec![Expr::zero(); c.len() - d.len() + 1];
        for k in 0..q.len() {
            let f = simplify(&div(r[k].clone(), d[0].clone()));
            q[k] = f.clone();
            for (j, dj) in d.iter().enumerate() {
                r[k + j] = simplify(&sub(r[k + j].clone(), mul2(f.clone(), dj.clone())));
            }
        }
        self.note("Polynomial long division on the coefficient vectors: c = conv(b, q) + r, with r shorter than b once its leading zeros are dropped.");
        Ok(Expr::Obj(std::rc::Rc::new(crate::expr::Obj::List(vec![
            row(q),
            row(r),
        ]))))
    }
}

fn row(v: Vec<Expr>) -> Expr {
    Matrix(vec![v])
}
