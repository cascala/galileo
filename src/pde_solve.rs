//! Exact solutions of PDEs in two variables for dsolve(pde, u, [x, t], conditions):
//! first-order linear (and u_t + a(u) u_x = 0) equations by characteristics, with an
//! arbitrary function F or a condition u(x, t0) = f(x); u_xy = g; the wave equation
//! (F(x - c t) + G(x + c t), d'Alembert); the heat equation on the whole line; and heat,
//! wave and Laplace equations on an interval by separation of variables, with a finite
//! sum of modes or a Fourier series sum(..., n, 1, inf).

use crate::build::*;
use crate::calc::{deriv, expand, simplify, subst};
use crate::cas;
use crate::expr::{Const, Expr, Func};
use crate::ode1::vanishes;
use crate::ode2::Separable;
use crate::print::show;

type R<T> = Result<T, String>;

/// a condition: the derivative orders (in the first and second variable), the point and the value
pub struct Cond {
    pub d: (usize, usize),
    pub at: [Expr; 2],
    pub value: Expr,
}

pub fn hidden(u: &str, i: usize, j: usize) -> String {
    format!("{}__{}_{}", u, i, j)
}

fn pi() -> Expr {
    Expr::Const(Const::Pi)
}

fn arb(name: &str, arg: Expr) -> Expr {
    Expr::Apply(name.into(), vec![simplify(&arg)])
}

/// u for the equation e = 0 in the hidden symbols u__i_j
pub fn solve(e: &Expr, u: &str, vars: &[String; 2], conds: &[Cond]) -> R<(Expr, String)> {
    let (x, t) = (vars[0].as_str(), vars[1].as_str());
    let mut coef = std::collections::HashMap::new();
    let hid: Vec<(usize, usize)> = (0..=2)
        .flat_map(|i| (0..=2 - i).map(move |j| (i, j)))
        .collect();
    let names: Vec<String> = hid.iter().map(|&(i, j)| hidden(u, i, j)).collect();
    let mut g = e.clone();
    let mut linear = true;
    for (&(i, j), nm) in hid.iter().zip(&names) {
        let c = simplify(&deriv(e, nm));
        if names.iter().any(|h| c.contains_sym(h)) {
            linear = false;
        }
        coef.insert((i, j), c);
        g = subst(&g, nm, &Expr::zero());
    }
    let g = simplify(&neg(g));
    let get = |i: usize, j: usize| coef.get(&(i, j)).cloned().unwrap_or_else(Expr::zero);
    let nz = |i: usize, j: usize| !cas::is_zero(&get(i, j));
    let order = hid
        .iter()
        .filter(|&&(i, j)| nz(i, j))
        .map(|&(i, j)| i + j)
        .max()
        .unwrap_or(0);
    if !linear {
        return quasilinear(e, u, x, t, conds);
    }
    if order == 1 {
        return first_order(&get(1, 0), &get(0, 1), &get(0, 0), &g, u, x, t, conds);
    }
    if order != 2 {
        return Err("dsolve: the equation has no derivative of the unknown".into());
    }
    let isconst = |e: &Expr| !e.contains_sym(x) && !e.contains_sym(t);
    // u_xy = g
    if nz(1, 1) && !nz(2, 0) && !nz(0, 2) && !nz(1, 0) && !nz(0, 1) && !nz(0, 0) && conds.is_empty()
    {
        let h = simplify(&div(g.clone(), get(1, 1)));
        let ix = cas::antiderivative(&h, x).ok_or("dsolve: can't integrate the right-hand side")?;
        let ixy = if cas::is_zero(&ix) {
            Expr::zero()
        } else {
            cas::antiderivative(&ix, t).ok_or("dsolve: can't integrate the right-hand side")?
        };
        return Ok((
            simplify(&add(vec![
                ixy,
                arb("F", Expr::sym(x)),
                arb("G", Expr::sym(t)),
            ])),
            format!(
                "Integrate in {} and in {}: the constants of integration are arbitrary functions F({}) and G({}).",
                x, t, x, t
            ),
        ));
    }
    let consts = coef.values().all(isconst);
    // u_xx + u_yy = f(x, y) with no conditions: a polynomial particular solution plus
    // F(x + i y) + G(x - i y)
    if consts
        && conds.is_empty()
        && nz(2, 0)
        && nz(0, 2)
        && !nz(1, 1)
        && !nz(1, 0)
        && !nz(0, 1)
        && !nz(0, 0)
        && vanishes(&sub(get(2, 0), get(0, 2)))
    {
        let f = simplify(&div(g.clone(), get(2, 0)));
        let p = poisson_particular(&f, x, t)
            .ok_or("dsolve: Poisson's equation is solved for a polynomial right-hand side")?;
        let (xs, ts) = (Expr::sym(x), Expr::sym(t));
        let it = mul2(Expr::Const(Const::I), ts);
        return Ok((
            tidy(&add(vec![p, arb("F", add2(xs.clone(), it.clone())), arb("G", sub(xs, it))])),
            "Laplace operator: F(x + i y) + G(x - i y) is harmonic for any F and G; a polynomial with the given Laplacian is added.".into(),
        ));
    }
    // heat with drift on the whole line: u_t = kappa u_xx - c u_x + beta u; w(x - c t, t) solves
    // the heat equation without drift
    if consts && cas::is_zero(&g) && nz(0, 1) && nz(2, 0) && nz(1, 0) && !nz(0, 2) && !nz(1, 1) {
        if let Some((Some(_), None)) = whole_line_initial(conds, x, t) {
            let at1 = get(0, 1);
            let kappa = simplify(&neg(div(get(2, 0), at1.clone())));
            let beta = simplify(&neg(div(get(0, 0), at1.clone())));
            let c = simplify(&div(get(1, 0), at1));
            let (w, _) = heat(&kappa, &beta, x, t, conds)?;
            let moved = subst(&w, x, &sub(Expr::sym(x), mul2(c.clone(), Expr::sym(t))));
            return Ok((
                tidy(&moved),
                format!(
                    "Heat equation with drift speed {}: in the moving frame x - {} t it is the plain heat equation.",
                    show(&c),
                    show(&c)
                ),
            ));
        }
    }
    // heat with a source f(x) on an interval: a steady part v with kappa v'' + f = 0 and the
    // same boundary values, plus the heat equation for the rest
    if consts
        && !cas::is_zero(&g)
        && !g.contains_sym(t)
        && nz(0, 1)
        && nz(2, 0)
        && !nz(0, 2)
        && !nz(1, 1)
        && !nz(1, 0)
        && !nz(0, 0)
    {
        let at1 = get(0, 1);
        let kappa = simplify(&neg(div(get(2, 0), at1.clone())));
        let f = simplify(&div(g.clone(), at1));
        return heat_source(&kappa, &f, x, t, conds);
    }
    // a u_xx + b u_xy + c u_yy = 0 with numbers a, b, c and no conditions: u = F(y - l x) for
    // each root l of a l^2 - b l + c = 0; a double root gives F(y - l x) + x G(y - l x)
    if consts
        && cas::is_zero(&g)
        && conds.is_empty()
        && nz(1, 1)
        && nz(2, 0)
        && !nz(1, 0)
        && !nz(0, 1)
        && !nz(0, 0)
    {
        let l = "l__";
        let ls = Expr::sym(l);
        let ch = add(vec![
            mul2(get(2, 0), pow(ls.clone(), Expr::int(2))),
            neg(mul2(get(1, 1), ls)),
            get(0, 2),
        ]);
        if let Ok(roots) = cas::solve(&ch, l) {
            let (xs, ts) = (Expr::sym(x), Expr::sym(t));
            let line = |r: &Expr| simplify(&sub(ts.clone(), mul2(r.clone(), xs.clone())));
            let mut distinct: Vec<Expr> = vec![];
            for r in &roots {
                if !distinct
                    .iter()
                    .any(|d| vanishes(&sub(d.clone(), r.clone())))
                {
                    distinct.push(r.clone());
                }
            }
            if distinct.len() == 2 {
                return Ok((
                    add2(arb("F", line(&distinct[0])), arb("G", line(&distinct[1]))),
                    format!(
                        "Only second derivatives, with constant coefficients: u = F({t} - l {x}) solves it when l is a root of {}, here two roots, so two arbitrary functions F and G.",
                        show(&ch),
                        t = t,
                        x = x
                    ),
                ));
            }
            if distinct.len() == 1 {
                return Ok((
                    add2(
                        arb("F", line(&distinct[0])),
                        mul2(xs.clone(), arb("G", line(&distinct[0]))),
                    ),
                    format!(
                        "Only second derivatives, with constant coefficients: u = F({t} - l {x}) solves it when l is a root of {}. The root is double, so the second solution is {x} G({t} - l {x}).",
                        show(&ch),
                        t = t,
                        x = x
                    ),
                ));
            }
        }
    }
    let all_const = consts && cas::is_zero(&g);
    if !all_const || nz(1, 1) || nz(1, 0) {
        return Err("dsolve: this second-order PDE is not supported (heat, wave and Laplace equations with constant coefficients, u_xy = g)".into());
    }
    let (axx, att, at1, a0) = (get(2, 0), get(0, 2), get(0, 1), get(0, 0));
    // wave: att u_tt + axx u_xx + a0 u = 0 with att, -axx of one sign
    if nz(0, 2) && !nz(0, 1) {
        let c2 = simplify(&neg(div(axx.clone(), att.clone())));
        let beta = simplify(&neg(div(a0.clone(), att.clone())));
        let v = crate::numeric::value(&c2);
        if v > 0.0 || !c2.symbols().is_empty() {
            return wave(&c2, &beta, x, t, conds);
        }
        // c2 < 0: Laplace u_xx + k u_tt = 0
        if cas::is_zero(&a0) && vanishes(&sub(axx, att)) {
            return laplace(x, t, conds);
        }
        return Err("dsolve: only the Laplace equation u_xx + u_yy = 0 is supported among elliptic equations".into());
    }
    if nz(0, 1) && nz(2, 0) && !nz(0, 2) {
        let kappa = simplify(&neg(div(axx, at1.clone())));
        let beta = simplify(&neg(div(a0, at1)));
        return heat(&kappa, &beta, x, t, conds);
    }
    Err("dsolve: this second-order PDE is not supported (heat, wave and Laplace equations)".into())
}

// ---------- first order ----------

/// a u_x + b u_t + c u = g by characteristics
#[allow(clippy::too_many_arguments)]
fn first_order(
    a: &Expr,
    b: &Expr,
    c: &Expr,
    g: &Expr,
    u: &str,
    x: &str,
    t: &str,
    conds: &[Cond],
) -> R<(Expr, String)> {
    // parametrize by p (the variable whose coefficient is not 0); q moves along
    let (p, q, ap, aq) = if cas::is_zero(a) {
        (t, x, b.clone(), a.clone())
    } else {
        (x, t, a.clone(), b.clone())
    };
    let slope = simplify(&div(aq, ap.clone()));
    let xi_sym = "xi__";
    let (xi, q_along) = if cas::is_zero(&slope) {
        (Expr::sym(q), Some(Expr::sym(xi_sym)))
    } else {
        let (s, _) = crate::ode1::solve_first(&slope, q, p)
            .ok_or("dsolve: can't solve the characteristic equation")?;
        match s {
            Separable::Explicit(qq) => {
                let xi = match crate::ode2::invert(&qq, &Expr::sym(q), "C1") {
                    Some(v) => v,
                    None => cas::solve(&simplify(&sub(Expr::sym(q), qq.clone())), "C1")?
                        .into_iter()
                        .next()
                        .ok_or("dsolve: can't find the characteristic invariant")?,
                };
                (
                    simplify(&xi),
                    Some(simplify(&subst(&qq, "C1", &Expr::sym(xi_sym)))),
                )
            }
            Separable::Implicit(l, r) => {
                let cs = cas::solve(&simplify(&sub(l.clone(), r.clone())), "C1")?;
                let xi = cs
                    .into_iter()
                    .next()
                    .ok_or("dsolve: can't find the characteristic invariant")?;
                let qq = crate::ode2::invert(&l, &subst(&r, "C1", &Expr::sym(xi_sym)), q);
                (simplify(&xi), qq)
            }
        }
    };
    // F of any function of xi will do: a linear xi is scaled so that x has coefficient 1
    let xi0 = xi.clone();
    let xi = match cas::poly_coeffs(&expand(&xi), x) {
        Some(c)
            if c.len() == 2
                && !cas::is_zero(&c[1])
                && !c[1].contains_sym(t)
                && !c[0].contains_sym(x) =>
        {
            crate::ode2::prefer_expanded(&simplify(&div(xi.clone(), c[1].clone())))
        }
        _ => xi,
    };
    let note = format!(
        "Characteristics: d{}/d{} = {} keeps {} constant; along them the PDE is an ODE in {}.",
        q,
        p,
        show(&slope),
        show(&xi),
        p
    );
    let sol = if cas::is_zero(c) && cas::is_zero(g) {
        arb("F", xi.clone())
    } else {
        let qa = q_along
            .ok_or("dsolve: can't solve the characteristic equation for the second variable")?;
        let along = |e: &Expr| simplify(&subst(e, q, &qa));
        let pp = along(&div(c.clone(), ap.clone()));
        let gg = along(&div(g.clone(), ap.clone()));
        let ip = cas::antiderivative(&pp, p)
            .ok_or("dsolve: can't integrate along the characteristics")?;
        let mu = simplify(&exp(ip));
        let ig = if cas::is_zero(&gg) {
            Expr::zero()
        } else {
            cas::antiderivative(&simplify(&mul2(mu.clone(), gg)), p)
                .ok_or("dsolve: can't integrate along the characteristics")?
        };
        // the constant along a characteristic is the unscaled invariant; F takes the scaled one
        let v = div(add2(ig, arb("F", Expr::sym("eta__"))), mu);
        simplify(&subst(&subst(&v, xi_sym, &xi0), "eta__", &xi))
    };
    let _ = u;
    if conds.is_empty() {
        return Ok((sol, format!("{} F is an arbitrary function.", note)));
    }
    if conds.len() != 1 || conds[0].d != (0, 0) {
        return Err("dsolve: a first-order PDE takes one condition u(x, t0) == f(x)".into());
    }
    let r = fix_f(&sol, &xi, x, t, &conds[0])?;
    Ok((r, format!("{} The condition fixes F.", note)))
}

/// u = A + B F(xi) with u(x, t0) = f(x) (or u(x0, t) = f(t)): F from inverting xi
fn fix_f(sol: &Expr, xi: &Expr, x: &str, t: &str, c: &Cond) -> R<Expr> {
    let fsym = "F__";
    fn put(e: &Expr, s: &str) -> Expr {
        match e {
            Expr::Apply(f, _) if f == "F" => Expr::sym(s),
            o => o.map_children(&mut |c| put(c, s)),
        }
    }
    let flat = put(sol, fsym);
    let a = simplify(&subst(&flat, fsym, &Expr::zero()));
    let b = simplify(&deriv(&flat, fsym));
    if b.contains_sym(fsym) {
        return Err("dsolve: F enters the solution nonlinearly".into());
    }
    // which variable is free in the condition
    let (free, fixed, at) = if c.at[0] == Expr::sym(x) && !c.at[1].contains_sym(x) {
        (x, t, c.at[1].clone())
    } else if c.at[1] == Expr::sym(t) && !c.at[0].contains_sym(t) {
        (t, x, c.at[0].clone())
    } else {
        return Err("dsolve: write the condition as u(x, t0) == f(x) or u(x0, t) == f(t)".into());
    };
    let on = |e: &Expr| simplify(&subst(e, fixed, &at));
    let xi0 = on(xi);
    let s = "s__";
    let roots = match crate::ode2::invert(&xi0, &Expr::sym(s), free) {
        Some(r) => vec![r],
        None => cas::solve(&simplify(&sub(xi0, Expr::sym(s))), free)?,
    };
    if roots.len() != 1 {
        return Err(
            "dsolve: can't invert the characteristic invariant on the condition's line".into(),
        );
    }
    let back = &roots[0];
    let at_s = |e: &Expr| simplify(&subst(e, free, back));
    let fval = subst(&c.value, free, back);
    let fs = simplify(&div(sub(fval, at_s(&on(&a))), at_s(&on(&b))));
    let ff = subst(&fs, s, xi);
    let r = simplify(&add2(a, mul2(b, ff)));
    let alt = crate::ode2::prefer_expanded(&r);
    Ok(if show(&alt).len() < show(&r).len() {
        alt
    } else {
        r
    })
}

/// u_t + a(u) u_x = 0 with u(x, 0) = f(x): u = f(x - a(u) t), solved for u
fn quasilinear(e: &Expr, u: &str, x: &str, t: &str, conds: &[Cond]) -> R<(Expr, String)> {
    let (ux, ut, u0) = (hidden(u, 1, 0), hidden(u, 0, 1), hidden(u, 0, 0));
    let ct = simplify(&deriv(e, &ut));
    let a = simplify(&div(deriv(e, &ux), ct.clone()));
    let rest = simplify(&subst(&subst(e, &ux, &Expr::zero()), &ut, &Expr::zero()));
    if conds.is_empty() {
        // a u_x + b u_t = c(u) with constant a, b: along x = a s, t = b s, du/ds = c(u)
        let ca = simplify(&deriv(e, &ux));
        let cb = ct.clone();
        let c = simplify(&neg(rest.clone()));
        let free_of = |w: &Expr, v: &[&str]| v.iter().all(|n| !w.contains_sym(n));
        if free_of(&ca, &[x, t, &u0])
            && free_of(&cb, &[x, t, &u0])
            && free_of(&c, &[x, t])
            && !cas::is_zero(&ca)
            && c.contains_sym(&u0)
        {
            let w = "w__";
            let g = cas::antiderivative(
                &simplify(&div(Expr::one(), subst(&c, &u0, &Expr::sym(w)))),
                w,
            )
            .ok_or("dsolve: can't integrate du/c(u) along the characteristics")?;
            let (xs, ts) = (Expr::sym(x), Expr::sym(t));
            let rhs = add2(
                div(xs.clone(), ca.clone()),
                arb("F", sub(mul2(cb.clone(), xs), mul2(ca.clone(), ts))),
            );
            if let Some(sol) = crate::ode2::invert(&g, &rhs, w) {
                return Ok((
                    simplify(&sol),
                    "Characteristics: along x = a s, t = b s the equation is du/ds = c(u); b x - a t is constant on each line, so the constant of integration is F(b x - a t).".into(),
                ));
            }
        }
    }
    if !cas::is_zero(&rest) || ct.contains_sym(&u0) || a.contains_sym(x) || a.contains_sym(t) {
        return Err("dsolve: only linear PDEs, u_t + a(u) u_x = 0 and a u_x + b u_t = c(u) can be solved exactly".into());
    }
    let [c] = conds else {
        return Err("dsolve: u_t + a(u) u_x = 0 needs the condition u(x, 0) == f(x)".into());
    };
    if c.d != (0, 0) || c.at[0] != Expr::sym(x) || !c.at[1].is_zero() {
        return Err("dsolve: u_t + a(u) u_x = 0 needs the condition u(x, 0) == f(x)".into());
    }
    let w = "w__";
    let arg = sub(
        Expr::sym(x),
        mul2(subst(&a, &u0, &Expr::sym(w)), Expr::sym(t)),
    );
    let eq = sub(Expr::sym(w), subst(&c.value, x, &arg));
    let (n, _) = crate::calc::num_den(&crate::calc::together(&simplify(&eq)));
    for r in cas::solve(&simplify(&n), w)? {
        let at0 = simplify(&sub(subst(&r, t, &Expr::zero()), c.value.clone()));
        if vanishes(&at0) {
            return Ok((
                simplify(&r),
                format!(
                    "Characteristics are straight lines along which u is constant: u = f(x - a(u) t), solved for u."
                ),
            ));
        }
    }
    Err("dsolve: can't solve u = f(x - a(u) t) for u".into())
}

// ---------- second order ----------

fn whole_line_initial<'a>(
    conds: &'a [Cond],
    x: &str,
    t: &str,
) -> Option<(Option<&'a Expr>, Option<&'a Expr>)> {
    let mut f = None;
    let mut g = None;
    for c in conds {
        if c.at[0] != Expr::sym(x) || !c.at[1].is_zero() || c.at[1].contains_sym(t) {
            return None;
        }
        match c.d {
            (0, 0) => f = Some(&c.value),
            (0, 1) => g = Some(&c.value),
            _ => return None,
        }
    }
    Some((f, g))
}

/// sqrt of c^2 as c (the sign of a wave speed only swaps F and G, or cos and sin terms that are even)
fn speed(c2: &Expr) -> Expr {
    match c2 {
        Expr::Pow(b, e) if e.num().is_some_and(|n| n == crate::num::Number::int(2)) => {
            (**b).clone()
        }
        _ => simplify(&sqrt(c2.clone())),
    }
}

fn wave(c2: &Expr, beta: &Expr, x: &str, t: &str, conds: &[Cond]) -> R<(Expr, String)> {
    let c = speed(c2);
    let (xs, ts) = (Expr::sym(x), Expr::sym(t));
    let minus = sub(xs.clone(), mul2(c.clone(), ts.clone()));
    let plus = add2(xs.clone(), mul2(c.clone(), ts.clone()));
    if cas::is_zero(beta) {
        if conds.is_empty() {
            return Ok((
                add2(arb("F", minus), arb("G", plus)),
                format!(
                    "Wave equation with speed c = {}: waves F(x - c t) and G(x + c t) moving right and left.",
                    show(&c)
                ),
            ));
        }
        if let Some((f, g)) = whole_line_initial(conds, x, t) {
            let f = f.cloned().unwrap_or_else(Expr::zero);
            let mut r = div(
                add2(subst(&f, x, &minus), subst(&f, x, &plus)),
                Expr::int(2),
            );
            if let Some(g) = g {
                let big_g = cas::antiderivative(g, x)
                    .ok_or("dsolve: can't integrate the initial velocity")?;
                r = add2(
                    r,
                    div(
                        sub(subst(&big_g, x, &plus), subst(&big_g, x, &minus)),
                        mul2(Expr::int(2), c.clone()),
                    ),
                );
            }
            return Ok((tidy(&r), "d'Alembert's formula: u = (f(x - c t) + f(x + c t))/2 + (1/(2c)) ∫ g from x - c t to x + c t.".into()));
        }
    }
    separation(Kind::Wave(c2.clone(), beta.clone()), x, t, conds)
}

fn heat(kappa: &Expr, beta: &Expr, x: &str, t: &str, conds: &[Cond]) -> R<(Expr, String)> {
    if let Some((Some(f), None)) = whole_line_initial(conds, x, t) {
        let ts = Expr::sym(t);
        let decay = exp(mul2(beta.clone(), ts.clone()));
        let kt = mul2(kappa.clone(), ts.clone());
        let parts = match expand(f) {
            Expr::Add(v) => v,
            o => vec![o],
        };
        let mut out = vec![];
        let mut ok = true;
        for p in &parts {
            // f'' = lam f: e^(kappa lam t) f
            let lam = simplify(&div(deriv(&deriv(p, x), x), p.clone()));
            if !lam.contains_sym(x) {
                out.push(mul2(p.clone(), exp(mul2(lam, kt.clone()))));
                continue;
            }
            // polynomial: sum (kappa t)^m/m! f^(2m)
            if let Some(co) = cas::poly_coeffs(p, x) {
                let mut d = p.clone();
                let mut m = 0i128;
                let mut s = vec![];
                let mut fact = 1i128;
                while !cas::is_zero(&d) && m <= co.len() as i128 {
                    s.push(div(
                        mul2(pow(kt.clone(), Expr::int(m)), d.clone()),
                        Expr::int(fact),
                    ));
                    d = deriv(&deriv(&d, x), x);
                    m += 1;
                    fact *= m;
                }
                out.push(add(s));
                continue;
            }
            // c e^(-a x^2): c e^(-a x^2/(1 + 4 a kappa t))/sqrt(1 + 4 a kappa t)
            let fs = match p {
                Expr::Mul(v) => v.clone(),
                o => vec![o.clone()],
            };
            let mut cc = vec![];
            let mut aa = None;
            for h in fs {
                match &h {
                    Expr::Pow(b, q)
                        if **b == Expr::Const(Const::E) && q.contains_sym(x) && aa.is_none() =>
                    {
                        let co = cas::poly_coeffs(&expand(q), x);
                        match co {
                            Some(co) if co.len() == 3 && cas::is_zero(&co[1]) => {
                                cc.push(exp(co[0].clone()));
                                aa = Some(neg(co[2].clone()));
                            }
                            _ => ok = false,
                        }
                    }
                    _ if !h.contains_sym(x) => cc.push(h),
                    _ => ok = false,
                }
            }
            match (aa, ok) {
                (Some(a), true) => {
                    let s = add2(Expr::one(), mul(vec![Expr::int(4), a.clone(), kt.clone()]));
                    out.push(mul(vec![
                        mul(cc),
                        exp(neg(div(
                            mul2(a, pow(Expr::sym(x), Expr::int(2))),
                            s.clone(),
                        ))),
                        pow(s, rat(-1, 2)),
                    ]));
                }
                _ => {
                    ok = false;
                    break;
                }
            }
        }
        if ok {
            return Ok((tidy(&mul2(decay, add(out))), "Heat equation on the whole line: the initial profile spreads by the heat kernel (each e^(i w x) decays like e^(-kappa w^2 t), a Gaussian widens).".into()));
        }
        return Err("dsolve: on the whole line the heat equation is solved for sums of exponentials, sines, cosines, polynomials and Gaussians e^(-a x^2)".into());
    }
    separation(Kind::Heat(kappa.clone(), beta.clone()), x, t, conds)
}

fn laplace(x: &str, y: &str, conds: &[Cond]) -> R<(Expr, String)> {
    let (xs, ys) = (Expr::sym(x), Expr::sym(y));
    // sides x = a (values along y) and y = b (values along x)
    let xside = |c: &Cond| c.at[1] == ys && !c.at[0].contains_sym(x) && !c.at[0].contains_sym(y);
    let yside = |c: &Cond| c.at[0] == xs && !c.at[1].contains_sym(x) && !c.at[1].contains_sym(y);
    let zero = |c: &Cond| cas::is_zero(&c.value);
    let nonzero_x = conds.iter().any(|c| xside(c) && !zero(c));
    let nonzero_y = conds.iter().any(|c| yside(c) && !zero(c));
    if !nonzero_x {
        return separation(Kind::Laplace, x, y, conds);
    }
    let swap = |c: &Cond| Cond {
        d: (c.d.1, c.d.0),
        at: [c.at[1].clone(), c.at[0].clone()],
        value: c.value.clone(),
    };
    let zeroed = |c: &Cond| Cond {
        d: c.d,
        at: c.at.clone(),
        value: Expr::zero(),
    };
    // the part with data on the x-sides only, solved with the roles of x and y swapped
    let part_x: Vec<Cond> = conds
        .iter()
        .map(|c| if xside(c) { swap(c) } else { swap(&zeroed(c)) })
        .collect();
    let (ux, note) = separation(Kind::Laplace, y, x, &part_x)?;
    if !nonzero_y {
        return Ok((ux, note));
    }
    let part_y: Vec<Cond> = conds
        .iter()
        .map(|c| {
            if yside(c) {
                Cond {
                    d: c.d,
                    at: c.at.clone(),
                    value: c.value.clone(),
                }
            } else {
                zeroed(c)
            }
        })
        .collect();
    let (uy, _) = separation(Kind::Laplace, x, y, &part_y)?;
    Ok((
        simplify(&add2(ux, uy)),
        format!(
            "{} The data on the two pairs of sides are solved apart and added.",
            note
        ),
    ))
}

/// a polynomial P with P_xx + P_yy = f, for a polynomial f
fn poisson_particular(f: &Expr, x: &str, y: &str) -> Option<Expr> {
    let mut p = Expr::zero();
    let mut rest = expand(f);
    for _ in 0..12 {
        if cas::is_zero(&rest) {
            return Some(simplify(&p));
        }
        cas::poly_coeffs(&rest, x)?;
        let once = cas::antiderivative(&rest, x)?;
        let twice = cas::antiderivative(&once, x)?;
        p = add2(p, twice.clone());
        rest = simplify(&expand(&neg(deriv(&deriv(&twice, y), y))));
    }
    None
}

/// u_t = kappa u_xx + f(x) on an interval
fn heat_source(kappa: &Expr, f: &Expr, x: &str, t: &str, conds: &[Cond]) -> R<(Expr, String)> {
    let ts = Expr::sym(t);
    let xs = Expr::sym(x);
    // v = -(1/kappa) ∫∫ f + A x + B, fitted to the boundary conditions
    let i1 = cas::antiderivative(&simplify(&div(neg(f.clone()), kappa.clone())), x)
        .ok_or("dsolve: can't integrate the source")?;
    let i2 = cas::antiderivative(&i1, x).ok_or("dsolve: can't integrate the source")?;
    let v = add(vec![
        i2,
        mul2(Expr::sym("A__"), xs.clone()),
        Expr::sym("B__"),
    ]);
    let mut eqs = vec![];
    let mut rest = vec![];
    for c in conds {
        if c.at[1] == ts && !c.at[0].contains_sym(x) && c.d.1 == 0 {
            let mut d = v.clone();
            for _ in 0..c.d.0 {
                d = deriv(&d, x);
            }
            if c.value.contains_sym(t) {
                return Err("dsolve: boundary values must be constants".into());
            }
            eqs.push(sub(subst(&d, x, &c.at[0]), c.value.clone()));
            rest.push(Cond {
                d: c.d,
                at: c.at.clone(),
                value: Expr::zero(),
            });
        } else {
            rest.push(Cond {
                d: c.d,
                at: c.at.clone(),
                value: c.value.clone(),
            });
        }
    }
    let vals = cas::solve_linear(&eqs, &["A__".to_string(), "B__".to_string()])?;
    let v = simplify(&subst(&subst(&v, "A__", &vals[0]), "B__", &vals[1]));
    // the rest starts at f0 - v
    for c in rest.iter_mut() {
        if c.at[0] == xs && c.d == (0, 0) {
            c.value = simplify(&sub(c.value.clone(), v.clone()));
        }
    }
    let (w, _) = heat(kappa, &Expr::zero(), x, t, &rest)?;
    Ok((
        tidy(&add2(v.clone(), w)),
        format!(
            "Heat equation with a source: the steady state {} takes the source and the boundary values; the rest decays by separation of variables.",
            show(&v)
        ),
    ))
}

fn tidy(e: &Expr) -> Expr {
    let a = simplify(e);
    let b = crate::ode2::prefer_expanded(&a);
    if show(&b).len() < show(&a).len() {
        b
    } else {
        a
    }
}

// ---------- separation of variables ----------

#[derive(Clone)]
enum Kind {
    /// u_t = kappa u_xx + beta u
    Heat(Expr, Expr),
    /// u_tt = c2 u_xx + beta u
    Wave(Expr, Expr),
    Laplace,
}

/// sin(m n pi) = 0, cos(m n pi) = (-1)^(m n) for a whole number n
fn whole_n(e: &Expr, n: &str) -> Expr {
    let e = e.map_children(&mut |c| whole_n(c, n));
    if let Expr::Func(f @ (Func::Sin | Func::Cos), u) = &e {
        let m = simplify(&div((**u).clone(), mul2(Expr::sym(n), pi())));
        if m.num().is_some_and(|q| q.is_integer()) {
            return match f {
                Func::Sin => Expr::zero(),
                _ => pow(Expr::int(-1), mul2(m, Expr::sym(n))),
            };
        }
    }
    e
}

fn separation(kind: Kind, x: &str, t: &str, conds: &[Cond]) -> R<(Expr, String)> {
    let (xs, ts) = (Expr::sym(x), Expr::sym(t));
    // boundary conditions at x = 0 and x = L: (value or slope, value)
    let mut sides: Vec<(Expr, usize, Expr)> = vec![];
    let mut init: Vec<(usize, Expr, Expr)> = vec![];
    for c in conds {
        if c.at[1] == ts && !c.at[0].contains_sym(t) && !c.at[0].contains_sym(x) && c.d.1 == 0 {
            sides.push((c.at[0].clone(), c.d.0, c.value.clone()));
        } else if c.at[0] == xs
            && !c.at[1].contains_sym(x)
            && !c.at[1].contains_sym(t)
            && c.d.0 == 0
        {
            init.push((c.d.1, c.at[1].clone(), c.value.clone()));
        } else {
            return Err("dsolve: conditions are u(a, t) or d(u, x)(a, t) on the boundary and u(x, t0), d(u, t)(x, t0) at the start".into());
        }
    }
    if sides.len() != 2 {
        return Err(
            "dsolve: give a condition at each end, u(0, t) == ... and u(L, t) == ...".into(),
        );
    }
    sides.sort_by(|p, q| {
        crate::numeric::value(&p.0)
            .partial_cmp(&crate::numeric::value(&q.0))
            .unwrap_or(std::cmp::Ordering::Equal)
    });
    if !sides[0].0.is_zero() {
        return Err("dsolve: put the interval at 0 .. L".into());
    }
    let l = sides[1].0.clone();
    let (d0, d1) = (sides[0].1, sides[1].1);
    let (v0, v1) = (sides[0].2.clone(), sides[1].2.clone());
    if v0.contains_sym(t) || v1.contains_sym(t) {
        return Err("dsolve: boundary values must be constants".into());
    }
    // steady part w for constant Dirichlet values (heat and wave without a u term)
    let mut w = Expr::zero();
    if !(cas::is_zero(&v0) && cas::is_zero(&v1)) {
        let beta0 = match &kind {
            Kind::Heat(_, b) | Kind::Wave(_, b) => cas::is_zero(b),
            Kind::Laplace => false,
        };
        if d0 != 0 || d1 != 0 || !beta0 {
            return Err("dsolve: nonzero boundary values are supported for u(0, t) and u(L, t) of the heat and wave equations".into());
        }
        w = add2(
            v0.clone(),
            div(mul2(sub(v1, v0.clone()), xs.clone()), l.clone()),
        );
    }
    let n = "n";
    let ns = Expr::sym(n);
    // eigenfunctions: (X_n, frequency mu_n, first n)
    let (half, cosine) = match (d0, d1) {
        (0, 0) => (false, false),
        (1, 1) => (false, true),
        (0, 1) => (true, false),
        (1, 0) => (true, true),
        _ => return Err("dsolve: boundary conditions are values u or slopes d(u, x)".into()),
    };
    let mu = |k: &Expr| -> Expr {
        let m = if half {
            sub(k.clone(), rat(1, 2))
        } else {
            k.clone()
        };
        simplify(&div(mul2(m, pi()), l.clone()))
    };
    let xn = |k: &Expr| -> Expr {
        let a = mul2(mu(k), xs.clone());
        func(if cosine { Func::Cos } else { Func::Sin }, a)
    };
    let n_first = if cosine && !half { 0 } else { 1 };
    // the time (or y) part of mode k from the coefficients of f and g
    let laplace = matches!(kind, Kind::Laplace);
    let ifind = |d: usize| {
        init.iter()
            .find(|(dd, _, _)| *dd == d)
            .map(|(_, a, v)| (a.clone(), v.clone()))
    };
    // Laplace: two sides in y, one with the data and the other at zero
    let lap_err = "dsolve: for the Laplace equation give two sides in y, one of them at zero: u(x, 0) == 0 and u(x, H) == f(x), or u(x, 0) == f(x) and u(x, H) == 0";
    let mut other_side = Expr::zero();
    let (f_at, f) = if laplace {
        if init.len() != 2 || init.iter().any(|(d, _, _)| *d != 0) {
            return Err(lap_err.into());
        }
        let i = if cas::is_zero(&init[0].2) { 1 } else { 0 };
        if !cas::is_zero(&init[1 - i].2) || vanishes(&sub(init[0].1.clone(), init[1].1.clone())) {
            return Err(lap_err.into());
        }
        other_side = init[1 - i].1.clone();
        (init[i].1.clone(), init[i].2.clone())
    } else {
        match ifind(0) {
            Some(p) => p,
            None => return Err("dsolve: give the starting profile u(x, 0) == f(x)".into()),
        }
    };
    if !f_at.is_zero() && !matches!(kind, Kind::Laplace) {
        return Err("dsolve: start at t = 0".into());
    }
    let g = ifind(1).map(|p| p.1);
    let f = simplify(&sub(f, subst(&w, t, &f_at)));
    let mode = |k: &Expr, a: Expr, b: Option<Expr>| -> R<Expr> {
        let m2 = pow(mu(k), Expr::int(2));
        Ok(match &kind {
            Kind::Heat(kappa, beta) => mul2(
                a,
                exp(mul2(sub(beta.clone(), mul2(kappa.clone(), m2)), ts.clone())),
            ),
            Kind::Wave(c2, beta) => {
                let om = if cas::is_zero(beta) {
                    simplify(&mul2(speed(c2), mu(k)))
                } else {
                    simplify(&sqrt(sub(mul2(c2.clone(), m2), beta.clone())))
                };
                let mut r = mul2(a, func(Func::Cos, mul2(om.clone(), ts.clone())));
                if let Some(b) = b {
                    r = add2(
                        r,
                        div(mul2(b, func(Func::Sin, mul2(om.clone(), ts.clone()))), om),
                    );
                }
                r
            }
            Kind::Laplace => {
                // the data sits at y = f_at; the other side (y = 0 or the given one) is 0
                let m = mu(k);
                let rise = simplify(&sub(ts.clone(), other_side.clone()));
                let height = simplify(&sub(f_at.clone(), other_side.clone()));
                mul2(
                    a,
                    div(
                        func(Func::Sinh, mul2(m.clone(), rise)),
                        func(Func::Sinh, mul2(m, height)),
                    ),
                )
            }
        })
    };
    let norm = |k: i128| -> Expr {
        if cosine && !half && k == 0 {
            l.clone()
        } else {
            div(l.clone(), Expr::int(2))
        }
    };
    let coef = |h: &Expr, k: i128| -> R<Expr> {
        let integrand = simplify(&mul2(h.clone(), xn(&Expr::int(k))));
        let v = crate::cas_cmd::definite(&integrand, x, &Expr::zero(), &l, 0)?;
        Ok(simplify(&div(v, norm(k))))
    };
    let g = g.map(|g| simplify(&g));
    // 1. a finite sum of modes
    let mut terms = vec![];
    let mut fit_f = vec![];
    let mut fit_g = vec![];
    for k in n_first..=n_first + 15 {
        let a = coef(&f, k)?;
        let b = match &g {
            Some(g) => coef(g, k)?,
            None => Expr::zero(),
        };
        if crate::cas_cmd::has_float_num(&a) || crate::cas_cmd::has_float_num(&b) {
            break;
        }
        if !cas::is_zero(&a) || !cas::is_zero(&b) {
            let kk = Expr::int(k);
            fit_f.push(mul2(a.clone(), xn(&kk)));
            fit_g.push(mul2(b.clone(), xn(&kk)));
            terms.push(mul2(mode(&kk, a, Some(b))?, xn(&kk)));
        }
    }
    let finite_f = vanishes(&sub(f.clone(), add(fit_f.clone())));
    let finite_g = g
        .as_ref()
        .is_none_or(|g| vanishes(&sub(g.clone(), add(fit_g.clone()))));
    let what = match kind {
        Kind::Heat(..) => "Heat equation",
        Kind::Wave(..) => "Wave equation",
        Kind::Laplace => "Laplace equation",
    };
    let basis = show(&xn(&ns));
    if finite_f && finite_g {
        let r = tidy(&add2(w.clone(), add(terms)));
        return Ok((
            r,
            format!(
                "{} by separation of variables: the modes {} fit the boundary conditions, and the start is a finite sum of them.",
                what, basis
            ),
        ));
    }
    // 2. a Fourier series with coefficients for every n
    let series_coef = |h: &Expr| -> R<Expr> {
        let integrand = simplify(&mul2(h.clone(), xn(&ns)));
        let big = cas::antiderivative(&integrand, x)
            .ok_or("dsolve: can't integrate the starting profile against the modes")?;
        let v = sub(subst(&big, x, &l), subst(&big, x, &Expr::zero()));
        let v = simplify(&whole_n(&simplify(&v), n));
        Ok(simplify(&div(v, div(l.clone(), Expr::int(2)))))
    };
    if half {
        return Err(
            "dsolve: a series solution for mixed boundary conditions is not supported".into(),
        );
    }
    let a = series_coef(&f)?;
    let b = match &g {
        Some(g) => Some(series_coef(g)?),
        None => None,
    };
    // check the general coefficient against the computed ones
    for k in 1..=3 {
        let want = coef(&f, k)?;
        if !vanishes(&sub(subst(&a, n, &Expr::int(k)), want)) {
            return Err("dsolve: the Fourier coefficients of the start could not be found".into());
        }
    }
    let term = simplify(&mode(&ns, a, b)?);
    let term = simplify(&mul2(term, xn(&ns)));
    let mut out = vec![w];
    if cosine && n_first == 0 {
        out.push(mode(
            &Expr::zero(),
            coef(&f, 0)?,
            g.as_ref().map(|g| coef(g, 0)).transpose()?,
        )?);
    }
    out.push(Expr::Apply(
        "sum".into(),
        vec![term, ns.clone(), Expr::one(), Expr::sym("inf")],
    ));
    Ok((
        simplify(&add(out)),
        format!(
            "{} by separation of variables: u is a series of the modes {} with the Fourier coefficients of the start.",
            what, basis
        ),
    ))
}
