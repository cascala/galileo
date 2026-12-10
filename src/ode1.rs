//! More ODE methods: nonlinear first-order equations (exact equations and integrating
//! factors, y' = F(a x + b y), homogeneous, Bernoulli, Riccati, Clairaut), linear
//! second-order equations with variable coefficients (Airy, Bessel, polynomial and
//! exponential solutions, reduction of order, variation of parameters) and
//! autonomous second-order equations.

use crate::build::*;
use crate::calc::{deriv, expand, num_den, simplify, subst, together};
use crate::cas;
use crate::expr::Expr;
use crate::ode2::{self, Separable};
use crate::print::show;

fn free(e: &Expr, v: &str) -> bool {
    !e.contains_sym(v)
}

/// e == 0 as a function: symbolically, or at sample points for every symbol
pub fn vanishes(e: &Expr) -> bool {
    if cas::is_zero(e) {
        return true;
    }
    let syms = e.symbols();
    let samples = [0.37, 0.61, 1.13, 1.71];
    let mut seen = 0;
    for k in 0..samples.len() {
        let mut v = e.clone();
        for (i, s) in syms.iter().enumerate() {
            let t = samples[(k + i) % samples.len()] + 0.29 * i as f64;
            v = subst(&v, s, &Expr::float(t));
        }
        let n = crate::numeric::value(&v);
        if !n.is_finite() {
            continue;
        }
        if n.abs() > 1e-8 {
            return false;
        }
        seen += 1;
    }
    seen >= 2
}

/// a first-order solution: y = s, or the implicit equation l == r
pub fn sol_subst(s: &Separable, v: &str, by: &Expr) -> Separable {
    match s {
        Separable::Explicit(e) => Separable::Explicit(simplify(&subst(e, v, by))),
        Separable::Implicit(l, r) => {
            Separable::Implicit(simplify(&subst(l, v, by)), simplify(&subst(r, v, by)))
        }
    }
}

fn c1() -> Expr {
    Expr::sym("C1")
}

/// y' + p y = q: (integral of mu q + C1) / mu
fn linear1(p: &Expr, q: &Expr, x: &str) -> Option<Expr> {
    let ip = cas::antiderivative(&simplify(p), x)?;
    let mu = simplify(&exp(ip));
    let iq = cas::antiderivative(&simplify(&mul2(mu.clone(), q.clone())), x)?;
    Some(simplify(&div(add2(iq, c1()), mu)))
}

/// y' = r(x, y): linear, separable, or one of the methods below
pub fn solve_first(r: &Expr, y: &str, x: &str) -> Option<(Separable, String)> {
    let r = simplify(r);
    let ys = Expr::sym(y);
    let p = simplify(&deriv(&r, y));
    if free(&p, y) {
        // y' = p y + q
        let q = simplify(&sub(r.clone(), mul2(p.clone(), ys.clone())));
        if free(&q, y) {
            let s = linear1(&neg(p), &q, x)?;
            return Some((Separable::Explicit(s), "Linear: integrating factor.".into()));
        }
    }
    if ode2::split_separable(&r, y, x).is_some() {
        if let Ok((s, notes)) = ode2::separable(&r, y, x, None) {
            return Some((s, notes.join(" ")));
        }
    }
    let (n, d) = num_den(&together(&r));
    // M + N y' = 0 with M = -n, N = d
    first_order(&neg(n), &d, y, x)
}

/// M(x, y) + N(x, y) y' = 0, not linear and not separable
pub fn first_order(m: &Expr, n: &Expr, y: &str, x: &str) -> Option<(Separable, String)> {
    let r = simplify(&div(neg(m.clone()), n.clone()));
    if let Some(s) = exact(m, n, y, x) {
        return Some(s);
    }
    if let Some(s) = linear_argument(&r, y, x) {
        return Some(s);
    }
    if let Some(s) = homogeneous(&r, y, x) {
        return Some(s);
    }
    if let Some(s) = bernoulli_riccati(&r, y, x) {
        return Some(s);
    }
    if let Some(s) = shifted_homogeneous(&r, y, x) {
        return Some(s);
    }
    if let Some(s) = x_as_unknown(&r, y, x) {
        return Some(s);
    }
    None
}

/// y' = (a1 x + b1 y + c1)/(a2 x + b2 y + c2): moving the origin to where both lines
/// meet makes it homogeneous
fn shifted_homogeneous(r: &Expr, y: &str, x: &str) -> Option<(Separable, String)> {
    let (n, d) = num_den(&together(r));
    let lin = |e: &Expr| -> Option<(Expr, Expr, Expr)> {
        let e = expand(e);
        let a = simplify(&deriv(&e, x));
        let b = simplify(&deriv(&e, y));
        if !(free(&a, x) && free(&a, y) && free(&b, x) && free(&b, y)) {
            return None;
        }
        let c = simplify(&subst(&subst(&e, x, &Expr::zero()), y, &Expr::zero()));
        Some((a, b, c))
    };
    let (a1, b1, c1) = lin(&n)?;
    let (a2, b2, c2) = lin(&d)?;
    if cas::is_zero(&c1) && cas::is_zero(&c2) {
        return None;
    }
    let det = simplify(&sub(
        mul2(a1.clone(), b2.clone()),
        mul2(a2.clone(), b1.clone()),
    ));
    if cas::is_zero(&det) {
        return None;
    }
    let h = simplify(&div(
        sub(mul2(b1.clone(), c2.clone()), mul2(b2.clone(), c1.clone())),
        det.clone(),
    ));
    let k = simplify(&div(
        sub(mul2(a2.clone(), c1.clone()), mul2(a1.clone(), c2.clone())),
        det,
    ));
    let (xs, ys) = (Expr::sym(x), Expr::sym(y));
    let moved = simplify(&subst(
        &subst(r, x, &add2(xs.clone(), h.clone())),
        y,
        &add2(ys.clone(), k.clone()),
    ));
    let (sol, _) = homogeneous(&moved, y, x)?;
    let xb = sub(xs, h.clone());
    let sol = match sol {
        Separable::Explicit(e) => {
            Separable::Explicit(simplify(&add2(subst(&e, x, &xb), k.clone())))
        }
        Separable::Implicit(l, rr) => {
            let yb = sub(ys, k.clone());
            let back = |e: &Expr| simplify(&subst(&subst(e, y, &yb), x, &xb));
            Separable::Implicit(back(&l), back(&rr))
        }
    };
    Some((
        sol,
        format!(
            "Both lines meet at ({}, {}); with that point as origin the equation is homogeneous.",
            show(&h),
            show(&k)
        ),
    ))
}

/// dx/dy = 1/r is linear or Bernoulli in x: solve for x as a function of y
fn x_as_unknown(r: &Expr, y: &str, x: &str) -> Option<(Separable, String)> {
    let rr = simplify(&div(Expr::one(), r.clone()));
    let xs = Expr::sym(x);
    let p = simplify(&deriv(&rr, x));
    let sol = if free(&p, x) {
        let q = simplify(&sub(rr.clone(), mul2(p.clone(), xs.clone())));
        if !free(&q, x) {
            return None;
        }
        linear1(&neg(p), &q, y)?
    } else {
        let (s, _) = bernoulli_riccati(&rr, x, y)?;
        match s {
            Separable::Explicit(e) => e,
            Separable::Implicit(..) => return None,
        }
    };
    Some((
        Separable::Implicit(xs, sol),
        "As an equation for x(y), dx/dy = 1/y' is linear (or Bernoulli) in x.".into(),
    ))
}

/// F(x, y) == C1 when M dx + N dy is exact, perhaps after an integrating factor
/// that depends on x or on y alone
fn exact(m: &Expr, n: &Expr, y: &str, x: &str) -> Option<(Separable, String)> {
    let potential = |m: &Expr, n: &Expr| -> Option<Expr> {
        if !vanishes(&sub(deriv(m, y), deriv(n, x))) {
            return None;
        }
        let fm = cas::antiderivative(&simplify(m), x)?;
        let h = simplify(&sub(n.clone(), deriv(&fm, y)));
        if !vanishes(&deriv(&h, x)) {
            return None;
        }
        let h = simplify(&subst(&h, x, &Expr::float(0.0)));
        let h = if h.contains_sym(x) { return None } else { h };
        let hi = if cas::is_zero(&h) {
            Expr::zero()
        } else {
            cas::antiderivative(&h, y)?
        };
        Some(simplify(&add2(fm, hi)))
    };
    let mut note =
        "Exact equation: M dx + N dy with M_y = N_x is dF = 0, so F(x, y) = C1.".to_string();
    let f = potential(m, n).or_else(|| {
        let my = deriv(m, y);
        let nx = deriv(n, x);
        let (xs, ys) = (Expr::sym(x), Expr::sym(y));
        for den in [
            sub(mul2(xs.clone(), m.clone()), mul2(ys.clone(), n.clone())),
            add2(mul2(xs.clone(), m.clone()), mul2(ys.clone(), n.clone())),
            // y dx - x dy is exact over x^2 + y^2 (it is d atan(x/y)) and over x y
            add2(pow(xs.clone(), Expr::int(2)), pow(ys.clone(), Expr::int(2))),
            mul2(xs.clone(), ys.clone()),
        ] {
            let den = simplify(&den);
            if cas::is_zero(&den) {
                continue;
            }
            let mu = div(Expr::one(), den);
            let (mm, nn) = (simplify(&mul2(mu.clone(), m.clone())), simplify(&mul2(mu.clone(), n.clone())));
            if vanishes(&sub(deriv(&mm, y), deriv(&nn, x))) {
                if let Some(f) = potential(&mm, &nn) {
                    note = format!("Not exact as written; the integrating factor {} makes it exact, so F(x, y) = C1.", show(&mu));
                    return Some(f);
                }
            }
        }
        let qx = simplify(&div(sub(my.clone(), nx.clone()), n.clone()));
        let mu = if free(&qx, y) && !cas::is_zero(&qx) {
            simplify(&exp(cas::antiderivative(&qx, x)?))
        } else {
            let qy = simplify(&div(sub(nx, my), m.clone()));
            if !(free(&qy, x) && !cas::is_zero(&qy)) {
                return None;
            }
            simplify(&exp(cas::antiderivative(&qy, y)?))
        };
        note = format!(
            "Not exact as written; the integrating factor {} makes it exact, so F(x, y) = C1.",
            show(&mu)
        );
        potential(&simplify(&mul2(mu.clone(), m.clone())), &simplify(&mul2(mu, n.clone())))
    })?;
    let f = simplify(&f);
    let sol = match ode2::invert(&f, &c1(), y) {
        Some(s) => Separable::Explicit(s),
        None => Separable::Implicit(f, c1()),
    };
    Some((sol, note))
}

/// y' = F(k x + y): u = k x + y gives the separable u' = k + F(u)
fn linear_argument(r: &Expr, y: &str, x: &str) -> Option<(Separable, String)> {
    let ry = simplify(&deriv(r, y));
    if cas::is_zero(&ry) {
        return None;
    }
    let k = simplify(&div(deriv(r, x), ry));
    if !(free(&k, x) && free(&k, y)) || cas::is_zero(&k) {
        return None;
    }
    let u = "u__";
    let us = Expr::sym(u);
    let xs = Expr::sym(x);
    let ru = simplify(&subst(r, y, &sub(us.clone(), mul2(k.clone(), xs.clone()))));
    if !vanishes(&deriv(&ru, x)) {
        return None;
    }
    let ru = simplify(&subst(&ru, x, &Expr::zero()));
    let (s, _) = ode2::separable(&simplify(&add2(k.clone(), ru)), u, x, None).ok()?;
    let back = add2(Expr::sym(y), mul2(k.clone(), xs.clone()));
    let s = match s {
        Separable::Explicit(e) => Separable::Explicit(simplify(&sub(e, mul2(k.clone(), xs)))),
        o => sol_subst(&o, u, &back),
    };
    Some((
        s,
        format!(
            "The right side depends on u = {} only; u' = {} + F(u) is separable.",
            show(&back),
            show(&k)
        ),
    ))
}

/// y' = F(y/x): v = y/x gives x v' = F(v) - v
fn homogeneous(r: &Expr, y: &str, x: &str) -> Option<(Separable, String)> {
    let v = "v__";
    let vs = Expr::sym(v);
    let xs = Expr::sym(x);
    let rv = simplify(&subst(r, y, &mul2(vs.clone(), xs.clone())));
    if !vanishes(&deriv(&rv, x)) {
        return None;
    }
    let rv = simplify(&subst(&rv, x, &Expr::one()));
    let rhs = simplify(&div(sub(rv, vs), xs.clone()));
    let (s, _) = ode2::separable(&rhs, v, x, None).ok()?;
    let s = match s {
        Separable::Explicit(e) => Separable::Explicit(simplify(&mul2(xs.clone(), e))),
        o => sol_subst(&o, v, &div(Expr::sym(y), xs)),
    };
    Some((
        s,
        "Homogeneous: y' = F(y/x); with y = v x the equation x v' = F(v) - v is separable.".into(),
    ))
}

/// powers of y in r: the coefficient of each y^k (k a number)
fn y_powers(r: &Expr, y: &str) -> Option<Vec<(Expr, Expr)>> {
    let terms = match expand(r) {
        Expr::Add(v) => v,
        t => vec![t],
    };
    let ys = Expr::sym(y);
    let mut out: Vec<(Expr, Expr)> = vec![];
    for t in terms {
        let k = if free(&t, y) {
            Expr::zero()
        } else {
            simplify(&div(mul2(ys.clone(), deriv(&t, y)), t.clone()))
        };
        if !k.symbols().is_empty() || k.num().is_none() {
            return None;
        }
        let c = simplify(&div(t, pow(ys.clone(), k.clone())));
        if !free(&c, y) {
            return None;
        }
        match out.iter_mut().find(|(kk, _)| *kk == k) {
            Some(e) => e.1 = add2(e.1.clone(), c),
            None => out.push((k, c)),
        }
    }
    Some(out)
}

/// y' = P y + Q y^n (Bernoulli) and y' = q0 + q1 y + q2 y^2 (Riccati)
fn bernoulli_riccati(r: &Expr, y: &str, x: &str) -> Option<(Separable, String)> {
    let pw = y_powers(r, y)?;
    let ys = Expr::sym(y);
    let get = |k: i128| -> Expr {
        pw.iter()
            .find(|(kk, _)| *kk == Expr::int(k))
            .map(|(_, c)| simplify(c))
            .unwrap_or_else(Expr::zero)
    };
    let others: Vec<&(Expr, Expr)> = pw
        .iter()
        .filter(|(k, _)| *k != Expr::one() && *k != Expr::zero())
        .collect();
    // Bernoulli
    if others.len() == 1 && pw.iter().all(|(k, _)| *k != Expr::zero()) {
        let (nk, q) = others[0].clone();
        let p = get(1);
        let one_n = simplify(&sub(Expr::one(), nk.clone()));
        // v = y^(1-n): v' = (1-n) (P v + Q)
        let v = linear1(&neg(mul2(one_n.clone(), p)), &mul2(one_n.clone(), q), x)?;
        let s = simplify(&pow(v, pow(one_n.clone(), Expr::int(-1))));
        return Some((
            Separable::Explicit(s),
            format!(
                "Bernoulli equation y' = P y + Q y^n with n = {}: v = y^({}) solves a linear equation.",
                show(&nk),
                show(&one_n)
            ),
        ));
    }
    // Riccati
    if pw
        .iter()
        .all(|(k, _)| [Expr::zero(), Expr::one(), Expr::int(2)].contains(k))
    {
        let (q0, q1, q2) = (get(0), get(1), get(2));
        if cas::is_zero(&q2) || cas::is_zero(&q0) {
            return None;
        }
        let xs = Expr::sym(x);
        let resid = |yp: &Expr| {
            simplify(&sub(
                deriv(yp, x),
                add(vec![
                    q0.clone(),
                    mul2(q1.clone(), yp.clone()),
                    mul2(q2.clone(), pow(yp.clone(), Expr::int(2))),
                ]),
            ))
        };
        let a = Expr::sym("a__");
        let mut yp = None;
        'outer: for k in [1, -1, 0, 2, -2] {
            let cand = mul2(a.clone(), pow(xs.clone(), Expr::int(k)));
            let res = resid(&cand);
            let at = simplify(&subst(&res, x, &rat(13, 10)));
            let (nn, _) = num_den(&together(&at));
            if let Ok(roots) = cas::solve(&simplify(&nn), "a__") {
                for root in roots {
                    if !root.symbols().is_empty() && root.symbols().iter().any(|s| s == x) {
                        continue;
                    }
                    let c = subst(&cand, "a__", &root);
                    if !cas::is_zero(&root) && vanishes(&resid(&c)) {
                        yp = Some(simplify(&c));
                        break 'outer;
                    }
                }
            }
        }
        let Some(yp) = yp else {
            // y = -u'/(q2 u) gives the linear u'' - (q1 + q2'/q2) u' + q0 q2 u = 0
            let a = [
                simplify(&mul2(q0.clone(), q2.clone())),
                simplify(&neg(add2(q1.clone(), div(deriv(&q2, x), q2.clone())))),
                Expr::one(),
            ];
            let (b, _) = basis2(&a, x)?;
            let u = add2(b[0].clone(), mul2(c1(), b[1].clone()));
            let s = simplify(&div(neg(deriv(&u, x)), mul2(q2.clone(), u)));
            return Some((
                Separable::Explicit(s),
                "Riccati equation: y = -u'/(q2 u) turns it into a linear second-order equation for u.".into(),
            ));
        };
        // y = yp + 1/v: v' = -(q1 + 2 q2 yp) v - q2
        let v = linear1(
            &add2(q1.clone(), mul(vec![Expr::int(2), q2.clone(), yp.clone()])),
            &neg(q2.clone()),
            x,
        )?;
        let s = simplify(&add2(yp.clone(), pow(v, Expr::int(-1))));
        let _ = ys;
        return Some((
            Separable::Explicit(s),
            format!(
                "Riccati equation with the particular solution {y} = {p}; {y} = {p} + 1/v gives a linear equation for v.",
                p = show(&yp)
            ),
        ));
    }
    None
}

/// e(x, y, p) = 0 with p = y' and the family of lines y = C1 x + f(C1) (Clairaut):
/// the general solution when the equation is linear in y
pub fn clairaut(e: &Expr, y0: &str, y1: &str, x: &str) -> Option<Expr> {
    let cy = simplify(&deriv(e, y0));
    if !cy.symbols().is_empty() || cas::is_zero(&cy) {
        return None;
    }
    let rest = subst(&subst(e, y0, &Expr::zero()), y1, &c1());
    let s = simplify(&div(neg(rest), cy));
    let check = subst(&subst(e, y0, &s), y1, &deriv(&s, x));
    if !free(&s, y1) || !vanishes(&check) {
        return None;
    }
    Some(s)
}

/// solutions of a2 y'' + a1 y' + a0 y = 0 (a basis of two), with a note
pub fn basis2(a: &[Expr], x: &str) -> Option<(Vec<Expr>, String)> {
    let xs = Expr::sym(x);
    let p = simplify(&div(a[1].clone(), a[2].clone()));
    let q = simplify(&div(a[0].clone(), a[2].clone()));
    let isconst = |e: &Expr| e.symbols().iter().all(|s| s != x);
    // Airy: y'' = (al x + be) y
    if cas::is_zero(&p) {
        if let Some(c) = cas::poly_coeffs(&expand(&neg(q.clone())), x) {
            if c.len() == 2 && !cas::is_zero(&c[1]) && isconst(&c[0]) && isconst(&c[1]) {
                let (be, al) = (c[0].clone(), c[1].clone());
                let z = simplify(&mul2(
                    pow(al.clone(), rat(1, 3)),
                    add2(xs.clone(), div(be, al)),
                ));
                return Some((
                    vec![
                        Expr::Apply("airyai".into(), vec![z.clone()]),
                        Expr::Apply("airybi".into(), vec![z]),
                    ],
                    "Airy equation y'' = (a x + b) y: the Airy functions airyai and airybi.".into(),
                ));
            }
        }
        // y'' + c x^m y = 0: sqrt(x) Z_nu(2 sqrt(c) x^((m+2)/2)/(m+2)), nu = 1/(m+2)
        let lq = simplify(&div(mul2(xs.clone(), deriv(&q, x)), q.clone()));
        if let Some(m) = lq.num() {
            let m = Expr::Num(m);
            let c = simplify(&div(q.clone(), pow(xs.clone(), m.clone())));
            if isconst(&c) && !cas::is_zero(&m) && numeric_pos(&c) {
                let m2 = simplify(&add2(m.clone(), Expr::int(2)));
                // |m + 2|: the order and the argument stay positive (y'' + y/x^4 = 0 has
                // argument 1/x, not -1/x)
                let m2 = if numeric_pos(&m2) {
                    m2
                } else {
                    simplify(&neg(m2))
                };
                let nu = simplify(&pow(m2.clone(), Expr::int(-1)));
                let z = simplify(&div(
                    mul(vec![
                        Expr::int(2),
                        pow(c, rat(1, 2)),
                        pow(
                            xs.clone(),
                            div(simplify(&add2(m.clone(), Expr::int(2))), Expr::int(2)),
                        ),
                    ]),
                    m2,
                ));
                let sq = pow(xs.clone(), rat(1, 2));
                if nu == rat(1, 2) {
                    // order 1/2: sqrt(z) J and Y are sin(z) and cos(z)
                    // sqrt(x)/sqrt(z) with z = K x^e is x^((1 - e)/2) up to a constant
                    let e = simplify(&div(add2(m.clone(), Expr::int(2)), Expr::int(2)));
                    let w = pow(
                        xs.clone(),
                        simplify(&div(sub(Expr::one(), e), Expr::int(2))),
                    );
                    return Some((
                        vec![
                            simplify(&mul2(w.clone(), func(crate::expr::Func::Sin, z.clone()))),
                            simplify(&mul2(w, func(crate::expr::Func::Cos, z))),
                        ],
                        "y'' + c x^m y = 0 turns into Bessel's equation of order 1/2 with y = sqrt(x) u, whose solutions are sines and cosines.".into(),
                    ));
                }
                return Some((
                    vec![
                        mul2(
                            sq.clone(),
                            Expr::Apply("besselj".into(), vec![nu.clone(), z.clone()]),
                        ),
                        mul2(sq, Expr::Apply("bessely".into(), vec![nu, z])),
                    ],
                    "y'' + c x^m y = 0 turns into Bessel's equation with y = sqrt(x) u.".into(),
                ));
            }
        }
    }
    // Bessel: y'' + y'/x + (k^2 - nu^2/x^2) y = 0
    if vanishes(&sub(p.clone(), pow(xs.clone(), Expr::int(-1)))) {
        if let Some(c) = cas::poly_coeffs(
            &expand(&simplify(&mul2(q.clone(), pow(xs.clone(), Expr::int(2))))),
            x,
        ) {
            if c.len() == 3
                && cas::is_zero(&c[1])
                && isconst(&c[0])
                && isconst(&c[2])
                && numeric_pos(&c[2])
            {
                let nu = simplify(&pow(neg(c[0].clone()), rat(1, 2)));
                let k = simplify(&pow(c[2].clone(), rat(1, 2)));
                let z = simplify(&mul2(k, xs.clone()));
                // half-integer order: elementary solutions, the factor sqrt(2/pi) dropped
                let jy = crate::special::half_bessel("besselj", &[nu.clone(), z.clone()]).zip(
                    crate::special::half_bessel("bessely", &[nu.clone(), z.clone()]),
                );
                if let Some((j, y)) = jy {
                    let c = div(
                        sqrt(Expr::Const(crate::expr::Const::Pi)),
                        sqrt(Expr::int(2)),
                    );
                    return Some((
                        vec![simplify(&mul2(c.clone(), j)), simplify(&mul2(neg(c), y))],
                        "Bessel's equation x^2 y'' + x y' + (k^2 x^2 - nu^2) y = 0 with nu = n + 1/2: besselj(nu, k x) and bessely(nu, k x) are elementary, sines and cosines over powers of x.".into(),
                    ));
                }
                return Some((
                    vec![
                        Expr::Apply("besselj".into(), vec![nu.clone(), z.clone()]),
                        Expr::Apply("bessely".into(), vec![nu, z]),
                    ],
                    "Bessel's equation x^2 y'' + x y' + (k^2 x^2 - nu^2) y = 0: besselj(nu, k x) and bessely(nu, k x).".into(),
                ));
            }
        }
    }
    if let Some(r) = exact2(a, x)
        .or_else(|| exp_bessel(&p, &q, x))
        .or_else(|| normal_form(&p, &q, x))
        .or_else(|| new_variable(&p, &q, x))
    {
        return Some(r);
    }
    // one simple solution (a polynomial, e^(k x), x^k), then reduction of order
    let lop = |yv: &Expr| -> Expr {
        simplify(&add(vec![
            mul2(a[2].clone(), deriv(&deriv(yv, x), x)),
            mul2(a[1].clone(), deriv(yv, x)),
            mul2(a[0].clone(), yv.clone()),
        ]))
    };
    let mut found: Vec<Expr> = vec![];
    for deg in 0..=6usize {
        let names: Vec<String> = (0..deg).map(|i| format!("c__{}", i)).collect();
        let mut terms: Vec<Expr> = names
            .iter()
            .enumerate()
            .map(|(i, nm)| mul2(Expr::sym(nm), pow(xs.clone(), Expr::int(i as i128))))
            .collect();
        terms.push(pow(xs.clone(), Expr::int(deg as i128)));
        let cand = add(terms);
        let l = lop(&cand);
        let (nn, _) = num_den(&together(&l));
        let Some(cs) = cas::poly_coeffs(&expand(&nn), x) else {
            break;
        };
        let Ok(vals) = cas::solve_linear(&cs, &names) else {
            continue;
        };
        let mut sol = cand;
        for (nm, v) in names.iter().zip(&vals) {
            sol = subst(&sol, nm, v);
        }
        for nm in &names {
            sol = subst(&sol, nm, &Expr::zero());
        }
        let sol = simplify(&sol);
        if vanishes(&lop(&sol)) {
            found.push(sol);
            break;
        }
    }
    {
        // e^(k x)
        let k = Expr::sym("k__");
        let cand = exp(mul2(k.clone(), xs.clone()));
        let l = simplify(&div(lop(&cand), cand.clone()));
        let at = simplify(&subst(&l, x, &rat(17, 10)));
        if let Ok(roots) = cas::solve(&simplify(&num_den(&together(&at)).0), "k__") {
            for root in roots {
                if cas::is_zero(&root) || !isconst(&root) {
                    continue;
                }
                let s = simplify(&subst(&cand, "k__", &root));
                if vanishes(&lop(&s)) {
                    found.push(s);
                    break;
                }
            }
        }
    }
    if found.len() >= 2 {
        let (y1, y2) = (found[0].clone(), found[1].clone());
        let w = simplify(&sub(
            mul2(y1.clone(), deriv(&y2, x)),
            mul2(deriv(&y1, x), y2.clone()),
        ));
        if !vanishes(&w) {
            return Some((
                vec![y1, y2],
                "Two solutions found by trying polynomials and exponentials.".into(),
            ));
        }
    }
    let y1 = found.into_iter().next()?;
    // y2 = y1 * integral of e^(-integral p) / y1^2
    let ip = cas::antiderivative(&p, x)?;
    let integrand = simplify(&div(exp(neg(ip)), pow(y1.clone(), Expr::int(2))));
    let i = cas::antiderivative(&integrand, x)?;
    let y2 = crate::ode2::prefer_expanded(&simplify(&mul2(y1.clone(), i)));
    Some((
        vec![y1.clone(), y2],
        format!(
            "One solution is y1 = {}; reduction of order, y = y1 v, gives the second as y1 times the integral of e^(-∫p)/y1^2.",
            show(&y1)
        ),
    ))
}

/// a2 y'' + a1 y' + a0 y is exact when a2'' - a1' + a0 = 0: it is (a2 y' + (a1 - a2') y)',
/// so a2 y' + (a1 - a2') y = C, a first-order linear equation
fn exact2(a: &[Expr], x: &str) -> Option<(Vec<Expr>, String)> {
    let (a0, a1, a2) = (&a[0], &a[1], &a[2]);
    if !vanishes(&add2(
        sub(deriv(&deriv(a2, x), x), deriv(a1, x)),
        a0.clone(),
    )) {
        return None;
    }
    let pp = simplify(&div(sub(a1.clone(), deriv(a2, x)), a2.clone()));
    let mu = simplify(&exp(cas::antiderivative(&pp, x)?));
    let y1 = simplify(&div(Expr::one(), mu.clone()));
    let y2 = simplify(&div(
        cas::antiderivative(&simplify(&div(mu.clone(), a2.clone())), x)?,
        mu,
    ));
    Some((
        vec![y1, y2],
        "Exact equation: a2'' - a1' + a0 = 0, so it is the derivative of a2 y' + (a1 - a2') y, which equals a constant.".into(),
    ))
}

/// y'' + c e^(k x) y = 0: with z = 2 sqrt(c) e^(k x/2)/k it is Bessel's equation of order 0
fn exp_bessel(p: &Expr, q: &Expr, x: &str) -> Option<(Vec<Expr>, String)> {
    if !cas::is_zero(p) {
        return None;
    }
    let lq = simplify(&deriv(&simplify(&div(deriv(q, x), q.clone())), x));
    if !cas::is_zero(&lq) {
        return None;
    }
    let k = simplify(&div(deriv(q, x), q.clone()));
    if cas::is_zero(&k) || !free(&k, x) {
        return None;
    }
    let c = simplify(&subst(q, x, &Expr::zero()));
    if !numeric_pos(&c) {
        return None;
    }
    let z = simplify(&div(
        mul(vec![
            Expr::int(2),
            pow(c, rat(1, 2)),
            exp(div(mul2(k.clone(), Expr::sym(x)), Expr::int(2))),
        ]),
        k,
    ));
    Some((
        vec![
            Expr::Apply("besselj".into(), vec![Expr::zero(), z.clone()]),
            Expr::Apply("bessely".into(), vec![Expr::zero(), z]),
        ],
        "y'' + c e^(k x) y = 0: the variable z = 2 sqrt(c) e^(k x/2)/k turns it into Bessel's equation of order 0.".into(),
    ))
}

/// y'' + p y' + q y = 0 with q = c x^r: the new variable t with t' = sqrt(|c|) x^(r/2) gives
/// y_tt + A y_t +- y = 0 with A = (t'' + p t')/t'^2. When A is a number the equation has
/// constant coefficients in t.
fn new_variable(p: &Expr, q: &Expr, x: &str) -> Option<(Vec<Expr>, String)> {
    if cas::is_zero(q) {
        return None;
    }
    let xs = Expr::sym(x);
    let r = simplify(&div(mul2(xs.clone(), deriv(q, x)), q.clone()));
    r.num()?;
    if crate::numeric::value(&r) == -2.0 {
        return None;
    }
    let c = simplify(&div(q.clone(), pow(xs.clone(), r.clone())));
    let cv = crate::numeric::value(&c);
    if c.contains_sym(x) || !c.symbols().is_empty() || !cv.is_finite() || cv == 0.0 {
        return None;
    }
    let s = if cv > 0.0 { 1 } else { -1 };
    let k = simplify(&pow(mul2(Expr::int(s), c), rat(1, 2)));
    let half = simplify(&div(r, Expr::int(2)));
    let tp = mul2(k.clone(), pow(xs.clone(), half.clone()));
    let a = simplify(&div(
        add2(deriv(&tp, x), mul2(p.clone(), tp.clone())),
        pow(tp.clone(), Expr::int(2)),
    ));
    let av = crate::numeric::value(&a);
    if !a.symbols().is_empty() || !av.is_finite() {
        return None;
    }
    let h1 = add2(half, Expr::one());
    let t = simplify(&div(mul2(k, pow(xs, h1.clone())), h1));
    // Y'' + a Y' + s Y = 0
    let disc = simplify(&sub(pow(a.clone(), Expr::int(2)), Expr::int(4 * s)));
    let dv = crate::numeric::value(&disc);
    let decay = exp(mul2(div(neg(a.clone()), Expr::int(2)), t.clone()));
    let ys = if dv < 0.0 {
        let w = mul2(div(pow(neg(disc), rat(1, 2)), Expr::int(2)), t.clone());
        vec![
            mul2(decay.clone(), func(crate::expr::Func::Cos, w.clone())),
            mul2(decay, func(crate::expr::Func::Sin, w)),
        ]
    } else if dv == 0.0 {
        vec![decay.clone(), mul2(t.clone(), decay)]
    } else {
        let rt = pow(disc, rat(1, 2));
        let l = |sg: i128| {
            div(
                add2(neg(a.clone()), mul2(Expr::int(sg), rt.clone())),
                Expr::int(2),
            )
        };
        vec![exp(mul2(l(1), t.clone())), exp(mul2(l(-1), t.clone()))]
    };
    let ys: Vec<Expr> = ys.iter().map(simplify).collect();
    Some((
        ys,
        format!(
            "New variable t = {}: then y'' + p y' + q y = 0 becomes an equation with constant coefficients in t.",
            show(&t)
        ),
    ))
}

/// y = v u with v = e^(-1/2 ∫p) removes y': u'' + I u = 0 with I = q - p'/2 - p^2/4.
/// Used when I is a constant or c/x^2.
fn normal_form(p: &Expr, q: &Expr, x: &str) -> Option<(Vec<Expr>, String)> {
    if cas::is_zero(p) {
        return None;
    }
    let inv = simplify(&sub(
        sub(q.clone(), div(deriv(p, x), Expr::int(2))),
        div(pow(p.clone(), Expr::int(2)), Expr::int(4)),
    ));
    let xs = Expr::sym(x);
    let us: Vec<Expr> = if free(&inv, x) {
        if cas::is_zero(&inv) {
            vec![Expr::one(), xs.clone()]
        } else if numeric_pos(&inv) {
            let w = mul2(pow(inv.clone(), rat(1, 2)), xs.clone());
            vec![
                func(crate::expr::Func::Cos, w.clone()),
                func(crate::expr::Func::Sin, w),
            ]
        } else if numeric_pos(&neg(inv.clone())) {
            let w = mul2(pow(neg(inv.clone()), rat(1, 2)), xs.clone());
            vec![exp(w.clone()), exp(neg(w))]
        } else {
            return None;
        }
    } else {
        // c/x^2: u = x^r with r^2 - r + c = 0, real and distinct
        let c = simplify(&mul2(inv.clone(), pow(xs.clone(), Expr::int(2))));
        if !free(&c, x) {
            return None;
        }
        let d = simplify(&sub(Expr::one(), mul2(Expr::int(4), c)));
        if !numeric_pos(&d) {
            return None;
        }
        let sd = pow(d, rat(1, 2));
        vec![
            pow(
                xs.clone(),
                simplify(&div(add2(Expr::one(), sd.clone()), Expr::int(2))),
            ),
            pow(
                xs.clone(),
                simplify(&div(sub(Expr::one(), sd), Expr::int(2))),
            ),
        ]
    };
    let v = simplify(&exp(neg(div(cas::antiderivative(p, x)?, Expr::int(2)))));
    let basis: Vec<Expr> = us
        .into_iter()
        .map(|u| simplify(&mul2(v.clone(), u)))
        .collect();
    Some((
        basis,
        format!(
            "With y = {} u the y' term drops out: u'' + ({}) u = 0.",
            show(&v),
            show(&inv)
        ),
    ))
}

/// a particular solution of a_n y^(n) + ... = g from a basis of n solutions
/// (variation of parameters: the u_i' solve the Wronskian system)
pub fn variation_n(basis: &[Expr], an: &Expr, g: &Expr, x: &str) -> Option<Expr> {
    let n = basis.len();
    let names: Vec<String> = (0..n).map(|i| format!("w__{}", i)).collect();
    let mut eqs = vec![];
    let mut ders: Vec<Expr> = basis.to_vec();
    for k in 0..n {
        let lhs = add(ders
            .iter()
            .zip(&names)
            .map(|(d, nm)| mul2(d.clone(), Expr::sym(nm)))
            .collect());
        let rhs = if k == n - 1 {
            simplify(&div(g.clone(), an.clone()))
        } else {
            Expr::zero()
        };
        eqs.push(sub(lhs, rhs));
        ders = ders.iter().map(|d| simplify(&deriv(d, x))).collect();
    }
    let vals = cas::solve_linear(&eqs, &names).ok()?;
    let mut out = vec![];
    for (b, w) in basis.iter().zip(vals) {
        let u = cas::antiderivative(&simplify(&w), x)?;
        out.push(mul2(u, b.clone()));
    }
    Some(simplify(&add(out)))
}

fn numeric_pos(e: &Expr) -> bool {
    let v = crate::numeric::value(e);
    v.is_finite() && v > 0.0
}

/// a particular solution of a2 y'' + a1 y' + a0 y = g by variation of parameters
pub fn variation(y1: &Expr, y2: &Expr, a2: &Expr, g: &Expr, x: &str) -> Option<Expr> {
    let w = simplify(&sub(
        mul2(y1.clone(), deriv(y2, x)),
        mul2(deriv(y1, x), y2.clone()),
    ));
    if cas::is_zero(&w) {
        return None;
    }
    let f = simplify(&div(g.clone(), a2.clone()));
    let u1 = cas::antiderivative(
        &simplify(&div(neg(mul2(y2.clone(), f.clone())), w.clone())),
        x,
    )?;
    let u2 = cas::antiderivative(&simplify(&div(mul2(y1.clone(), f), w)), x)?;
    Some(simplify(&add2(mul2(u1, y1.clone()), mul2(u2, y2.clone()))))
}

/// y'' = R(y, y') with no x: p = y' as a function of y, p dp/dy = R(y, p)
pub fn autonomous2(rr: &Expr, y: &str, y1: &str, x: &str) -> Option<(Expr, String)> {
    if !free(rr, x) {
        return None;
    }
    let p = "p__";
    let yv = "w__";
    // dp/dw = R(w, p)/p
    let r = simplify(&div(
        subst(&subst(rr, y1, &Expr::sym(p)), y, &Expr::sym(yv)),
        Expr::sym(p),
    ));
    let (ps, _) = solve_first(&r, p, yv)?;
    let Separable::Explicit(pw) = ps else {
        return None;
    };
    // rename C1 so the second integration can use C1 again
    let pw = subst(&pw, "C1", &Expr::sym("K__"));
    let r2 = subst(&pw, yv, &Expr::sym(y));
    let (s, _) = solve_first(&r2, y, x)?;
    let Separable::Explicit(s) = s else {
        return None;
    };
    let s = subst(&subst(&s, "C1", &Expr::sym("C2")), "K__", &c1());
    Some((simplify(&s), "No x in the equation: p = y' as a function of y turns y'' into p dp/dy, a first-order equation; then y' = p(y) is separable.".into()))
}

/// fix C1 from y(x0) = y0
pub fn fix_c1(s: Separable, y: &str, x: &str, x0: &Expr, y0: &Expr) -> Result<Separable, String> {
    match s {
        Separable::Explicit(e) => {
            let at = simplify(&sub(subst(&e, x, x0), y0.clone()));
            let (n, _) = num_den(&together(&at));
            for c in cas::solve(&simplify(&n), "C1")? {
                let cand = simplify(&subst(&e, "C1", &c));
                if vanishes(&sub(subst(&cand, x, x0), y0.clone())) {
                    return Ok(Separable::Explicit(cand));
                }
            }
            Err("dsolve: no value of the constant meets the start value".into())
        }
        Separable::Implicit(l, r) => {
            let at = sub(
                subst(&subst(&l, x, x0), y, y0),
                subst(&subst(&r, x, x0), y, y0),
            );
            let c = cas::solve(&simplify(&at), "C1")?
                .into_iter()
                .next()
                .ok_or("dsolve: no value of the constant meets the start value")?;
            let r = simplify(&subst(&r, "C1", &c));
            Ok(match ode2::invert(&l, &r, y) {
                Some(e) => Separable::Explicit(e),
                None => Separable::Implicit(l, r),
            })
        }
    }
}
