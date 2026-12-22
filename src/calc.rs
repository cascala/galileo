//! Calculus and algebraic manipulation: deriv, expand, factor, simplify,
//! substitution and numeric evaluation.

use crate::build::*;
use crate::expr::{Const, Expr, Func};
use crate::num::Number;
use Expr::*;

/// d e / d x
pub fn deriv(e: &Expr, x: &str) -> Expr {
    if !e.contains_sym(x) {
        return match e {
            Matrix(rows) => Matrix(
                rows.iter()
                    .map(|r| r.iter().map(|_| Expr::zero()).collect())
                    .collect(),
            ),
            _ => Expr::zero(),
        };
    }
    match e {
        Sym(_) => Expr::one(), // contains x, so it is x
        Add(terms) => add(terms.iter().map(|t| deriv(t, x)).collect()),
        Mul(f) => add((0..f.len())
            .map(|i| {
                let mut g = f.clone();
                g[i] = deriv(&f[i], x);
                mul(g)
            })
            .collect()),
        Pow(b, p) => {
            if !p.contains_sym(x) {
                // p * b^(p-1) * b'
                mul(vec![
                    (**p).clone(),
                    pow((**b).clone(), sub((**p).clone(), Expr::one())),
                    deriv(b, x),
                ])
            } else {
                // b^p * (p' log b + p b'/b)
                mul(vec![
                    e.clone(),
                    add(vec![
                        mul(vec![deriv(p, x), func(Func::Log, (**b).clone())]),
                        mul(vec![
                            (**p).clone(),
                            deriv(b, x),
                            pow((**b).clone(), Expr::int(-1)),
                        ]),
                    ]),
                ])
            }
        }
        Func(f, a) => {
            let a = (**a).clone();
            let da = deriv(&a, x);
            let outer = match f {
                Func::Sin => func(Func::Cos, a),
                Func::Cos => neg(func(Func::Sin, a)),
                Func::Tan => pow(func(Func::Cos, a), Expr::int(-2)),
                Func::Asin => pow(sub(Expr::one(), pow(a, Expr::int(2))), rat(-1, 2)),
                Func::Acos => neg(pow(sub(Expr::one(), pow(a, Expr::int(2))), rat(-1, 2))),
                Func::Atan => pow(add2(Expr::one(), pow(a, Expr::int(2))), Expr::int(-1)),
                Func::Log => pow(a, Expr::int(-1)),
                Func::Abs => div(a.clone(), func(Func::Abs, a)),
                Func::Sinh => func(Func::Cosh, a),
                Func::Cosh => func(Func::Sinh, a),
                Func::Tanh => pow(func(Func::Cosh, a), Expr::int(-2)),
                Func::Asinh => pow(add2(pow(a, Expr::int(2)), Expr::one()), rat(-1, 2)),
                Func::Acosh => pow(sub(pow(a, Expr::int(2)), Expr::one()), rat(-1, 2)),
                Func::Atanh => pow(sub(Expr::one(), pow(a, Expr::int(2))), Expr::int(-1)),
            };
            mul(vec![outer, da])
        }
        Apply(f, args) if f == "atan2" && args.len() == 2 => {
            // d atan2(y, x) = (x dy - y dx) / (x^2 + y^2)
            let (y, xx) = (&args[0], &args[1]);
            div(
                sub(mul2(xx.clone(), deriv(y, x)), mul2(y.clone(), deriv(xx, x))),
                add2(pow(xx.clone(), Expr::int(2)), pow(y.clone(), Expr::int(2))),
            )
        }
        // a piecewise function, branch by branch (where the condition switches, the
        // derivative is that of the branch taken there)
        Apply(f, args) if f == "if" && args.len() == 3 => Apply(
            f.clone(),
            vec![args[0].clone(), deriv(&args[1], x), deriv(&args[2], x)],
        ),
        Apply(f, args)
            if crate::special::is_special(f, args.len())
                && crate::special::deriv(f, args, x).is_some() =>
        {
            crate::special::deriv(f, args, x).unwrap()
        }
        // a sum over the roots of a polynomial, term by term
        Apply(f, args)
            if f == "rootsum"
                && args.len() == 3
                && args[1] != Expr::sym(x)
                && !args[0].contains_sym(x) =>
        {
            let g = deriv(&args[2], x);
            match &args[1] {
                Sym(t) => crate::rootsys::pole_sum(&args[0], t, &g)
                    .unwrap_or_else(|| Apply(f.clone(), vec![args[0].clone(), args[1].clone(), g])),
                _ => Apply(f.clone(), vec![args[0].clone(), args[1].clone(), g]),
            }
        }
        // a series, term by term
        Apply(f, args)
            if f == "sum"
                && args.len() == 4
                && args[1] != Expr::sym(x)
                && !args[2].contains_sym(x)
                && !args[3].contains_sym(x) =>
        {
            Apply(
                f.clone(),
                vec![
                    deriv(&args[0], x),
                    args[1].clone(),
                    args[2].clone(),
                    args[3].clone(),
                ],
            )
        }
        Apply(f, args) if args.len() == 1 => {
            // chain rule with a new function f'
            mul2(Apply(format!("{}'", f), args.clone()), deriv(&args[0], x))
        }
        Apply(f, args) => {
            // partial derivatives: f_{,k} written as f_k with k the argument position (1-based)
            add(args
                .iter()
                .enumerate()
                .filter(|(_, a)| a.contains_sym(x))
                .map(|(k, a)| mul2(Apply(partial_name(f, k), args.clone()), deriv(a, x)))
                .collect())
        }
        Matrix(rows) => Matrix(
            rows.iter()
                .map(|r| r.iter().map(|v| deriv(v, x)).collect())
                .collect(),
        ),
        _ => Expr::zero(),
    }
}

/// name of the derivative of f with respect to its k-th argument: f_1, f_12, ...
fn partial_name(f: &str, k: usize) -> String {
    let (base, idx) = match f.rsplit_once(',') {
        Some((b, i)) => (b.to_string(), i.to_string()),
        None => (f.to_string(), String::new()),
    };
    // mixed partial derivatives do not depend on the order: keep the positions sorted,
    // so that d(d(f, x), y) and d(d(f, y), x) are one and the same
    let mut ks: Vec<char> = format!("{}{}", idx, k + 1).chars().collect();
    if k < 9 {
        ks.sort();
    }
    format!("{},{}", base, ks.into_iter().collect::<String>())
}

/// Multiply out products and positive integer powers of sums
pub fn expand(e: &Expr) -> Expr {
    match e {
        Add(t) => add(t.iter().map(expand).collect()),
        Mul(f) => {
            let mut terms = vec![Expr::one()];
            for factor in f {
                let fx = expand(factor);
                let parts = match fx {
                    Add(t) => t,
                    other => vec![other],
                };
                // collect like terms after each factor, so that a product of many
                // sums grows with the size of the result, not with the product of
                // the sizes of its factors
                let product: Vec<Expr> = terms
                    .iter()
                    .flat_map(|a| parts.iter().map(move |b| mul2(a.clone(), b.clone())))
                    .collect();
                terms = if parts.len() > 1 && terms.len() > 1 {
                    match add(product) {
                        Add(t) => t,
                        other => vec![other],
                    }
                } else {
                    product
                };
            }
            add(terms)
        }
        Pow(b, p) => {
            let bx = expand(b);
            match (
                p.num()
                    .filter(|n| n.is_integer())
                    .map(|n| n.to_f64() as i128),
                &bx,
            ) {
                (Some(n), Add(_)) if n > 1 && n <= 64 => {
                    let mut acc = bx.clone();
                    for _ in 1..n {
                        acc = distribute(&acc, &bx);
                    }
                    acc
                }
                _ => pow(bx, expand(p)),
            }
        }
        Func(f, a) => func(*f, expand(a)),
        Matrix(_) => e.map_children(&mut |x| expand(x)),
        _ => e.clone(),
    }
}

/// Multiply two expanded expressions term by term
fn distribute(a: &Expr, b: &Expr) -> Expr {
    let terms = |e: &Expr| match e {
        Add(t) => t.clone(),
        other => vec![other.clone()],
    };
    let (ta, tb) = (terms(a), terms(b));
    add(ta
        .iter()
        .flat_map(|x| tb.iter().map(move |y| expand(&mul2(x.clone(), y.clone()))))
        .collect())
}

/// Replace a symbol by a value
pub fn subst(e: &Expr, name: &str, val: &Expr) -> Expr {
    match e {
        Sym(s) if s == name => val.clone(),
        _ => e.map_children(&mut |c| subst(c, name, val)),
    }
}

/// Replace every occurrence of the subexpression `target` (such as d(y, t)) by val
pub fn subst_expr(e: &Expr, target: &Expr, val: &Expr) -> Expr {
    if e == target {
        return val.clone();
    }
    e.map_children(&mut |c| subst_expr(c, target, val))
}

/// Numeric evaluation: exact numbers and constants become floats
pub fn evalf(e: &Expr) -> Expr {
    evalf_with(e, false)
}

fn evalf_with(e: &Expr, keep_ints: bool) -> Expr {
    let evalf = |c: &Expr| evalf_with(c, keep_ints);
    match e {
        Num(n) if keep_ints && n.is_exact() && n.is_integer() => e.clone(),
        Num(n) => Expr::float(n.to_f64()),
        Const(Const::Pi) => Expr::float(std::f64::consts::PI),
        Const(Const::E) => Expr::float(std::f64::consts::E),
        Const(Const::EulerGamma) => Expr::float(crate::expr::EULER_GAMMA),
        Const(Const::Catalan) => Expr::float(crate::expr::CATALAN),
        Pow(b, p) if **b == Const(Const::E) => {
            let pe = evalf(p);
            match pe {
                Num(n) => Expr::float(n.to_f64().exp()),
                other => exp(other),
            }
        }
        Apply(f, args) if f == "rootsum" && args.len() == 3 => {
            // a sum over roots with no letters left: its value
            let free = e.symbols().into_iter().any(|s| Sym(s.clone()) != args[1]);
            match crate::cnum::ceval(e, &[]).filter(|c| !free && c.is_finite()) {
                Some(c) if c.im.abs() <= 1e-12 * (1.0 + c.re.abs()) => Expr::float(c.re),
                Some(c) => add2(Expr::float(c.re), mul2(Expr::float(c.im), Const(Const::I))),
                None => e.clone(),
            }
        }
        Apply(f, _) => {
            // atan2 and special functions of numbers give a float
            let a = e.map_children(&mut |c| evalf(c));
            if let Apply(_, args) = &a {
                if (f == "atan2" || crate::special::is_special(f, args.len()))
                    && args.iter().all(|x| matches!(x, Num(_)))
                {
                    let v = crate::numeric::value(&a);
                    if v.is_finite() {
                        return Expr::float(v);
                    }
                }
            }
            a
        }
        _ => e.map_children(&mut |c| evalf(c)),
    }
}

// ---------- rational functions ----------

/// Split into (numerator, denominator); the denominator collects factors
/// with negative numeric exponents and the coefficient's denominator.
pub fn num_den(e: &Expr) -> (Expr, Expr) {
    let factors = match e {
        Mul(f) => f.clone(),
        other => vec![other.clone()],
    };
    let mut n = vec![];
    let mut d = vec![];
    for f in factors {
        match &f {
            Num(Number::Rat(a, b)) => {
                n.push(Expr::int(*a));
                d.push(Expr::int(*b));
            }
            Pow(b, p) if p.num().is_some_and(|x| x.is_negative()) => {
                d.push(pow((**b).clone(), neg((**p).clone())))
            }
            _ => n.push(f),
        }
    }
    (mul(n), mul(d))
}

/// Factors of a product as (base, numeric exponent) pairs plus coefficient
fn monomial_parts(e: &Expr) -> (Number, Vec<(Expr, Number)>) {
    let (c, rest) = e.coeff_and_rest();
    let fs = match rest {
        Mul(f) => f,
        Num(_) => vec![],
        other => vec![other],
    };
    let mut parts = vec![];
    for f in fs {
        let (b, p) = f.base_exp();
        match p {
            Num(n) => parts.push((b, n)),
            other => parts.push((pow(b, other), Number::one())),
        }
    }
    (c, parts)
}

fn igcd(a: i128, b: i128) -> i128 {
    let (mut a, mut b) = (a.abs(), b.abs());
    while b != 0 {
        let t = a % b;
        a = b;
        b = t;
    }
    a
}

/// Greatest common monomial of a list of terms: gcd of coefficients times
/// the common bases with their smallest positive exponent.
fn content(terms: &[Expr]) -> Expr {
    let mut g: Option<i128> = Some(0);
    let mut common: Option<Vec<(Expr, Number)>> = None;
    for t in terms {
        let (c, parts) = monomial_parts(t);
        g = match (g, c.as_int()) {
            (Some(a), Some(b)) => Some(igcd(a, b)),
            _ => None,
        };
        let parts: Vec<(Expr, Number)> = parts
            .into_iter()
            .filter(|(_, p)| p.is_integer() && !p.is_negative())
            .collect();
        common = Some(match common {
            None => parts,
            Some(cs) => cs
                .into_iter()
                .filter_map(|(b, p)| {
                    parts.iter().find(|(b2, _)| *b2 == b).map(|(_, p2)| {
                        (
                            b,
                            if p.cmp_value(p2).is_le() {
                                p
                            } else {
                                p2.clone()
                            },
                        )
                    })
                })
                .collect(),
        });
    }
    let mut f = vec![];
    if let Some(g) = g {
        if g > 1 {
            f.push(Expr::int(g));
        }
    }
    // pull out a minus sign when every term is negative
    if terms.iter().all(|t| t.is_negative_term()) {
        f.push(Expr::int(-1));
    }
    for (b, p) in common.unwrap_or_default() {
        f.push(pow(b, Num(p)));
    }
    mul(f)
}

/// Put a sum over a common denominator and cancel common factors
/// together, also inside the factors of a product: -(1 - 2*r/(r^2 + 1)) as
/// -(r^2 - 2*r + 1)/(r^2 + 1), so its numerator and denominator can be read off
pub fn together_factors(e: &Expr) -> Expr {
    match e {
        Mul(fs) if fs.iter().any(|f| matches!(f, Add(_))) => mul(fs
            .iter()
            .map(|f| {
                if matches!(f, Add(_)) {
                    together(f)
                } else {
                    f.clone()
                }
            })
            .collect()),
        _ => together(e),
    }
}

pub fn together(e: &Expr) -> Expr {
    let terms = match e {
        Add(t) => t.clone(),
        other => vec![other.clone()],
    };
    // common denominator: each base with its largest exponent
    let mut dparts: Vec<(Expr, Number)> = vec![];
    let mut dcoef: i128 = 1;
    for t in &terms {
        let (_, d) = num_den(t);
        let (c, parts) = monomial_parts(&d);
        if let Some(c) = c.as_int() {
            dcoef = dcoef / igcd(dcoef, c) * c;
        }
        for (b, p) in parts {
            match dparts.iter_mut().find(|(b2, _)| *b2 == b) {
                Some(x) => {
                    if p.cmp_value(&x.1).is_gt() {
                        x.1 = p
                    }
                }
                None => dparts.push((b, p)),
            }
        }
    }
    let mut dfactors: Vec<Expr> = dparts
        .iter()
        .map(|(b, p)| pow(b.clone(), Num(p.clone())))
        .collect();
    dfactors.push(Expr::int(dcoef));
    let den = mul(dfactors);
    if den.is_one() {
        return e.clone();
    }
    let numer = expand(&add(terms
        .iter()
        .map(|t| mul2(t.clone(), den.clone()))
        .collect()));
    cancel(&numer, &den)
}

fn cancel(numer: &Expr, den: &Expr) -> Expr {
    if numer.is_zero() {
        return Expr::zero();
    }
    if expand(numer) == expand(den) {
        return Expr::one();
    }
    let nterms = match numer {
        Add(t) => t.clone(),
        other => vec![other.clone()],
    };
    let c = content(&nterms);
    // the part of the content that also divides the denominator
    let (dc, dparts) = monomial_parts(den);
    let (cc, cparts) = monomial_parts(&c);
    let mut cancel_f = vec![];
    if let (Some(a), Some(b)) = (dc.as_int(), cc.as_int()) {
        let g = igcd(a, b);
        if g > 1 {
            cancel_f.push(Expr::int(g));
        }
    }
    for (b, p) in &cparts {
        if let Some((_, q)) = dparts.iter().find(|(b2, _)| b2 == b) {
            let m = if p.cmp_value(q).is_le() {
                p.clone()
            } else {
                q.clone()
            };
            cancel_f.push(pow(b.clone(), Num(m)));
        }
    }
    let g = mul(cancel_f);
    let n2 = expand(&div(numer.clone(), g.clone()));
    let d2 = div(den.clone(), g);
    div(n2, d2)
}

/// Pull common factors out of sums
pub fn factor(e: &Expr) -> Expr {
    match e {
        Add(t) => {
            let t: Vec<Expr> = t.iter().map(factor).collect();
            let c = content(&t);
            if c.is_one() {
                return add(t);
            }
            let inner = add(t.iter().map(|x| div(x.clone(), c.clone())).collect());
            mul(vec![c, inner])
        }
        Mul(_) | Pow(..) | Func(..) | Matrix(_) => e.map_children(&mut |x| factor(x)),
        _ => e.clone(),
    }
}

/// sinh(a)^n (n >= 2) as sinh(a)^(n-2) * (cosh(a)^2 - 1), everywhere in e
pub fn sinh_squares_to_cosh(e: &Expr) -> Expr {
    if let Pow(b, p) = e {
        if let (Func(Func::Sinh, a), Some(n)) = (
            &**b,
            p.num()
                .filter(|n| n.is_integer())
                .map(|n| n.to_f64() as i128),
        ) {
            if n >= 2 {
                let a2 = sinh_squares_to_cosh(a);
                return mul(vec![
                    pow(func(Func::Sinh, a2.clone()), Expr::int(n - 2)),
                    sub(pow(func(Func::Cosh, a2), Expr::int(2)), Expr::one()),
                ]);
            }
        }
    }
    e.map_children(&mut |c| sinh_squares_to_cosh(c))
}

/// Rewrite sin(a)^n (n >= 2) as sin(a)^(n-2) * (1 - cos(a)^2), or the
/// reverse when `sin_to_cos` is false.
fn pythagoras(e: &Expr, sin_to_cos: bool) -> Expr {
    let (from, to) = if sin_to_cos {
        (Func::Sin, Func::Cos)
    } else {
        (Func::Cos, Func::Sin)
    };
    if let Pow(b, p) = e {
        if let (Func(f, a), Some(n)) = (
            &**b,
            p.num()
                .filter(|n| n.is_integer())
                .map(|n| n.to_f64() as i128),
        ) {
            if *f == from && n >= 2 {
                let a2 = pythagoras(a, sin_to_cos);
                return mul(vec![
                    pow(func(from, a2.clone()), Expr::int(n - 2)),
                    sub(Expr::one(), pow(func(to, a2), Expr::int(2))),
                ]);
            }
            // the hyperbolic twin, cosh^2 - sinh^2 = 1
            let (hfrom, hto, sign) = if sin_to_cos {
                (Func::Sinh, Func::Cosh, -1)
            } else {
                (Func::Cosh, Func::Sinh, 1)
            };
            if *f == hfrom && n >= 2 {
                let a2 = pythagoras(a, sin_to_cos);
                return mul(vec![
                    pow(func(hfrom, a2.clone()), Expr::int(n - 2)),
                    add(vec![Expr::int(sign), pow(func(hto, a2), Expr::int(2))]),
                ]);
            }
        }
    }
    e.map_children(&mut |c| pythagoras(c, sin_to_cos))
}

/// Find a simpler equivalent form: combine fractions, cancel common factors
/// and apply sin^2 + cos^2 = 1, keeping whichever form is smallest.
/// The `simplify` command: every expression to one target form (see
/// ratfun::normal_form), entry by entry for matrices; expressions that are not
/// rational functions of kernels fall back to the smallest of several forms.
/// Numbers keep the look of the input: when a decimal took part, results with
/// a finite decimal form print as decimals.
pub fn simplify_target(e: &Expr) -> Expr {
    repeated(e, simplify_target_once)
}

fn simplify_target_once(e: &Expr) -> Expr {
    // sin, cos, tan of u + k pi/2: cos(pi/2 - x) = sin(x), sin(x + pi) = -sin(x)
    let e = &crate::cas_cmd::reduce_pi_shift(e);
    // tan(x) beside sin(x) or cos(x): also try it as sin(x)/cos(x), and keep the shorter result
    let r = match tan_with_sin_cos(e) {
        Some(t) => {
            let (a, b) = (
                simplify_target_as_written(e),
                simplify_target_as_written(&t),
            );
            if cost(&b) < cost(&a) { b } else { a }
        }
        None => simplify_target_as_written(e),
    };
    quotients_to_tan(&r)
}

/// sin(x)^k/cos(x)^k as tan(x)^k and sinh(x)^k/cosh(x)^k as tanh(x)^k, inside products
pub fn quotients_to_tan(e: &Expr) -> Expr {
    use crate::expr::Func as F;
    let e = e.map_children(&mut |c| quotients_to_tan(c));
    let Mul(v) = &e else { return e };
    // (function, argument, power) of each factor
    let part = |x: &Expr| -> Option<(F, Expr, Number)> {
        match x {
            Func(f, a) => Some((*f, (**a).clone(), Number::one())),
            Pow(b, k) => match (&**b, k.num()) {
                (Func(f, a), Some(k)) if k.is_exact() => Some((*f, (**a).clone(), k.clone())),
                _ => None,
            },
            _ => None,
        }
    };
    let parts: Vec<Option<(F, Expr, Number)>> = v.iter().map(part).collect();
    let mut used = vec![false; v.len()];
    let mut out = vec![];
    for i in 0..v.len() {
        let Some((f, a, k)) = &parts[i] else { continue };
        let (den, t) = match f {
            F::Sin => (F::Cos, F::Tan),
            F::Sinh => (F::Cosh, F::Tanh),
            _ => continue,
        };
        let partner = (0..v.len()).find(|&j| {
            !used[j]
                && matches!(&parts[j], Some((g, b, m)) if *g == den && b == a && m.add(k).is_zero())
        });
        if let Some(j) = partner {
            used[i] = true;
            used[j] = true;
            out.push(crate::build::pow(
                crate::build::func(t, a.clone()),
                Num(k.clone()),
            ));
        }
    }
    if out.is_empty() {
        return e;
    }
    out.extend(
        v.iter()
            .zip(&used)
            .filter(|(_, u)| !**u)
            .map(|(x, _)| x.clone()),
    );
    crate::build::mul(out)
}

fn simplify_target_as_written(e: &Expr) -> Expr {
    match e {
        Matrix(_) => return e.map_children(&mut |x| simplify_target(x)),
        Num(_) | Sym(_) | Const(_) | Bool(_) | Str(_) | Obj(_) => return e.clone(),
        _ => {}
    }
    if crate::units::has_units(e) {
        return simplify(e);
    }
    let e = &no_root_denominators(&cancel_ratios(&inner_parts(e)));
    let steps = crate::steps::has_steps(e, None);
    let sifted;
    let e = if steps {
        sifted = crate::steps::sift(e);
        &sifted
    } else {
        e
    };
    let mut r = crate::ratfun::normal_form(e).unwrap_or_else(|| simplify(e));
    // 2^(k+1) beside 2*2^k: splitting the shift lets like powers meet, which is
    // what makes a telescoping sum collapse. Kept only when it is shorter.
    if let Some(sp) = split_num_shifts(e) {
        let r2 = crate::ratfun::normal_form(&sp).unwrap_or_else(|| simplify(&sp));
        if cost(&r2) < cost(&r) {
            r = r2;
        }
    }
    let r = if steps {
        crate::steps::macaulay(&crate::steps::sift(&r))
    } else {
        r
    };
    if has_decimal(e) { decimals(&r) } else { r }
}

/// the simplified form of a part when it is no bigger (sin(t)^2 + cos(t)^2 is 1,
/// but (u^2 - 1)*(v^2 - 1) stays a product rather than four expanded terms)
fn smaller(a: &Expr) -> Expr {
    if matches!(a, Num(_) | Const(_) | Sym(_)) {
        return a.clone();
    }
    let s = simplify_target(a);
    // only when it gets smaller without bringing in a fraction (tan(s)^2 + 1 stays,
    // rather than becoming 1/cos(s)^2)
    let fraction = |e: &Expr| {
        let mut any = false;
        fn walk(e: &Expr, any: &mut bool) {
            if let Pow(_, p) = e {
                if p.num().is_some_and(|n| n.is_negative()) {
                    *any = true;
                }
            }
            if let Num(n) = e {
                if n.is_exact() && !n.is_integer() {
                    *any = true;
                }
            }
            e.map_children(&mut |c| {
                walk(c, any);
                c.clone()
            });
        }
        walk(e, &mut any);
        any
    };
    if cost(&s) <= cost(a) && (!fraction(&s) || fraction(a)) {
        s
    } else {
        inner_parts(a)
    }
}

/// Simplify inside what the normal form treats as a whole: the argument of a
/// function and the base of a root (sqrt(sin(t)^2 + cos(t)^2) = 1). Also: the
/// absolute value of a real constant (abs(sqrt(3) - 2) = 2 - sqrt(3)), and
/// cos, sin of atan(q) and of atan(q)/2 for a number q (cos(atan(4/3)/2) = 2/sqrt(5)).
fn inner_parts(e: &Expr) -> Expr {
    use crate::expr::Func as F;
    match e {
        Func(f, a) => {
            let a = smaller(a);
            if *f == F::Abs && a.symbols().is_empty() && !matches!(a, Num(_)) {
                if let Some(v) = evalf(&a)
                    .num()
                    .map(|n| n.to_f64())
                    .filter(|v| v.is_finite() && *v != 0.0)
                {
                    return if v > 0.0 {
                        a
                    } else {
                        simplify(&crate::build::neg(a))
                    };
                }
            }
            if matches!(f, F::Cos | F::Sin) && a.symbols().is_empty() {
                // atan(q), or atan(q)/2
                let (q, half) = match &a {
                    Func(F::Atan, q) => (Some((**q).clone()), false),
                    Mul(v) if v.len() == 2 => match (&v[0], &v[1]) {
                        (Num(h), Func(F::Atan, q))
                            if *h == crate::num::Number::rat(1, 2).unwrap() =>
                        {
                            (Some((**q).clone()), true)
                        }
                        _ => (None, false),
                    },
                    _ => (None, false),
                };
                if let Some(q) = q {
                    let one = Expr::one();
                    let r = crate::build::sqrt(add2(
                        one.clone(),
                        crate::build::pow(q.clone(), Expr::int(2)),
                    ));
                    let c = div(one.clone(), r.clone()); // cos(atan(q))
                    let out = match (f, half) {
                        (F::Cos, false) => c,
                        (F::Sin, false) => div(q.clone(), r),
                        // half the angle: atan(q)/2 lies in (-pi/4, pi/4), so cos > 0 and sin has the sign of q
                        (F::Cos, true) => crate::build::sqrt(div(add2(one, c), Expr::int(2))),
                        _ => {
                            let sign = evalf(&q).num().map(|n| n.to_f64()).unwrap_or(0.0);
                            let s = crate::build::sqrt(div(sub(one, c), Expr::int(2)));
                            if sign < 0.0 { crate::build::neg(s) } else { s }
                        }
                    };
                    return simplify(&out);
                }
            }
            crate::build::func(*f, a)
        }
        Pow(b, p)
            if !p.num().is_some_and(|n| n.is_integer())
                && matches!(**b, Add(_) | Mul(_) | Pow(..) | Func(..)) =>
        {
            // a root of a sum stays a root of a sum rather than a root of a fraction
            // (sqrt(sin(s)^2/cos(s)^2 + 1) is not written sqrt(1/cos(s)^2))
            let s = smaller(b);
            let s = if matches!(**b, Add(_)) && has_negative_power(&s) {
                inner_parts(b)
            } else {
                s
            };
            crate::build::pow(s, inner_parts(p))
        }
        _ => e.map_children(&mut |c| inner_parts(c)),
    }
}

fn has_negative_power(e: &Expr) -> bool {
    if let Pow(_, p) = e {
        if p.num().is_some_and(|n| n.is_negative()) {
            return true;
        }
    }
    let mut any = false;
    e.map_children(&mut |c| {
        any |= has_negative_power(c);
        c.clone()
    });
    any
}

/// factorial(n + 2)/factorial(n) = (n + 1)(n + 2), everywhere in e
fn cancel_ratios(e: &Expr) -> Expr {
    let inner = e.map_children(&mut |x| cancel_ratios(x));
    crate::special::ratios(&inner).unwrap_or(inner)
}

/// square roots of fractions with the root in the numerator: sqrt(1/2) = sqrt(2)/2
fn no_root_denominators(e: &Expr) -> Expr {
    if let Pow(b, x) = e {
        if let (Num(r), Num(h)) = (&**b, &**x) {
            let half = crate::num::Number::rat(1, 2).unwrap();
            let flipped = *h == half.neg() && r.is_exact() && !r.is_zero();
            let r = if flipped {
                r.recip().unwrap()
            } else {
                r.clone()
            };
            // only a square root is moved: (9/4)^(-1/3) is not (4/9)^(1/2)
            let h = if flipped { half.clone() } else { h.clone() };
            // 1/sqrt(1/3) = sqrt(3)
            if flipped && r.is_integer() && !r.is_negative() {
                return crate::build::pow(Num(r), Num(half));
            }
            if h == half && r.is_exact() && !r.is_integer() && !r.is_negative() {
                if let (Some(n), Some(d)) = (r.numer(), r.denom()) {
                    if let Some(nd) = n.checked_mul(d) {
                        return mul(vec![
                            Num(crate::num::Number::rat(1, d).unwrap()),
                            crate::build::pow(Expr::int(nd), Num(half)),
                        ]);
                    }
                }
            }
        }
    }
    e.map_children(&mut |c| no_root_denominators(c))
}

pub fn has_decimal(e: &Expr) -> bool {
    match e {
        Num(n) => !n.is_exact(),
        Add(v) | Mul(v) | Apply(_, v) => v.iter().any(has_decimal),
        Pow(a, b) => has_decimal(a) || has_decimal(b),
        Func(_, a) => has_decimal(a),
        Held(_, v) => v.iter().any(has_decimal),
        Matrix(m) => m.iter().flatten().any(has_decimal),
        _ => false,
    }
}

/// exact fractions as floats, in a result worked out from floats
pub fn decimals(e: &Expr) -> Expr {
    match e {
        Num(n) if n.is_exact() && !n.is_integer() => Expr::float(n.to_f64()),
        Num(_) | Bool(_) | Str(_) | Obj(_) | Sym(_) | Const(_) => e.clone(),
        // exponents stay as they are: x^(1/2), not x^0.5
        Pow(b, x) if **b != Const(Const::E) => crate::build::pow(decimals(b), (**x).clone()),
        _ => e.map_children(&mut |x| decimals(x)),
    }
}

/// tan(x) written as sin(x)/cos(x) wherever sin(x) or cos(x) also appears, so that the
/// three are seen as related (cos(x)*tan(x) - sin(x) is 0). None when there is no such tan.
fn tan_with_sin_cos(e: &Expr) -> Option<Expr> {
    fn collect(e: &Expr, tans: &mut Vec<Expr>, others: &mut Vec<Expr>) {
        match e {
            Func(crate::expr::Func::Tan, a) => tans.push((**a).clone()),
            Func(crate::expr::Func::Sin | crate::expr::Func::Cos, a) => others.push((**a).clone()),
            _ => {}
        }
        e.map_children(&mut |c| {
            collect(c, tans, others);
            c.clone()
        });
    }
    fn rewrite(e: &Expr, args: &[Expr]) -> Expr {
        match e {
            Func(crate::expr::Func::Tan, a) if args.contains(a) => crate::build::div(
                crate::build::func(crate::expr::Func::Sin, (**a).clone()),
                crate::build::func(crate::expr::Func::Cos, (**a).clone()),
            ),
            _ => e.map_children(&mut |c| rewrite(c, args)),
        }
    }
    let (mut tans, mut others) = (vec![], vec![]);
    collect(e, &mut tans, &mut others);
    let args: Vec<Expr> = tans.into_iter().filter(|a| others.contains(a)).collect();
    if args.is_empty() {
        None
    } else {
        Some(rewrite(e, &args))
    }
}

pub fn simplify(e: &Expr) -> Expr {
    // Assumed ranges let roots split (sqrt((1-u^2)*(1-v^2)) into its two roots),
    // which opens cancelations the pass that caused them cannot see. Only the
    // outermost call repeats, so nested simplifies cost nothing extra.
    repeated(e, simplify_once)
}

thread_local! {
    static OUTER: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Run one simplification pass, and when ranges or relations are assumed repeat
/// it while the result keeps getting shorter. Only the outermost call repeats,
/// so the passes inside it cost nothing extra.
fn repeated(e: &Expr, once: fn(&Expr) -> Expr) -> Expr {
    if OUTER.with(|f| f.get()) || !crate::assume::has_bounds() {
        return once(e);
    }
    struct Guard;
    impl Drop for Guard {
        fn drop(&mut self) {
            OUTER.with(|f| f.set(false));
        }
    }
    OUTER.with(|f| f.set(true));
    let _g = Guard;
    let mut cur = once(e);
    for _ in 0..2 {
        let next = once(&cur);
        if next == cur || cost(&next) >= cost(&cur) {
            break;
        }
        cur = next;
    }
    cur
}

fn simplify_once(e: &Expr) -> Expr {
    match tan_with_sin_cos(e) {
        Some(t) => {
            let (a, b) = (simplify_as_written(e), simplify_as_written(&t));
            if cost(&b) < cost(&a) { b } else { a }
        }
        None => simplify_as_written(e),
    }
}

/// A term with nothing left to simplify: a power x^k of a plain name, or a number times
/// such powers (3*x^2*y), as the constructors build them. Names of units are left out
/// (they convert), and so is everything once ranges or relations are assumed.
fn plain_monomial(e: &Expr) -> bool {
    fn name(e: &Expr) -> bool {
        matches!(e, Sym(s) if s != "i" && crate::units::unit_name(s).is_none())
    }
    fn power(e: &Expr) -> bool {
        match e {
            Pow(b, k) => {
                name(b)
                    && k.num().is_some_and(|n| {
                        n.is_exact() && n.is_integer() && !n.is_negative() && !n.is_zero()
                    })
            }
            _ => name(e),
        }
    }
    match e {
        Mul(f) => {
            let rest = match f.first() {
                Some(Num(c)) if c.is_exact() => &f[1..],
                _ => &f[..],
            };
            // each name once: x*x is not how the constructors leave a product
            !rest.is_empty()
                && rest.iter().all(power)
                && rest.iter().enumerate().all(|(i, a)| {
                    let base = |t: &Expr| match t {
                        Pow(b, _) => (**b).clone(),
                        o => o.clone(),
                    };
                    rest[..i].iter().all(|b| base(a) != base(b))
                })
        }
        _ => power(e),
    }
}

fn simplify_as_written(e: &Expr) -> Expr {
    match e {
        Matrix(_) => return e.map_children(&mut |x| simplify(x)),
        Num(_) | Sym(_) | Const(_) | Bool(_) | Str(_) => return e.clone(),
        _ => {}
    }
    // the terms of an expanded polynomial: each would pass through every rewrite below
    // and come back as it went in, which for a sum of 100,000 terms takes a minute
    if plain_monomial(e) && !crate::assume::has_bounds() {
        return e.clone();
    }
    // factorial(n + 2)/factorial(n) = (n + 1)(n + 2): cancel before the
    // factorials are worked out, and again once the factors are simplified
    if let Some(r) = crate::special::ratios(e) {
        return simplify(&r);
    }
    let inner = e.map_children(&mut |x| simplify(x));
    let inner = crate::special::ratios(&inner)
        .map(|r| simplify(&r))
        .unwrap_or(inner);
    let steps = crate::steps::has_steps(&inner, None);
    let inner = if steps {
        crate::steps::sift(&inner)
    } else {
        inner
    };
    let mut best = inner.clone();
    let mut consider = |c: Expr| {
        if cost(&c) < cost(&best) {
            best = c;
        }
    };
    let r = rationalize(&inner);
    consider(r.clone());
    if let Some(sp) = split_num_shifts(&inner) {
        consider(together(&expand(&sp)));
    }
    consider(crate::ratfun::tidy(&inner));
    consider(together(&inner));
    let ex = expand(&inner);
    consider(together(&ex));
    for s2c in [true, false] {
        let p = expand(&pythagoras(&r, s2c));
        consider(together(&p));
    }
    if steps {
        consider(crate::steps::macaulay(&crate::steps::sift(&ex)));
    }
    best
}

/// Shifted powers and factorials written so that they can meet: c^(k + n) as
/// c^n * c^k for a positive number c, (1/c)^k as c^(-k), and factorial(k + n) as
/// (k + n)...(k + 1)*factorial(k). None when there is nothing of the kind.
fn split_num_shifts(e: &Expr) -> Option<Expr> {
    fn walk(e: &Expr, hit: &mut bool) -> Expr {
        let e = e.map_children(&mut |c| walk(c, hit));
        if let Pow(b, p) = &e {
            let positive = b
                .num()
                .is_some_and(|n| n.is_exact() && !n.is_negative() && !n.is_zero());
            // (1/2)^k and 2^(-k) are the same number: write both the second way
            if let Some(n) = b
                .num()
                .filter(|n| n.is_exact() && !n.is_integer() && !p.is_number())
            {
                if let Some(inv) = n.recip().filter(|r| r.is_integer()) {
                    *hit = true;
                    return pow(Num(inv), neg((**p).clone()));
                }
            }
            if positive {
                if let Add(terms) = &**p {
                    let (nums, rest): (Vec<Expr>, Vec<Expr>) = terms
                        .iter()
                        .cloned()
                        .partition(|t| t.num().is_some_and(|n| n.is_exact() && n.is_integer()));
                    // only a shift upwards: splitting 2^(n-1) into 2^n/2 just moves
                    // a factor into the denominator and reads worse
                    let up = add(nums.clone())
                        .num()
                        .and_then(|n| n.as_int())
                        .is_some_and(|j| j > 0);
                    if up && !rest.is_empty() {
                        *hit = true;
                        return mul(vec![
                            pow((**b).clone(), add(nums)),
                            pow((**b).clone(), add(rest)),
                        ]);
                    }
                }
            }
        }
        // factorial(k + 2) as (k + 2)*(k + 1)*factorial(k), so that factorials of
        // shifted arguments can cancel against one another
        if let Expr::Apply(f, args) = &e {
            if f == "factorial" && args.len() == 1 {
                if let Add(terms) = &args[0] {
                    let (nums, rest): (Vec<Expr>, Vec<Expr>) = terms
                        .iter()
                        .cloned()
                        .partition(|t| t.num().is_some_and(|n| n.is_exact() && n.is_integer()));
                    let shift = add(nums).num().and_then(|n| n.as_int()).unwrap_or(0);
                    if (1..=4).contains(&shift) && !rest.is_empty() {
                        let base = add(rest);
                        let mut fs: Vec<Expr> = (1..=shift)
                            .map(|j| add(vec![base.clone(), Expr::int(j)]))
                            .collect();
                        fs.push(Expr::Apply("factorial".into(), vec![base]));
                        *hit = true;
                        return mul(fs);
                    }
                }
            }
        }
        e
    }
    let mut hit = false;
    let r = walk(e, &mut hit);
    hit.then_some(r)
}

/// Size, with a penalty for fractions nested inside sums (d - b*c/a)
fn cost(e: &Expr) -> usize {
    fn nested(e: &Expr, in_sum: bool) -> usize {
        match e {
            Pow(b, p) => {
                let here = (in_sum && p.num().is_some_and(|n| n.is_negative())) as usize;
                here + nested(b, in_sum) + nested(p, false)
            }
            Add(v) => v.iter().map(|x| nested(x, true)).sum(),
            Mul(v) => v.iter().map(|x| nested(x, in_sum)).sum(),
            Func(_, a) => nested(a, false),
            _ => 0,
        }
    }
    e.size() + 3 * nested(e, false)
}

/// Bring every sum, bottom-up, over a common denominator. Locally this can
/// make things bigger, but it lets outer fractions cancel:
/// d/(a*(d - b*c/a)) becomes d/(a*d - b*c).
pub fn rationalize(e: &Expr) -> Expr {
    let inner = e.map_children(&mut |x| rationalize(x));
    match inner {
        Add(_) => together(&inner),
        Mul(_) => {
            let (n, d) = num_den(&inner);
            if d.is_one() {
                inner
            } else {
                cancel(&expand(&n), &d)
            }
        }
        _ => inner,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::print::show;
    fn x() -> Expr {
        Expr::sym("x")
    }
    #[test]
    fn derivative_of_quotient() {
        let f = div(func(Func::Sin, x()), pow(x(), Expr::int(2)));
        let d = simplify(&deriv(&f, "x"));
        assert_eq!(show(&d), "(x*cos(x)-2*sin(x))/x^3");
    }
    #[test]
    fn expand_difference_of_squares() {
        let a = Expr::sym("a");
        let b = Expr::sym("b");
        let e = mul(vec![add2(a.clone(), b.clone()), sub(a, b)]);
        assert_eq!(show(&expand(&e)), "a^2-b^2");
    }
    #[test]
    fn pythagorean_identity() {
        let s = pow(func(Func::Sin, x()), Expr::int(2));
        let c = pow(func(Func::Cos, x()), Expr::int(2));
        assert_eq!(simplify(&add2(s, c)), Expr::one());
    }
    #[test]
    fn factor_common_terms() {
        let a = Expr::sym("a");
        let e = add(vec![
            mul2(a.clone(), Expr::sym("b")),
            mul2(a, Expr::sym("c")),
        ]);
        assert_eq!(show(&factor(&e)), "a*(b+c)");
    }
}
