//! Special functions: gamma, digamma, polygamma, erf, erfc, erfi, zeta, the
//! Bessel functions J, Y, I of whole-number order, the Airy functions, the
//! elliptic integrals and the Jacobi elliptic functions, the hypergeometric
//! functions 0F1, 1F1, 2F1 and the Lambert W function.
//!
//! They live in the expression tree as `Expr::Apply(name, args)`, like atan2.
//! [`apply`] builds them and knows the exact values (gamma(5) = 24,
//! gamma(1/2) = sqrt(pi), zeta(2) = pi^2/6, erf(0) = 0); [`value`] evaluates
//! them numerically; [`deriv`] differentiates them. The classical orthogonal
//! polynomials (Legendre, Hermite, Laguerre, Chebyshev) are plain polynomials
//! and come from [`orthopoly`].

use crate::build::*;
use crate::expr::{Const, Expr};
use crate::num::Number;
use crate::specfun;
use std::f64::consts::PI;

fn int(n: i128) -> Expr {
    Expr::int(n)
}

/// (name, number of arguments)
pub const NAMES: &[(&str, usize)] = &[
    ("factorial", 1),
    ("binomial", 2),
    ("gamma", 1),
    ("digamma", 1),
    ("polygamma", 2),
    ("harmonic", 1),
    ("harmonic", 2),
    ("erf", 1),
    ("erfc", 1),
    ("erfi", 1),
    ("zeta", 1),
    ("polylog", 2),
    ("besselj", 2),
    ("bessely", 2),
    ("besseli", 2),
    ("heaviside", 1),
    ("dirac", 1),
    ("sign", 1),
    ("floor", 1),
    ("ceil", 1),
    ("airyai", 1),
    ("airybi", 1),
    ("airyaiprime", 1),
    ("airybiprime", 1),
    ("elliptick", 1),
    ("elliptice", 1),
    ("elliptice", 2),
    ("ellipticf", 2),
    ("ellipticpi", 2),
    ("ellipticpi", 3),
    ("sn", 2),
    ("cn", 2),
    ("dn", 2),
    ("hyp0f1", 2),
    ("hyp1f1", 3),
    ("hyp2f1", 4),
    ("lambertw", 1),
    ("lambertw", 2),
    ("expint", 1),
    ("sinint", 1),
    ("cosint", 1),
    ("sinhint", 1),
    ("coshint", 1),
    ("logint", 1),
    ("fresnels", 1),
    ("fresnelc", 1),
];

/// The numbers of arguments f takes, if it is a special function
pub fn arities(f: &str) -> Vec<usize> {
    NAMES
        .iter()
        .filter(|(g, _)| *g == f)
        .map(|(_, k)| *k)
        .collect()
}

pub fn is_special(f: &str, n: usize) -> bool {
    NAMES.iter().any(|(g, k)| *g == f && *k == n)
}

fn app(f: &str, args: Vec<Expr>) -> Expr {
    Expr::Apply(f.to_string(), args)
}

fn int_of(e: &Expr) -> Option<i128> {
    e.num()
        .filter(|n| n.is_exact() && n.is_integer())
        .and_then(|n| n.as_int())
}

/// an exact positive rational number
/// simplify's form or the expanded one, whichever is shorter (1 - eulergamma, not -(eulergamma - 1))
fn tidy_sum(e: Expr) -> Expr {
    let s = crate::calc::simplify(&e);
    let x = crate::calc::expand(&s);
    if crate::print::show(&x).len() <= crate::print::show(&s).len() {
        x
    } else {
        s
    }
}

fn exact_pos_rat(e: &Expr) -> Option<Number> {
    let n = crate::calc::simplify(e).num()?;
    (n.is_exact() && n.big().is_some() && !n.is_negative() && !n.is_zero()).then_some(n)
}

fn float_of(e: &Expr) -> Option<f64> {
    e.num().filter(|n| !n.is_exact()).map(|n| n.to_f64())
}

/// Problems that make a call meaningless (poles, non-integer orders), checked
/// when the user types the call
pub fn check(f: &str, args: &[Expr]) -> Result<(), String> {
    let pole = |what: &str| Err(format!("{} has a pole at {}", f, what));
    match f {
        "factorial" => match args[0].num() {
            Some(n) if n.is_exact() && !(n.is_integer() && !n.is_negative()) => {
                Err("factorial needs a non-negative integer".into())
            }
            _ => Ok(()),
        },
        "gamma" | "digamma" | "polygamma" => {
            let x = args.last().unwrap();
            if let Some(n) = int_of(x) {
                if n <= 0 {
                    return pole(&n.to_string());
                }
            }
            if f == "polygamma" {
                match int_of(&args[0]) {
                    Some(n) if (0..=60).contains(&n) => {}
                    _ => {
                        return Err("polygamma(n, x): n must be a whole number from 0 to 60".into());
                    }
                }
            }
            Ok(())
        }
        "zeta" if args[0].num().is_some_and(|n| n.is_one()) => pole("1"),
        "harmonic" => {
            if let Some(n) = int_of(&args[0]) {
                if n < 0 {
                    return pole(&n.to_string());
                }
            }
            if args.len() == 2 && !int_of(&args[1]).is_some_and(|r| (1..=60).contains(&r)) {
                return Err(
                    "harmonic(n, r): the power r must be a whole number from 1 to 60".into(),
                );
            }
            Ok(())
        }
        "besselj" | "bessely" | "besseli" => {
            // whole orders up to 1000, or a fractional real order (sqrt(x) J(1/4, x^2/2) from an ODE)
            let fractional = args[0]
                .num()
                .is_some_and(|n| !n.is_integer() && n.to_f64().abs() <= 100.0);
            if !fractional && int_of(&args[0]).is_none_or(|n| n.abs() > 1000) {
                return Err(format!(
                    "{}(n, x): the order n must be a whole number (up to 1000) or a fraction",
                    f
                ));
            }
            if f == "bessely" && args[1].is_zero() {
                return pole("x = 0");
            }
            Ok(())
        }
        "elliptick" | "elliptice" | "ellipticpi" => {
            let m = args.last().unwrap();
            match m.num().filter(|n| n.is_exact()).map(|n| n.to_f64()) {
                Some(v)
                    if v == 1.0 && (f == "elliptick" || (f == "ellipticpi" && args.len() == 2)) =>
                {
                    pole("m = 1")
                }
                Some(v) if v > 1.0 && args.len() == if f == "ellipticpi" { 2 } else { 1 } => {
                    Err(format!(
                        "{}: the parameter m = k^2 must be below 1 for a real value",
                        f
                    ))
                }
                _ => match (f, args.len(), exact_f64(&args[0])) {
                    ("ellipticpi", 2, Some(n)) if n == 1.0 => pole("n = 1"),
                    ("ellipticpi", 2, Some(n)) if n > 1.0 => {
                        Err("ellipticpi(n, m): n must be below 1 for a real value".into())
                    }
                    _ => Ok(()),
                },
            }
        }
        "hyp1f1" | "hyp2f1" | "hyp0f1" => {
            let k = args.len();
            let c = exact_f64(&args[k - 2]);
            let tops: Vec<Option<f64>> = args[..k - 2].iter().map(exact_f64).collect();
            // a polynomial when a top parameter is 0, -1, -2, ...: the series stops at -a
            let stop = tops
                .iter()
                .flatten()
                .filter(|a| **a <= 0.0 && a.fract() == 0.0)
                .map(|a| -a)
                .fold(f64::INFINITY, f64::min);
            if let Some(c) = c.filter(|c| *c <= 0.0 && c.fract() == 0.0) {
                if -c < stop {
                    return Err(format!(
                        "{}: the lower parameter can't be 0, -1, -2, ... (the series divides by zero)",
                        f
                    ));
                }
            }
            if f == "hyp2f1" && stop.is_infinite() {
                if let Some(z) = exact_f64(&args[3]) {
                    if z > 1.0 {
                        return Err("hyp2f1(a, b, c, z) is real only for z <= 1".into());
                    }
                }
            }
            Ok(())
        }
        "lambertw" => {
            let (k, x) = if args.len() == 2 {
                (Some(&args[0]), &args[1])
            } else {
                (None, &args[0])
            };
            let branch = match k {
                None => 0,
                Some(k) => match int_of(k) {
                    Some(b @ (0 | -1)) => b,
                    _ => return Err("lambertw(k, x): the branch k is 0 or -1".into()),
                },
            };
            if let Some(v) = exact_f64(x) {
                if v < -(-1f64).exp() - 1e-15 {
                    return Err("lambertw(x) is real only for x >= -1/e".into());
                }
                if branch == -1 && v >= 0.0 {
                    return Err("lambertw(-1, x) needs -1/e <= x < 0".into());
                }
            }
            Ok(())
        }
        _ => Ok(()),
    }
}

/// The value of an exact number, for range checks
fn exact_f64(e: &Expr) -> Option<f64> {
    if !e.symbols().is_empty() {
        return None;
    }
    if e.num().is_some_and(|n| !n.is_exact()) {
        return None;
    }
    let v = crate::numeric::value(e);
    v.is_finite().then_some(v)
}

/// Build f(args), using exact values and symmetries where they exist
/// held max, min, comparisons and if (they wait for numbers, as in a plot):
/// they collapse once their arguments are numbers
pub fn is_held_logic(f: &str, n: usize) -> bool {
    match f {
        "max" | "min" => n >= 1,
        "<" | ">" | "<=" | ">=" => n == 2,
        "if" => n == 3,
        _ => false,
    }
}

/// the real value of a plain number argument
fn real_num(e: &Expr) -> Option<f64> {
    match e {
        Expr::Num(n) => Some(n.to_f64()),
        _ if e.symbols().is_empty() && !e.contains_const_i() && !e.is_matrix() => {
            let v = crate::numeric::value(e);
            v.is_finite().then_some(v)
        }
        _ => None,
    }
}

fn held_logic(f: &str, args: Vec<Expr>) -> Expr {
    match f {
        "max" | "min" => {
            if args.iter().all(|a| real_num(a).is_some()) {
                let mut best = args[0].clone();
                let mut bv = real_num(&best).unwrap();
                for a in &args[1..] {
                    let v = real_num(a).unwrap();
                    if (f == "max" && v > bv) || (f == "min" && v < bv) {
                        best = a.clone();
                        bv = v;
                    }
                }
                best
            } else {
                app(f, args)
            }
        }
        "if" => match &args[0] {
            Expr::Bool(b) => args[if *b { 1 } else { 2 }].clone(),
            Expr::Num(n) => args[if n.is_zero() { 2 } else { 1 }].clone(),
            _ => app(f, args),
        },
        _ => match (real_num(&args[0]), real_num(&args[1])) {
            (Some(x), Some(y)) => Expr::Bool(match f {
                "<" => x < y,
                ">" => x > y,
                "<=" => x <= y,
                _ => x >= y,
            }),
            _ => app(f, args),
        },
    }
}

pub fn apply(f: &str, args: Vec<Expr>) -> Expr {
    if is_held_logic(f, args.len()) {
        return held_logic(f, args);
    }
    // derivatives of dirac vanish away from 0, like dirac
    if args.len() == 1 && crate::steps::dirac_order(f).is_some_and(|k| k > 0) {
        let s = crate::assume::sign(&args[0]).or_else(|| {
            let v = if args[0].symbols().is_empty() {
                crate::numeric::value(&args[0])
            } else {
                f64::NAN
            };
            (v.is_finite() && v != 0.0).then_some(if v > 0.0 { 1 } else { -1 })
        });
        if matches!(s, Some(k) if k != 0) {
            return Expr::zero();
        }
    }
    // a series left as sum(f, k, a, inf) once its letters have values: sum again
    if f == "sum" && args.len() == 4 {
        if let (Expr::Sym(k), true) = (&args[1], args[3] == Expr::sym("inf")) {
            if args[0].symbols().iter().all(|s| s == k)
                && args[2].num().is_some_and(|n| n.to_f64().fract() == 0.0)
            {
                if crate::calc::has_decimal(&args[0]) {
                    let a0 = args[2].num().map(|n| n.to_f64() as i128);
                    let v = a0
                        .and_then(|a0| {
                            crate::nsum::nsum(&args[0], k, a0, crate::num::FLOAT_DIGITS).ok()
                        })
                        .and_then(|q| num_traits::ToPrimitive::to_f64(&q))
                        .or_else(|| {
                            a0.and_then(|a0| crate::summation::numeric_series(&args[0], k, a0))
                        });
                    if let Some(v) = v {
                        return Expr::float(v);
                    }
                } else if args[2].num().is_some_and(|n| n.is_integer()) {
                    if let Ok(r) =
                        crate::extra_cmd::symbolic_sum(&args[0], k, &args[2], &args[3], true)
                    {
                        return r;
                    }
                }
            }
        }
        return app(f, args);
    }
    if !is_special(f, args.len()) {
        return app(f, args);
    }
    // numeric arguments with a float among them: evaluate
    if args.iter().all(|a| a.num().is_some()) && args.iter().any(|a| float_of(a).is_some()) {
        let v: Vec<f64> = args.iter().map(|a| a.num().unwrap().to_f64()).collect();
        let r = value(f, &v);
        if r.is_finite() {
            return Expr::float(r);
        }
    }
    if let Some(r) = half_bessel(f, &args) {
        return r;
    }
    match f {
        "gamma" => gamma_exact(&args[0]).unwrap_or_else(|| app(f, args)),
        "factorial" => match int_of(&args[0]) {
            Some(n) if (0..=100_000).contains(&n) => crate::cas::factorial(n).unwrap(),
            _ => app(f, args),
        },
        // binomial(n, 2) = n (n - 1)/2 for a symbol n; binomial(n, k) stays
        "binomial" => match (int_of(&args[0]), int_of(&args[1])) {
            (Some(n), Some(k)) => crate::cas::binomial(n, k),
            (_, Some(k)) if k < 0 => Expr::zero(),
            (_, Some(k)) if k <= 64 => {
                let mut f = vec![];
                for j in 0..k {
                    f.push(sub(args[0].clone(), int(j)));
                }
                f.push(Expr::Num(
                    Number::from_bigint(crate::cas::range_product(0, k))
                        .recip()
                        .unwrap(),
                ));
                mul(f)
            }
            _ => app(f, args),
        },
        "polygamma" if args[0].is_zero() => apply("digamma", vec![args[1].clone()]),
        "digamma" => {
            match exact_pos_rat(&args[0]).and_then(|x| crate::summation::hurwitz_exact(1, &x, 6)) {
                // digamma(x) = -eulergamma - Z_1(x)
                Some(z) => tidy_sum(neg(add2(Expr::Const(Const::EulerGamma), z))),
                None => app(f, args),
            }
        }
        "polygamma" => match (int_of(&args[0]), exact_pos_rat(&args[1])) {
            // polygamma(m, x) = (-1)^(m+1) m! Z_(m+1)(x)
            (Some(m), Some(x)) if (1..=60).contains(&m) => {
                match crate::summation::hurwitz_exact(m as u32 + 1, &x, 6) {
                    Some(z) => {
                        let mut c = Number::one();
                        for k in 2..=m {
                            c = c.mul(Number::int(k));
                        }
                        if m % 2 == 0 {
                            c = c.neg();
                        }
                        crate::calc::simplify(&mul2(Expr::Num(c), z))
                    }
                    None => app(f, args),
                }
            }
            _ => app(f, args),
        },
        "harmonic" => {
            let r = if args.len() == 2 {
                int_of(&args[1]).unwrap_or(1)
            } else {
                1
            };
            match exact_pos_rat(&add2(args[0].clone(), Expr::one())) {
                // whole n: the finite sum
                Some(x) if x.is_integer() && x.as_int().is_some_and(|n| n <= 100_000) => {
                    let n = x.as_int().unwrap() - 1;
                    let mut s = Number::zero();
                    for k in 1..=n {
                        s = s.add(Number::int(k).pow(Number::int(-(r as i128))).unwrap());
                    }
                    Expr::Num(s)
                }
                // harmonic(x, r) = zeta(r) - Z_r(x + 1), Z_1 without its eulergamma
                Some(x) if !x.is_integer() => {
                    match crate::summation::hurwitz_exact(r as u32, &x, 6) {
                        Some(z) if r == 1 => crate::calc::simplify(&neg(z)),
                        Some(z) => crate::calc::simplify(&sub(apply("zeta", vec![int(r)]), z)),
                        None => app(f, args),
                    }
                }
                _ if args.len() == 2 && args[1].is_one() => {
                    apply("harmonic", vec![args[0].clone()])
                }
                _ => app(f, args),
            }
        }
        "erf" | "erfi" | "sinint" | "sinhint" | "fresnels" | "fresnelc" => {
            let x = &args[0];
            if x.is_zero() {
                Expr::zero()
            } else if x.is_negative_term() {
                neg(apply(f, vec![neg(x.clone())]))
            } else {
                app(f, args)
            }
        }
        "erfc" if args[0].is_zero() => Expr::one(),
        "floor" | "ceil" => {
            let x = &args[0];
            let v = if x.symbols().is_empty() {
                crate::numeric::value(x)
            } else {
                f64::NAN
            };
            if v.is_finite() && v.abs() < 1e15 {
                Expr::int(if f == "floor" { v.floor() } else { v.ceil() } as i128)
            } else {
                app(f, args)
            }
        }
        "heaviside" | "sign" | "dirac" => {
            let x = &args[0];
            let s = crate::assume::sign(x).or_else(|| {
                // numbers like sqrt(2) - 1 and pi - 3
                if x.symbols().is_empty() {
                    let v = crate::numeric::value(x);
                    v.is_finite().then_some(if v > 0.0 {
                        1
                    } else if v < 0.0 {
                        -1
                    } else {
                        0
                    })
                } else {
                    None
                }
            });
            match (f, s) {
                ("heaviside", Some(1)) => Expr::one(),
                ("heaviside", Some(0)) => crate::build::rat(1, 2),
                ("heaviside", Some(_)) => Expr::zero(),
                ("sign", Some(k)) => Expr::int(k as i128),
                ("dirac", Some(k)) if k != 0 => Expr::zero(),
                _ => app(f, args),
            }
        }
        "zeta" => zeta_exact(&args[0]).unwrap_or_else(|| app(f, args)),
        "polylog" => polylog_exact(&args[0], &args[1]).unwrap_or_else(|| app(f, args)),
        "besselj" | "bessely" | "besseli" => {
            let (n, x) = (&args[0], &args[1]);
            if let Some(k) = int_of(n) {
                if k < 0 {
                    // J_{-n} = (-1)^n J_n, same for Y; I_{-n} = I_n
                    let pos = apply(f, vec![Expr::int(-k), x.clone()]);
                    return if f == "besseli" || k % 2 == 0 {
                        pos
                    } else {
                        neg(pos)
                    };
                }
                if x.is_zero() && f != "bessely" {
                    return if k == 0 { Expr::one() } else { Expr::zero() };
                }
                if x.is_negative_term() && f != "bessely" {
                    // J_n(-x) = (-1)^n J_n(x), same for I
                    let pos = apply(f, vec![n.clone(), neg(x.clone())]);
                    return if k % 2 == 0 { pos } else { neg(pos) };
                }
            }
            app(f, args)
        }
        "airyai" | "airybi" | "airyaiprime" | "airybiprime" if args[0].is_zero() => airy_at_zero(f),
        "elliptick" | "elliptice" | "ellipticf" | "ellipticpi" => {
            elliptic_exact(f, &args).unwrap_or_else(|| app(f, args))
        }
        "sn" | "cn" | "dn" => jacobi_exact(f, &args).unwrap_or_else(|| app(f, args)),
        "hyp0f1" | "hyp1f1" | "hyp2f1" => hyper_exact(f, &args).unwrap_or_else(|| app(f, args)),
        "lambertw" => {
            if args.len() == 2 && args[0].is_zero() {
                return apply("lambertw", vec![args[1].clone()]);
            }
            let branch = if args.len() == 2 {
                int_of(&args[0]).unwrap_or(0)
            } else {
                0
            };
            lambertw_exact(branch, args.last().unwrap()).unwrap_or_else(|| app(f, args))
        }
        _ => app(f, args),
    }
}

fn pi() -> Expr {
    Expr::Const(Const::Pi)
}

fn is_half_pi(e: &Expr) -> bool {
    crate::calc::simplify(&sub(e.clone(), div(pi(), int(2)))).is_zero()
}

/// Ai(0) = 1/(3^(2/3) gamma(2/3)), Ai'(0) = -1/(3^(1/3) gamma(1/3)),
/// Bi(0) = 1/(3^(1/6) gamma(2/3)), Bi'(0) = 3^(1/6)/gamma(1/3)
fn airy_at_zero(f: &str) -> Expr {
    let g = |p: i128| apply("gamma", vec![rat(p, 3)]);
    let three = |p: i128, q: i128| pow(int(3), rat(p, q));
    match f {
        "airyai" => div(Expr::one(), mul2(three(2, 3), g(2))),
        "airyaiprime" => neg(div(Expr::one(), mul2(three(1, 3), g(1)))),
        "airybi" => div(Expr::one(), mul2(three(1, 6), g(2))),
        _ => div(three(1, 6), g(1)),
    }
}

/// elliptick(0) = pi/2, elliptick(1/2) = gamma(1/4)^2/(4 sqrt(pi)), F(pi/2, m) = K(m), ...
fn elliptic_exact(f: &str, a: &[Expr]) -> Option<Expr> {
    let half = |e: &Expr| e.num().is_some_and(|n| n.is_exact() && n.to_f64() == 0.5);
    let g4 = || pow(apply("gamma", vec![rat(1, 4)]), int(2));
    match (f, a.len()) {
        ("elliptick", 1) => {
            if a[0].is_zero() {
                Some(div(pi(), int(2)))
            } else if half(&a[0]) {
                Some(div(g4(), mul2(int(4), sqrt(pi()))))
            } else {
                None
            }
        }
        ("elliptice", 1) => {
            if a[0].is_zero() {
                Some(div(pi(), int(2)))
            } else if a[0].is_one() {
                Some(Expr::one())
            } else if half(&a[0]) {
                // from Legendre's relation E K' + E' K - K K' = pi/2 at m = 1/2
                Some(add2(
                    div(pow(pi(), rat(3, 2)), g4()),
                    div(g4(), mul2(int(8), sqrt(pi()))),
                ))
            } else {
                None
            }
        }
        ("elliptice" | "ellipticf", 2) => {
            let (phi, m) = (&a[0], &a[1]);
            if phi.is_zero() {
                Some(Expr::zero())
            } else if m.is_zero() {
                Some(phi.clone())
            } else if phi.is_negative_term() {
                Some(neg(apply(f, vec![neg(phi.clone()), m.clone()])))
            } else if is_half_pi(phi) {
                Some(apply(
                    if f == "ellipticf" {
                        "elliptick"
                    } else {
                        "elliptice"
                    },
                    vec![m.clone()],
                ))
            } else {
                None
            }
        }
        ("ellipticpi", 2) => {
            let (n, m) = (&a[0], &a[1]);
            if n.is_zero() {
                Some(apply("elliptick", vec![m.clone()]))
            } else if m.is_zero() && exact_f64(n).is_some_and(|v| v < 1.0) {
                // the integral of 1/(1 - n sin^2 t) from 0 to pi/2
                Some(div(pi(), mul2(int(2), sqrt(sub(Expr::one(), n.clone())))))
            } else {
                None
            }
        }
        ("ellipticpi", 3) => {
            let (n, phi, m) = (&a[0], &a[1], &a[2]);
            if phi.is_zero() {
                Some(Expr::zero())
            } else if n.is_zero() {
                Some(apply("ellipticf", vec![phi.clone(), m.clone()]))
            } else if phi.is_negative_term() {
                Some(neg(apply(f, vec![n.clone(), neg(phi.clone()), m.clone()])))
            } else if is_half_pi(phi) {
                Some(apply("ellipticpi", vec![n.clone(), m.clone()]))
            } else {
                None
            }
        }
        _ => None,
    }
}

/// sn, cn, dn at u = 0, at m = 0 (sin, cos, 1) and m = 1 (tanh, sech, sech);
/// sn is odd in u, cn and dn are even
fn jacobi_exact(f: &str, a: &[Expr]) -> Option<Expr> {
    use crate::expr::Func;
    let (u, m) = (&a[0], &a[1]);
    if u.is_zero() {
        return Some(if f == "sn" { Expr::zero() } else { Expr::one() });
    }
    if m.is_zero() {
        return Some(match f {
            "sn" => func(Func::Sin, u.clone()),
            "cn" => func(Func::Cos, u.clone()),
            _ => Expr::one(),
        });
    }
    if m.is_one() {
        return Some(match f {
            "sn" => func(Func::Tanh, u.clone()),
            _ => div(Expr::one(), func(Func::Cosh, u.clone())),
        });
    }
    if u.is_negative_term() {
        let pos = apply(f, vec![neg(u.clone()), m.clone()]);
        return Some(if f == "sn" { neg(pos) } else { pos });
    }
    None
}

/// The hypergeometric functions where they reduce: 1 at z = 0, a polynomial
/// when a top parameter is 0, -1, -2, ..., (1 - z)^(-a) for 2F1(a, b; b; z),
/// e^z for 1F1(a; a; z) and Gauss's sum at z = 1
fn hyper_exact(f: &str, a: &[Expr]) -> Option<Expr> {
    let k = a.len();
    let z = &a[k - 1];
    let tops = &a[..k - 2];
    let bottom = &a[k - 2];
    if z.is_zero() {
        return Some(Expr::one());
    }
    // terminating series
    let stop = tops
        .iter()
        .filter_map(int_of)
        .filter(|n| *n <= 0)
        .map(|n| -n)
        .min();
    if let Some(n) = stop.filter(|n| *n <= 200) {
        let mut terms = vec![Expr::one()];
        let mut c = Expr::one();
        for j in 0..n {
            let mut num: Vec<Expr> = tops.iter().map(|t| add2(t.clone(), int(j))).collect();
            num.push(z.clone());
            c = mul2(
                c,
                div(mul(num), mul2(add2(bottom.clone(), int(j)), int(j + 1))),
            );
            c = crate::calc::simplify(&c);
            terms.push(c.clone());
        }
        return Some(crate::calc::simplify(&add(terms)));
    }
    let same = |x: &Expr, y: &Expr| crate::calc::simplify(&sub(x.clone(), y.clone())).is_zero();
    match f {
        "hyp1f1" if same(&a[0], &a[1]) => Some(exp(z.clone())),
        "hyp2f1" => {
            for (i, t) in tops.iter().enumerate() {
                if same(t, bottom) {
                    let other = tops[1 - i].clone();
                    return Some(pow(sub(Expr::one(), z.clone()), neg(other)));
                }
            }
            if z.is_one() {
                // Gauss: gamma(c) gamma(c - a - b) / (gamma(c - a) gamma(c - b)), for c - a - b > 0
                let (aa, bb, cc) = (&a[0], &a[1], &a[2]);
                let d = crate::calc::simplify(&sub(cc.clone(), add2(aa.clone(), bb.clone())));
                if exact_f64(&d).is_some_and(|v| v > 0.0) {
                    let g = |x: Expr| apply("gamma", vec![crate::calc::simplify(&x)]);
                    return Some(crate::calc::simplify(&div(
                        mul2(g(cc.clone()), g(d)),
                        mul2(
                            g(sub(cc.clone(), aa.clone())),
                            g(sub(cc.clone(), bb.clone())),
                        ),
                    )));
                }
            }
            None
        }
        _ => None,
    }
}

/// W(0) = 0, W(e) = 1, and W(u e^u) = u for a number u (u >= -1 on the
/// principal branch, u <= -1 on branch -1)
fn lambertw_exact(branch: i128, x: &Expr) -> Option<Expr> {
    if x.is_zero() && branch == 0 {
        return Some(Expr::zero());
    }
    if *x == Expr::Const(Const::E) && branch == 0 {
        return Some(Expr::one());
    }
    // x = u * exp(u)
    let fs: Vec<Expr> = match x {
        Expr::Mul(v) => v.clone(),
        other => vec![other.clone()],
    };
    for (i, f) in fs.iter().enumerate() {
        let u = match f {
            Expr::Pow(b, p) if **b == Expr::Const(Const::E) => (**p).clone(),
            Expr::Const(Const::E) => Expr::one(),
            _ => continue,
        };
        let rest = mul(fs
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, g)| g.clone())
            .collect());
        if !crate::calc::simplify(&sub(rest, u.clone())).is_zero() {
            continue;
        }
        let v = exact_f64(&u)?;
        let ok = if branch == 0 { v >= -1.0 } else { v <= -1.0 };
        return ok.then_some(u);
    }
    None
}

fn gamma_exact(x: &Expr) -> Option<Expr> {
    let n = x.num().filter(|n| n.is_exact())?;
    if let Some(k) = n.as_int().filter(|_| n.is_integer()) {
        if (1..=1000).contains(&k) {
            return crate::cas::factorial(k - 1).ok();
        }
        return None;
    }
    // half-integers: gamma(k + 1/2) = (2k)! sqrt(pi) / (4^k k!)
    if n.denom() == Some(2) {
        let k2 = n.numer()?; // 2k + 1
        let k = (k2 - 1) / 2;
        let sp = sqrt(Expr::Const(Const::Pi));
        if (0..=500).contains(&k) {
            let mut c = Number::one();
            // (2k)! / (4^k k!) = prod_{j=1..k} (2j - 1)/2
            for j in 1..=k {
                c = c.mul(Number::rat(2 * j - 1, 2).unwrap());
            }
            return Some(mul2(Expr::Num(c), sp));
        }
        if (-500..0).contains(&k) {
            // gamma(1/2 - m) = (-2)^m / (1*3*...*(2m-1)) sqrt(pi)
            let m = -k;
            let mut c = Number::one();
            for j in 1..=m {
                c = c.mul(Number::rat(-2, 2 * j - 1).unwrap());
            }
            return Some(mul2(Expr::Num(c), sp));
        }
    }
    None
}

/// Bernoulli numbers B_0 .. B_m (B_1 = -1/2)
pub fn bernoulli(m: usize) -> Vec<Number> {
    let mut b: Vec<Number> = vec![Number::one()];
    for n in 1..=m {
        // sum_{k=0}^{n} C(n+1, k) B_k = 0
        let mut s = Number::zero();
        let mut c = Number::one(); // C(n+1, 0)
        for (k, bk) in b.iter().enumerate() {
            s = s.add(c.mul(bk));
            c = c
                .mul(Number::int((n + 1 - k) as i128))
                .div(Number::int(k as i128 + 1))
                .unwrap();
        }
        // c is now C(n+1, n)
        b.push(s.neg().div(&c).unwrap());
    }
    b
}

fn zeta_exact(s: &Expr) -> Option<Expr> {
    let k = int_of(s)?;
    if k == 0 {
        return Some(rat(-1, 2));
    }
    if k < 0 {
        if k % 2 == 0 {
            return Some(Expr::zero());
        }
        let n = (-k) as usize;
        if n > 200 {
            return None;
        }
        // zeta(-n) = -B_{n+1} / (n + 1)
        let b = bernoulli(n + 1);
        return Some(Expr::Num(
            b[n + 1].neg().div(Number::int(n as i128 + 1)).unwrap(),
        ));
    }
    if k % 2 == 0 && k <= 200 {
        // zeta(2m) = (-1)^(m+1) B_{2m} (2 pi)^(2m) / (2 (2m)!)
        let n = k as usize;
        let b = bernoulli(n);
        let mut f = Number::one();
        for j in 2..=n {
            f = f.mul(Number::int(j as i128));
        }
        let two_n = Number::int(2).pow(Number::int(k)).unwrap();
        let mut c = b[n].mul(two_n).div(f.mul(Number::int(2))).unwrap();
        if (k / 2) % 2 == 0 {
            c = c.neg();
        }
        return Some(mul2(
            Expr::Num(c),
            pow(Expr::Const(Const::Pi), Expr::int(k)),
        ));
    }
    None
}

/// Li_s(z): exact for s = 1 and whole s <= 0 (rational functions of z), at
/// z = 0, 1, -1 and Li_2(1/2)
fn polylog_exact(s: &Expr, z: &Expr) -> Option<Expr> {
    if z.is_zero() {
        return Some(Expr::zero());
    }
    let k = int_of(s)?;
    if k == 1 {
        return Some(neg(func(
            crate::expr::Func::Log,
            sub(Expr::one(), z.clone()),
        )));
    }
    if k <= 0 {
        if k < -40 {
            return None;
        }
        // Li_0 = z/(1 - z), Li_(n-1) = z d/dz Li_n
        let w = "z__";
        let mut l = div(Expr::sym(w), sub(Expr::one(), Expr::sym(w)));
        for _ in 0..(-k) {
            l = crate::calc::together(&mul2(Expr::sym(w), crate::calc::deriv(&l, w)));
        }
        let (n, d) = crate::calc::num_den(&l);
        let n = crate::cas::factor_poly(&crate::calc::expand(&n)).unwrap_or(n);
        let l = div(n, d);
        return Some(crate::calc::simplify(&crate::calc::subst(&l, w, z)));
    }
    if z.is_one() && k > 1 {
        return Some(apply("zeta", vec![s.clone()]));
    }
    if z.num().is_some_and(|n| n.is_exact() && n.to_f64() == -1.0) && k > 1 {
        // Li_s(-1) = -(1 - 2^(1-s)) zeta(s)
        let c = sub(Expr::one(), pow(int(2), int(1 - k)));
        return Some(crate::calc::simplify(&neg(mul2(
            c,
            apply("zeta", vec![s.clone()]),
        ))));
    }
    // Li_2(i) = -pi^2/48 + i*catalan, Li_2(-i) its conjugate
    if k == 2 {
        let ii = Expr::Const(Const::I);
        let sgn = if *z == ii {
            Some(1)
        } else if *z == neg(ii.clone()) {
            Some(-1)
        } else {
            None
        };
        if let Some(sg) = sgn {
            let pi2 = pow(Expr::Const(Const::Pi), int(2));
            return Some(add2(
                neg(div(pi2, int(48))),
                mul(vec![int(sg), ii, Expr::Const(Const::Catalan)]),
            ));
        }
    }
    if k == 2 && z.num().is_some_and(|n| n.is_exact() && n.to_f64() == 0.5) {
        let pi2 = pow(Expr::Const(Const::Pi), int(2));
        return Some(sub(
            div(pi2, int(12)),
            div(pow(func(crate::expr::Func::Log, int(2)), int(2)), int(2)),
        ));
    }
    None
}

/// Li_s(z) for complex z and whole s >= 1 (s = 1 and 2 everywhere, s >= 3
/// for |z| <= 1); other real s only for |z| <= 1/2. (re, im), NaN if unknown.
pub fn polylog_c(s: f64, z: (f64, f64)) -> (f64, f64) {
    use crate::cnum::C;
    let z = C::new(z.0, z.1);
    let nan = (f64::NAN, f64::NAN);
    let r = z.abs();
    let si = (s.fract() == 0.0).then_some(s as i64);
    if r == 0.0 {
        return (0.0, 0.0);
    }
    if si == Some(1) {
        let v = C::new(1.0, 0.0).sub(z).ln().scale(-1.0);
        return (v.re, v.im);
    }
    if si.is_some_and(|k| k <= 0) {
        // z d/dz on the series is not needed: sum the rational function
        let k = -si.unwrap();
        let mut l: Vec<f64> = vec![0.0, 1.0]; // numerator coefficients of Li_0 = z/(1-z): z
        // Li_-n = A_n(z)/(1-z)^(n+1) with Eulerian polynomials A_n
        for n in 1..=k {
            let mut nl = vec![0.0; l.len() + 1];
            for (j, c) in l.iter().enumerate() {
                // z d/dz [c z^j (1-z)^-(n)] = c (j z^j (1-z) + n z^(j+1)) / (1-z)^(n+1)
                nl[j] += c * j as f64;
                nl[j + 1] += c * (n as f64 - j as f64);
            }
            l = nl;
        }
        let mut num = C::new(0.0, 0.0);
        let mut zp = C::new(1.0, 0.0);
        for c in &l {
            num = num.add(zp.scale(*c));
            zp = zp.mul(z);
        }
        let v = num.div(C::new(1.0, 0.0).sub(z).powi(k + 1));
        return (v.re, v.im);
    }
    if r <= 0.5 {
        let mut acc = C::new(0.0, 0.0);
        let mut zp = z;
        for k in 1..400 {
            let t = zp.scale(1.0 / (k as f64).powf(s));
            acc = acc.add(t);
            if t.abs() < 1e-18 * acc.abs().max(1e-300) {
                break;
            }
            zp = zp.mul(z);
        }
        return (acc.re, acc.im);
    }
    let Some(n) = si else { return nan };
    if r > 1.0 + 1e-12 {
        if n == 2 {
            // Li_2(z) = -pi^2/6 - log(-z)^2/2 - Li_2(1/z)
            let w = C::new(1.0, 0.0).div(z);
            let (a, b) = polylog_c(2.0, (w.re, w.im));
            let mut l = z.scale(-1.0).ln();
            if z.im == 0.0 {
                // on the cut z > 1: the value of -integral of log(1 - t)/t with the principal log
                l.im = PI;
            }
            let v = C::new(-PI * PI / 6.0 - a, -b).sub(l.mul(l).scale(0.5));
            return (v.re, v.im);
        }
        return nan;
    }
    // |log z| < 2 pi: Li_n(e^mu) = mu^(n-1)/(n-1)! (H_(n-1) - log(-mu)) + sum_(k != n-1) zeta(n-k) mu^k/k!
    let mu = z.ln();
    if mu.abs() < 1e-15 {
        return (zeta(n as f64), 0.0);
    }
    let zeta_at = |m: i64| -> f64 {
        if m == 1 {
            f64::NAN
        } else if m == 0 {
            -0.5
        } else if m > 1 {
            zeta(m as f64)
        } else if (-m) % 2 == 0 {
            0.0
        } else {
            // zeta(1 - 2j) = (-1)^j 2 (2j-1)! zeta(2j) / (2 pi)^(2j)
            let j = (1 - m) / 2;
            let mut v = 2.0 * zeta(2.0 * j as f64);
            for t in 1..2 * j {
                v *= t as f64 / (2.0 * PI);
            }
            v /= 2.0 * PI;
            if j % 2 == 1 { -v } else { v }
        }
    };
    let mut acc = C::new(0.0, 0.0);
    let mut mk = C::new(1.0, 0.0); // mu^k / k!
    for k in 0..200i64 {
        if k == n - 1 {
            let h: f64 = (1..n).map(|j| 1.0 / j as f64).sum();
            let t = mk.mul(C::new(h, 0.0).sub(mu.scale(-1.0).ln()));
            acc = acc.add(t);
        } else {
            let zk = zeta_at(n - k);
            let t = mk.scale(zk);
            acc = acc.add(t);
            if k > n + 2 && zk != 0.0 && t.abs() < 1e-18 {
                break;
            }
        }
        mk = mk.mul(mu).scale(1.0 / (k + 1) as f64);
    }
    (acc.re, acc.im)
}

// ---------- factorial and gamma ratios ----------

/// gamma(x + k)/gamma(x) = x(x + 1)...(x + k - 1) and
/// factorial(x + k)/factorial(x) = (x + 1)...(x + k), for a whole-number
/// offset k: the factorials cancel and only the k factors between them are
/// left, so factorial(10010)/factorial(10000) is a product of 10 numbers.
/// factorial(x) counts as gamma(x + 1), so the two can be mixed. Applies to
/// the factors of one product (not below it); None when nothing cancels.
pub fn ratios(e: &Expr) -> Option<Expr> {
    let Expr::Mul(fs) = e else { return None };
    // (index, gamma argument, exponent) of each factorial/gamma factor
    let mut gs: Vec<(usize, Expr, i128)> = Vec::new();
    for (i, f) in fs.iter().enumerate() {
        let (b, m) = match f {
            Expr::Pow(b, p) => match int_of(p) {
                Some(m) => (&**b, m),
                None => continue,
            },
            _ => (f, 1),
        };
        match b {
            Expr::Apply(g, a) if a.len() == 1 && g == "gamma" => gs.push((i, a[0].clone(), m)),
            Expr::Apply(g, a) if a.len() == 1 && g == "factorial" => {
                gs.push((i, add2(a[0].clone(), Expr::one()), m))
            }
            _ => {}
        }
    }
    for x in 0..gs.len() {
        for y in 0..gs.len() {
            let ((i, gi, mi), (j, gj, mj)) = (&gs[x], &gs[y]);
            if i == j || *mi != -*mj {
                continue;
            }
            // gamma(gi)^mi * gamma(gj)^(-mi) with gi = gj + k, k > 0
            let Some(k) = int_of(&crate::calc::expand(&sub(gi.clone(), gj.clone()))) else {
                continue;
            };
            if k <= 0 {
                continue;
            }
            let p = if let Some(g) = int_of(gj) {
                // gj(gj + 1)...(gj + k - 1) = (gj - 1 + 1)...(gj - 1 + k)
                if g < 1 || k > 1_000_000 || g.checked_add(k).is_none() {
                    continue;
                }
                Expr::Num(Number::from_bigint(crate::cas::range_product(
                    g - 1,
                    g - 1 + k,
                )))
            } else {
                if k > 64 {
                    continue;
                }
                mul((0..k).map(|t| add2(gj.clone(), int(t))).collect())
            };
            let mut rest: Vec<Expr> = fs
                .iter()
                .enumerate()
                .filter(|(t, _)| t != i && t != j)
                .map(|(_, f)| f.clone())
                .collect();
            rest.push(pow(p, int(*mi)));
            let r = mul(rest);
            // more pairs may cancel
            return Some(ratios(&r).unwrap_or(r));
        }
    }
    None
}

// ---------- derivatives ----------

/// d/dx of f(args), with the chain rule; None when there is no rule (zeta)
pub fn deriv(f: &str, args: &[Expr], x: &str) -> Option<Expr> {
    use crate::calc::deriv as d;
    let two_over_sqrt_pi = || div(int(2), sqrt(Expr::Const(Const::Pi)));
    Some(match f {
        // factorial(u) = gamma(u + 1)
        "factorial" => mul(vec![
            apply("factorial", args.to_vec()),
            apply("digamma", vec![add2(args[0].clone(), Expr::one())]),
            d(&args[0], x),
        ]),
        "gamma" => mul(vec![
            apply("gamma", args.to_vec()),
            apply("digamma", args.to_vec()),
            d(&args[0], x),
        ]),
        "digamma" => mul2(
            apply("polygamma", vec![Expr::one(), args[0].clone()]),
            d(&args[0], x),
        ),
        "polygamma" => mul2(
            apply(
                "polygamma",
                vec![add2(args[0].clone(), Expr::one()), args[1].clone()],
            ),
            d(&args[1], x),
        ),
        // harmonic(u) = digamma(u + 1) + eulergamma
        "harmonic" if args.len() == 1 => mul2(
            apply(
                "polygamma",
                vec![Expr::one(), add2(args[0].clone(), Expr::one())],
            ),
            d(&args[0], x),
        ),
        "harmonic" => return None,
        "heaviside" => mul2(apply("dirac", args.to_vec()), d(&args[0], x)),
        "sign" => mul(vec![int(2), apply("dirac", args.to_vec()), d(&args[0], x)]),
        "floor" | "ceil" => Expr::zero(),
        "dirac" => return None,
        "polylog" => {
            if args[0].contains_sym(x) {
                return None;
            }
            let lower = apply(
                "polylog",
                vec![sub(args[0].clone(), Expr::one()), args[1].clone()],
            );
            mul2(div(lower, args[1].clone()), d(&args[1], x))
        }
        "erf" | "erfc" | "erfi" => {
            let u2 = pow(args[0].clone(), int(2));
            let g = if f == "erfi" { exp(u2) } else { exp(neg(u2)) };
            let r = mul(vec![two_over_sqrt_pi(), g, d(&args[0], x)]);
            if f == "erfc" { neg(r) } else { r }
        }
        "airyai" | "airybi" => mul2(apply(&format!("{}prime", f), args.to_vec()), d(&args[0], x)),
        "expint" | "sinint" | "cosint" | "sinhint" | "coshint" => {
            let u = args[0].clone();
            let top = match f {
                "expint" => exp(u.clone()),
                "sinint" => func(crate::expr::Func::Sin, u.clone()),
                "cosint" => func(crate::expr::Func::Cos, u.clone()),
                "sinhint" => func(crate::expr::Func::Sinh, u.clone()),
                _ => func(crate::expr::Func::Cosh, u.clone()),
            };
            mul2(div(top, u), d(&args[0], x))
        }
        "logint" => div(
            d(&args[0], x),
            func(crate::expr::Func::Log, args[0].clone()),
        ),
        "fresnels" | "fresnelc" => {
            let arg = div(mul2(pi(), pow(args[0].clone(), int(2))), int(2));
            let g = func(
                if f == "fresnels" {
                    crate::expr::Func::Sin
                } else {
                    crate::expr::Func::Cos
                },
                arg,
            );
            mul2(g, d(&args[0], x))
        }
        "airyaiprime" | "airybiprime" => mul(vec![
            args[0].clone(),
            apply(f.trim_end_matches("prime"), args.to_vec()),
            d(&args[0], x),
        ]),
        "elliptick" | "elliptice" | "ellipticf" | "ellipticpi" => {
            return elliptic_deriv(f, args, x);
        }
        "sn" | "cn" | "dn" => {
            let (u, m) = (&args[0], &args[1]);
            if m.contains_sym(x) {
                return None;
            }
            let j = |g: &str| apply(g, args.to_vec());
            let r = match f {
                "sn" => mul2(j("cn"), j("dn")),
                "cn" => neg(mul2(j("sn"), j("dn"))),
                _ => neg(mul(vec![m.clone(), j("sn"), j("cn")])),
            };
            mul2(r, d(u, x))
        }
        "hyp0f1" | "hyp1f1" | "hyp2f1" => {
            let k = args.len();
            if args[..k - 1].iter().any(|p| p.contains_sym(x)) {
                return None;
            }
            // d/dz pFq(a; b; z) = (prod a)/(prod b) pFq(a + 1; b + 1; z + ...)
            let up: Vec<Expr> = args[..k - 1]
                .iter()
                .map(|p| add2(p.clone(), Expr::one()))
                .collect();
            let mut na = up;
            na.push(args[k - 1].clone());
            let top = mul(args[..k - 2].to_vec());
            mul(vec![
                div(top, args[k - 2].clone()),
                apply(f, na),
                d(&args[k - 1], x),
            ])
        }
        "lambertw" => {
            if args.len() == 2 && args[0].contains_sym(x) {
                return None;
            }
            let u = args.last().unwrap();
            let w = apply(f, args.to_vec());
            mul2(
                div(w.clone(), mul2(u.clone(), add2(Expr::one(), w))),
                d(u, x),
            )
        }
        "besselj" | "bessely" | "besseli" => {
            let (n, u) = (&args[0], &args[1]);
            if n.contains_sym(x) {
                return None;
            }
            let lo = apply(f, vec![sub(n.clone(), Expr::one()), u.clone()]);
            let hi = apply(f, vec![add2(n.clone(), Expr::one()), u.clone()]);
            let s = if f == "besseli" {
                add2(lo, hi)
            } else {
                sub(lo, hi)
            };
            mul2(div(s, int(2)), d(u, x))
        }
        _ => return None,
    })
}

/// Derivatives of the elliptic integrals in the amplitude phi and the parameter m
fn elliptic_deriv(f: &str, a: &[Expr], x: &str) -> Option<Expr> {
    use crate::calc::deriv as d;
    use crate::expr::Func;
    let m = a.last().unwrap();
    let dm = d(m, x);
    let one = Expr::one;
    let mm1 = || sub(one(), m.clone()); // 1 - m
    let k = || apply("elliptick", vec![m.clone()]);
    let e = || apply("elliptice", vec![m.clone()]);
    let mut out = vec![];
    match (f, a.len()) {
        ("elliptick", 1) => {
            // dK/dm = (E - (1 - m) K) / (2 m (1 - m))
            out.push(mul2(
                div(
                    sub(e(), mul2(mm1(), k())),
                    mul(vec![int(2), m.clone(), mm1()]),
                ),
                dm,
            ));
        }
        ("elliptice", 1) => out.push(mul2(div(sub(e(), k()), mul2(int(2), m.clone())), dm)),
        ("ellipticf" | "elliptice", 2) => {
            let phi = &a[0];
            let s = func(Func::Sin, phi.clone());
            let c = func(Func::Cos, phi.clone());
            // for m = 2, 1 - 2 sin^2 = cos(2 phi): sqrt(sin u) and sqrt(cos u) integrate to E(. | 2),
            // and this form differentiates back to them
            let delta = if m.num().is_some_and(|n| n.as_int() == Some(2)) {
                sqrt(crate::cas_cmd::reduce_pi_shift(&func(
                    Func::Cos,
                    crate::calc::expand(&mul2(int(2), phi.clone())),
                )))
            } else {
                sqrt(sub(one(), mul2(m.clone(), pow(s.clone(), int(2)))))
            };
            let ff = apply("ellipticf", a.to_vec());
            let ee = apply("elliptice", a.to_vec());
            if f == "ellipticf" {
                out.push(mul2(div(one(), delta.clone()), d(phi, x)));
                if !dm.is_zero() {
                    // dF/dm = E/(2m(1-m)) - F/(2m) - sin cos / (2 (1-m) delta)
                    let t = add(vec![
                        div(ee, mul(vec![int(2), m.clone(), mm1()])),
                        neg(div(ff, mul2(int(2), m.clone()))),
                        neg(div(mul2(s, c), mul(vec![int(2), mm1(), delta]))),
                    ]);
                    out.push(mul2(t, dm));
                }
            } else {
                out.push(mul2(delta, d(phi, x)));
                if !dm.is_zero() {
                    out.push(mul2(div(sub(ee, ff), mul2(int(2), m.clone())), dm));
                }
            }
        }
        ("ellipticpi", 3) => {
            let (n, phi) = (&a[0], &a[1]);
            if n.contains_sym(x) || m.contains_sym(x) {
                return None;
            }
            let s2 = pow(func(Func::Sin, phi.clone()), int(2));
            let den = mul2(
                sub(one(), mul2(n.clone(), s2.clone())),
                sqrt(sub(one(), mul2(m.clone(), s2))),
            );
            out.push(mul2(div(one(), den), d(phi, x)));
        }
        _ => return None,
    }
    Some(add(out))
}

// ---------- limits at infinity ----------

/// Limit of f(..., u) as u goes to +inf (sign 1) or -inf (sign -1):
/// Some(Some(value)), Some(None) for +inf, or None when unknown
pub fn at_infinity(f: &str, nargs: usize, sign: i32) -> Option<Option<Expr>> {
    Some(match (f, sign) {
        ("airybi" | "airybiprime", 1) => None,
        ("airyai" | "airyaiprime", 1) => Some(Expr::zero()),
        ("airyai" | "airybi", _) => Some(Expr::zero()),
        ("lambertw", 1) if nargs == 1 => None,
        ("erf", 1) => Some(Expr::one()),
        ("erf", _) => Some(Expr::int(-1)),
        ("erfc", 1) => Some(Expr::zero()),
        ("erfc", _) => Some(Expr::int(2)),
        ("zeta", 1) => Some(Expr::one()),
        ("heaviside", 1) => Some(Expr::one()),
        ("heaviside", _) => Some(Expr::zero()),
        ("sign", k) => Some(Expr::int(k as i128)),
        ("dirac", _) => Some(Expr::zero()),
        ("besselj" | "bessely", 1) => Some(Expr::zero()),
        ("sinint", k) => Some(mul(vec![Expr::int(k as i128), div(pi(), Expr::int(2))])),
        ("cosint", 1) => Some(Expr::zero()),
        ("expint", -1) => Some(Expr::zero()),
        ("fresnels" | "fresnelc", k) => Some(div(Expr::int(k as i128), Expr::int(2))),
        ("expint" | "logint" | "sinhint" | "coshint", 1) => None,
        ("factorial" | "gamma" | "digamma" | "harmonic" | "erfi" | "besseli", 1) => None,
        _ => return None,
    })
}

// ---------- numerics ----------

/// Numeric value; NaN where undefined
pub fn value(f: &str, a: &[f64]) -> f64 {
    match f {
        "factorial" => gamma(a[0] + 1.0),
        "binomial" => {
            let (n, k) = (a[0], a[1]);
            if k.fract() == 0.0 && k < 0.0 {
                0.0
            } else if n.fract() == 0.0 && k.fract() == 0.0 && n >= 0.0 && k > n {
                0.0
            } else {
                gamma(n + 1.0) / (gamma(k + 1.0) * gamma(n - k + 1.0))
            }
        }
        "gamma" => gamma(a[0]),
        "digamma" => digamma(a[0]),
        "harmonic" => {
            let x = a[0] + 1.0;
            if x <= 0.0 && x.fract() == 0.0 {
                return f64::NAN;
            }
            let r = if a.len() == 2 { a[1] } else { 1.0 };
            if r == 1.0 {
                digamma(x) + crate::expr::EULER_GAMMA
            } else if r >= 2.0 && r.fract() == 0.0 {
                // zeta(r) - (-1)^r polygamma(r - 1, x)/(r - 1)!
                let m = r as u32 - 1;
                let f = gamma(r);
                let sgn = if (m + 1) % 2 == 0 { 1.0 } else { -1.0 };
                zeta(r) - sgn * polygamma(m, x) / f
            } else {
                f64::NAN
            }
        }
        "polygamma" => {
            if a[0] == 0.0 {
                digamma(a[1])
            } else if a[0] >= 1.0 && a[0].fract() == 0.0 {
                polygamma(a[0] as u32, a[1])
            } else {
                f64::NAN
            }
        }
        "floor" => a[0].floor(),
        "ceil" => a[0].ceil(),
        "heaviside" => {
            if a[0] > 0.0 {
                1.0
            } else if a[0] < 0.0 {
                0.0
            } else {
                0.5
            }
        }
        "sign" => {
            if a[0] > 0.0 {
                1.0
            } else if a[0] < 0.0 {
                -1.0
            } else {
                0.0
            }
        }
        "dirac" => {
            if a[0] != 0.0 {
                0.0
            } else {
                f64::NAN
            }
        }
        "erf" => erf(a[0]),
        "erfc" => erfc(a[0]),
        "erfi" => erfi(a[0]),
        "zeta" => zeta(a[0]),
        "polylog" => {
            let (re, im) = polylog_c(a[0], (a[1], 0.0));
            if im.abs() <= 1e-14 * re.abs().max(1.0) {
                re
            } else {
                f64::NAN
            }
        }
        "besselj" | "bessely" | "besseli" => {
            if a[0].fract() != 0.0 && a[0].abs() <= 100.0 {
                return bessel_frac(f, a[0], a[1]);
            }
            if a[0].fract() != 0.0 || a[0].abs() > 1000.0 {
                return f64::NAN;
            }
            let n = a[0] as i32;
            match f {
                "besselj" => bessel_j(n, a[1]),
                "bessely" => bessel_y(n, a[1]),
                _ => bessel_i(n, a[1]),
            }
        }
        "airyai" => specfun::airy(a[0])[0],
        "airyaiprime" => specfun::airy(a[0])[1],
        "airybi" => specfun::airy(a[0])[2],
        "airybiprime" => specfun::airy(a[0])[3],
        "elliptick" => specfun::ellk(a[0]),
        "elliptice" if a.len() == 1 => specfun::elle(a[0]),
        "elliptice" => specfun::elle_inc(a[0], a[1]),
        "ellipticf" => specfun::ellf(a[0], a[1]),
        "ellipticpi" if a.len() == 2 => specfun::ellpi(a[0], a[1]),
        "ellipticpi" => specfun::ellpi_inc(a[0], a[1], a[2]),
        "sn" => specfun::jacobi(a[0], a[1])[0],
        "cn" => specfun::jacobi(a[0], a[1])[1],
        "dn" => specfun::jacobi(a[0], a[1])[2],
        "hyp0f1" => specfun::hyp0f1(a[0], a[1]),
        "hyp1f1" => specfun::hyp1f1(a[0], a[1], a[2]),
        "hyp2f1" => specfun::hyp2f1(a[0], a[1], a[2], a[3]),
        "expint" => specfun::ei(a[0]),
        "sinint" => specfun::sici(a[0])[0],
        "cosint" => specfun::sici(a[0])[1],
        "sinhint" => {
            let x = a[0];
            if x == 0.0 {
                0.0
            } else {
                (specfun::ei(x) - specfun::ei(-x)) / 2.0
            }
        }
        "coshint" => {
            if a[0] > 0.0 {
                (specfun::ei(a[0]) + specfun::ei(-a[0])) / 2.0
            } else {
                f64::NAN
            }
        }
        "logint" => {
            if a[0] > 0.0 && a[0] != 1.0 {
                specfun::ei(a[0].ln())
            } else if a[0] == 0.0 {
                0.0
            } else {
                f64::NAN
            }
        }
        "fresnels" => specfun::fresnel(a[0])[0],
        "fresnelc" => specfun::fresnel(a[0])[1],
        "lambertw" if a.len() == 1 => specfun::lambertw(0, a[0]),
        "lambertw" => {
            if a[0].fract() == 0.0 {
                specfun::lambertw(a[0] as i32, a[1])
            } else {
                f64::NAN
            }
        }
        _ => f64::NAN,
    }
}

#[allow(clippy::excessive_precision)]
pub fn gamma(x: f64) -> f64 {
    if x <= 0.0 && x.fract() == 0.0 {
        return f64::NAN;
    }
    if x < 0.5 {
        return PI / ((PI * x).sin() * gamma(1.0 - x));
    }
    if x.fract() == 0.0 && x <= 171.0 {
        return (1..x as u64).fold(1.0, |acc, k| acc * k as f64);
    }
    const G: f64 = 7.0;
    const C: [f64; 9] = [
        0.99999999999980993,
        676.5203681218851,
        -1259.1392167224028,
        771.32342877765313,
        -176.61502916214059,
        12.507343278686905,
        -0.13857109526572012,
        9.9843695780195716e-6,
        1.5056327351493116e-7,
    ];
    let x = x - 1.0;
    let mut a = C[0];
    let t = x + G + 0.5;
    for (i, c) in C.iter().enumerate().skip(1) {
        a += c / (x + i as f64);
    }
    // t^(x+0.5) e^-t, split to delay overflow
    let p = t.powf((x + 0.5) / 2.0);
    (2.0 * PI).sqrt() * p * (p * (-t).exp()) * a
}

pub fn digamma(x: f64) -> f64 {
    if !x.is_finite() || (x <= 0.0 && x.fract() == 0.0) {
        return f64::NAN;
    }
    let (mut x, mut r) = (x, 0.0);
    if x < -1e5 {
        // reflection: psi(1 - x) - psi(x) = pi cot(pi x)
        return digamma(1.0 - x) - PI / (PI * x).tan();
    }
    while x < 10.0 {
        r -= 1.0 / x;
        x += 1.0;
    }
    let x2 = 1.0 / (x * x);
    // asymptotic series with Bernoulli numbers
    let s = x2
        * (1.0 / 12.0
            - x2 * (1.0 / 120.0
                - x2 * (1.0 / 252.0
                    - x2 * (1.0 / 240.0
                        - x2 * (1.0 / 132.0 - x2 * (691.0 / 32760.0 - x2 / 12.0))))));
    r + x.ln() - 0.5 / x - s
}

pub fn polygamma(n: u32, x: f64) -> f64 {
    if !x.is_finite() || (x <= 0.0 && x.fract() == 0.0) || n > 60 {
        return f64::NAN;
    }
    let fact = |k: u32| (1..=k).fold(1.0f64, |a, j| a * j as f64);
    let sign = if n % 2 == 1 { 1.0 } else { -1.0 }; // (-1)^(n+1)
    let (mut x, mut r) = (x, 0.0);
    let nf = fact(n);
    while x < 20.0 + n as f64 {
        r += sign * nf / x.powi(n as i32 + 1);
        x += 1.0;
    }
    // (-1)^(n+1) [ (n-1)!/x^n + n!/(2 x^(n+1)) + sum B_2k (2k+n-1)! / ((2k)! x^(2k+n)) ]
    let b2k = [
        1.0 / 6.0,
        -1.0 / 30.0,
        1.0 / 42.0,
        -1.0 / 30.0,
        5.0 / 66.0,
        -691.0 / 2730.0,
        7.0 / 6.0,
    ];
    let mut s = fact(n - 1) / x.powi(n as i32) + nf / (2.0 * x.powi(n as i32 + 1));
    for (k, b) in b2k.iter().enumerate() {
        let k = k as u32 + 1;
        s += b * fact(2 * k + n - 1) / (fact(2 * k) * x.powi((2 * k + n) as i32));
    }
    r + sign * s
}

pub fn erf(x: f64) -> f64 {
    if x.is_nan() {
        return f64::NAN;
    }
    if x.abs() >= 3.0 {
        return x.signum() * (1.0 - erfc(x.abs()));
    }
    // 2/sqrt(pi) e^(-x^2) sum 2^n x^(2n+1) / (1*3*...*(2n+1)): positive terms
    let (mut t, mut s) = (x, x);
    let x2 = x * x;
    for n in 1..200 {
        t *= 2.0 * x2 / (2 * n + 1) as f64;
        s += t;
        if t.abs() < 1e-17 * s.abs() {
            break;
        }
    }
    2.0 / PI.sqrt() * (-x2).exp() * s
}

pub fn erfc(x: f64) -> f64 {
    if x.is_nan() {
        return f64::NAN;
    }
    if x < 2.0 {
        return 1.0 - erf(x);
    }
    if x > 27.0 {
        return 0.0;
    }
    // continued fraction x + (1/2)/(x + 1/(x + (3/2)/(x + ...)))
    let mut t = x;
    for k in (1..=300).rev() {
        t = x + (k as f64 / 2.0) / t;
    }
    (-x * x).exp() / (PI.sqrt() * t)
}

pub fn erfi(x: f64) -> f64 {
    // 2/sqrt(pi) sum x^(2n+1) / (n! (2n+1))
    let x2 = x * x;
    let (mut p, mut s) = (x, x);
    for n in 1..500 {
        p *= x2 / n as f64;
        let t = p / (2 * n + 1) as f64;
        s += t;
        if t.abs() < 1e-17 * s.abs() {
            break;
        }
    }
    2.0 / PI.sqrt() * s
}

pub fn zeta(s: f64) -> f64 {
    if s == 1.0 || s.is_nan() {
        return f64::NAN;
    }
    if s < 0.5 {
        if s.fract() == 0.0 && (s as i64) % 2 == 0 {
            return 0.0; // trivial zeros
        }
        // functional equation
        return 2f64.powf(s)
            * PI.powf(s - 1.0)
            * (PI * s / 2.0).sin()
            * gamma(1.0 - s)
            * zeta(1.0 - s);
    }
    if s > 60.0 {
        return 1.0 + 2f64.powf(-s) + 3f64.powf(-s);
    }
    // Borwein's algorithm on the alternating series
    let n = 50usize;
    let mut d = vec![0.0f64; n + 1];
    let mut term = 1.0f64;
    let mut acc = 1.0f64;
    d[0] = 1.0;
    for i in 1..=n {
        let (nf, i_f) = (n as f64, i as f64);
        term *= (nf + i_f - 1.0) * 4.0 * (nf - i_f + 1.0) / ((2.0 * i_f) * (2.0 * i_f - 1.0));
        acc += term;
        d[i] = acc;
    }
    let mut sum = 0.0;
    for k in 0..n {
        let sgn = if k % 2 == 0 { 1.0 } else { -1.0 };
        sum += sgn * (d[k] - d[n]) / ((k + 1) as f64).powf(s);
    }
    -sum / (d[n] * (1.0 - 2f64.powf(1.0 - s)))
}

/// J_n(x) by its power series when that has no cancellation, else by the
/// trapezoid rule on Bessel's integral (exponentially accurate on a full period)
/// J, Y and I of a fractional order nu for x > 0: the power series, and Hankel's
/// asymptotic expansion for large x; Y = (J_nu cos(nu pi) - J_-nu)/sin(nu pi)
fn bessel_frac(f: &str, nu: f64, x: f64) -> f64 {
    if !(x > 0.0) {
        return f64::NAN;
    }
    fn series(nu: f64, x: f64, sign: f64) -> f64 {
        let h = x / 2.0;
        // first term (x/2)^nu / Gamma(nu + 1), by logs where Gamma is large
        let g = gamma(nu + 1.0);
        let mut t = h.powf(nu) / g;
        if !t.is_finite() {
            return f64::NAN;
        }
        let mut s = t;
        for k in 1..500 {
            t *= sign * h * h / (k as f64 * (k as f64 + nu));
            s += t;
            if t.abs() <= 1e-17 * s.abs() {
                break;
            }
        }
        s
    }
    fn hankel(nu: f64, x: f64) -> (f64, f64) {
        // P and Q of Hankel's expansion
        let mu = 4.0 * nu * nu;
        let (mut p, mut q) = (1.0, 0.0);
        let mut term = 1.0;
        let mut k = 1;
        loop {
            let a = (mu - ((2 * k - 1) * (2 * k - 1)) as f64) / (k as f64 * 8.0 * x);
            let nt = term * a;
            if nt.abs() > term.abs() || k > 60 {
                break;
            }
            term = nt;
            if k % 2 == 1 {
                q += if (k / 2) % 2 == 0 { term } else { -term };
            } else {
                p += if (k / 2) % 2 == 1 { -term } else { term };
            }
            if term.abs() < 1e-17 {
                break;
            }
            k += 1;
        }
        let chi = x - (nu / 2.0 + 0.25) * std::f64::consts::PI;
        let c = (2.0 / (std::f64::consts::PI * x)).sqrt();
        (
            c * (p * chi.cos() - q * chi.sin()),
            c * (p * chi.sin() + q * chi.cos()),
        )
    }
    let big = x > 25.0 + nu.abs() * nu.abs();
    match f {
        "besseli" => series(nu, x, 1.0),
        "besselj" => {
            if big {
                hankel(nu, x).0
            } else {
                series(nu, x, -1.0)
            }
        }
        _ => {
            if big {
                hankel(nu, x).1
            } else {
                let s = (nu * std::f64::consts::PI).sin();
                (series(nu, x, -1.0) * (nu * std::f64::consts::PI).cos() - series(-nu, x, -1.0)) / s
            }
        }
    }
}

pub fn bessel_j(n: i32, x: f64) -> f64 {
    if !x.is_finite() {
        return if x.is_nan() { f64::NAN } else { 0.0 };
    }
    if n < 0 {
        let v = bessel_j(-n, x);
        return if n % 2 == 0 { v } else { -v };
    }
    let h = x / 2.0;
    if h * h < (n + 1) as f64 || x.abs() < 1.0 {
        let mut t = h.powi(n) / (1..=n).fold(1.0f64, |a, k| a * k as f64);
        let mut s = t;
        for k in 1..300 {
            t *= -h * h / (k as f64 * (k + n) as f64);
            s += t;
            if t.abs() < 1e-17 * s.abs().max(1e-300) {
                break;
            }
        }
        return s;
    }
    let m = 2 * (x.abs().ceil() as usize + n as usize) + 64;
    let mut s = 0.0;
    for j in 0..m {
        let t = 2.0 * PI * j as f64 / m as f64;
        s += (n as f64 * t - x * t.sin()).cos();
    }
    s / m as f64
}

/// Y_n(x), x > 0, from its integral representation
pub fn bessel_y(n: i32, x: f64) -> f64 {
    if x.is_nan() || x <= 0.0 {
        return f64::NAN;
    }
    if x.is_infinite() {
        return 0.0;
    }
    if n < 0 {
        let v = bessel_y(-n, x);
        return if n % 2 == 0 { v } else { -v };
    }
    let nf = n as f64;
    let a = crate::cas::quad(&|t: f64| (x * t.sin() - nf * t).sin(), 0.0, PI).unwrap_or(f64::NAN);
    // upper limit where e^(nt - x sinh t) is negligible
    let mut top = 1.0;
    while nf * top - x * top.sinh() > -50.0 && top < 50.0 {
        top += 0.5;
    }
    let sg = if n % 2 == 0 { 1.0 } else { -1.0 };
    let b = crate::cas::quad(
        &|t: f64| (nf * t - x * t.sinh()).exp() + sg * (-nf * t - x * t.sinh()).exp(),
        0.0,
        top,
    )
    .unwrap_or(f64::NAN);
    (a - b) / PI
}

/// I_n(x) by its power series (all terms positive)
pub fn bessel_i(n: i32, x: f64) -> f64 {
    let n = n.abs();
    if !x.is_finite() {
        return f64::NAN;
    }
    if x < 0.0 {
        let v = bessel_i(n, -x);
        return if n % 2 == 0 { v } else { -v };
    }
    if x > 700.0 {
        return f64::INFINITY;
    }
    let h = x / 2.0;
    // work in logs for the first term so large n and x don't overflow early
    let lf: f64 = (1..=n).map(|k| (k as f64).ln()).sum();
    let mut t = if x == 0.0 {
        if n == 0 { 1.0 } else { 0.0 }
    } else {
        (n as f64 * h.ln() - lf).exp()
    };
    let mut s = t;
    for k in 1..2000 {
        t *= h * h / (k as f64 * (k + n) as f64);
        s += t;
        if t < 1e-17 * s && k as f64 > h {
            break;
        }
    }
    s
}

// ---------- orthogonal polynomials ----------

/// legendre, hermite (physicists'), laguerre, chebyshev (first kind, T) and
/// chebyshevu (second kind) of degree n in x, from their three-term recurrences
pub fn orthopoly(kind: &str, n: usize, x: &Expr) -> Option<Expr> {
    let xv = x.clone();
    let (p0, p1) = match kind {
        "legendre" | "chebyshev" => (Expr::one(), xv.clone()),
        "hermite" | "chebyshevu" => (Expr::one(), mul2(int(2), xv.clone())),
        "laguerre" => (Expr::one(), sub(Expr::one(), xv.clone())),
        _ => return None,
    };
    if n == 0 {
        return Some(p0);
    }
    let (mut a, mut b) = (p0, p1);
    for k in 1..n {
        let kk = k as i128;
        let next = match kind {
            // (k+1) P_{k+1} = (2k+1) x P_k - k P_{k-1}
            "legendre" => div(
                sub(
                    mul(vec![int(2 * kk + 1), xv.clone(), b.clone()]),
                    mul2(int(kk), a.clone()),
                ),
                int(kk + 1),
            ),
            // H_{k+1} = 2x H_k - 2k H_{k-1}
            "hermite" => sub(
                mul(vec![int(2), xv.clone(), b.clone()]),
                mul2(int(2 * kk), a.clone()),
            ),
            // (k+1) L_{k+1} = (2k+1-x) L_k - k L_{k-1}
            "laguerre" => div(
                sub(
                    mul2(sub(int(2 * kk + 1), xv.clone()), b.clone()),
                    mul2(int(kk), a.clone()),
                ),
                int(kk + 1),
            ),
            // T_{k+1} = 2x T_k - T_{k-1}, same for U
            _ => sub(mul(vec![int(2), xv.clone(), b.clone()]), a.clone()),
        };
        a = b;
        b = crate::calc::expand(&next);
    }
    Some(crate::calc::expand(&b))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn close(a: f64, b: f64, tol: f64) -> bool {
        (a - b).abs() <= tol * b.abs().max(1e-300) || (a - b).abs() < 1e-300
    }

    #[test]
    #[allow(clippy::approx_constant)] // digamma(1) = -EULER_GAMMA, written out as a literal
    fn values() {
        assert!(close(gamma(0.5), PI.sqrt(), 1e-14));
        assert!(close(gamma(4.5), 11.631_728_396_567_45, 1e-13));
        assert!(close(gamma(-1.5), 2.363_271_801_207_355, 1e-13));
        assert!(close(digamma(1.0), -crate::expr::EULER_GAMMA, 1e-14));
        assert!(close(polygamma(1, 1.0), PI * PI / 6.0, 1e-13));
        assert!(close(erf(0.5), 0.5204998778130465, 1e-14));
        assert!(close(erf(2.5), 0.999_593_047_982_555, 1e-15));
        assert!(close(erfc(3.0), 2.209049699858544e-5, 1e-12));
        assert!(close(erfc(5.0), 1.537_459_794_428_035e-12, 1e-11));
        assert!(close(erfi(1.0), 1.650_425_758_797_543, 1e-14));
        assert!(close(zeta(3.0), 1.2020569031595942, 1e-14));
        assert!(close(zeta(0.5), -1.4603545088095868, 1e-13));
        assert!(close(zeta(-1.0), -1.0 / 12.0, 1e-13));
        assert!(bessel_j(0, 2.404825557695773).abs() < 1e-14);
        assert!(close(bessel_j(1, 1.0), 0.44005058574493355, 1e-14));
        assert!(close(bessel_j(0, 30.0), -0.0863679835810403, 1e-12));
        assert!(close(bessel_j(5, 1.0), 2.497_577_302_112_34e-4, 1e-13));
        assert!(close(bessel_y(0, 1.0), 0.08825696421567697, 1e-10));
        assert!(close(bessel_y(2, 3.0), -0.16040039348492377, 1e-10));
        assert!(close(bessel_i(1, 2.0), 1.590_636_854_637_329, 1e-14));
    }

    #[test]
    fn bernoulli_numbers() {
        let b = bernoulli(12);
        assert_eq!(b[1], Number::rat(-1, 2).unwrap());
        assert_eq!(b[2], Number::rat(1, 6).unwrap());
        assert_eq!(b[12], Number::rat(-691, 2730).unwrap());
    }
}

/// Bessel functions of half-integer order n + 1/2 are elementary:
/// besselj(1/2, z) = sqrt(2/(pi z)) sin z, besselj(-1/2, z) = sqrt(2/(pi z)) cos z,
/// bessely(1/2, z) = -sqrt(2/(pi z)) cos z, bessely(-1/2, z) = sqrt(2/(pi z)) sin z,
/// besseli(1/2, z) = sqrt(2/(pi z)) sinh z, besseli(-1/2, z) = sqrt(2/(pi z)) cosh z,
/// and the others follow from the recurrence Z(v+1) = (2v/z) Z(v) - Z(v-1)
/// (for besseli, I(v+1) = I(v-1) - (2v/z) I(v)). Orders up to 21/2.
pub fn half_bessel(f: &str, args: &[Expr]) -> Option<Expr> {
    if !matches!(f, "besselj" | "bessely" | "besseli") || args.len() != 2 {
        return None;
    }
    let nu = args[0].num().filter(|n| n.is_exact())?;
    let twice = nu.mul(Number::int(2)).as_int()?;
    if twice % 2 == 0 || twice.abs() > 21 {
        return None;
    }
    let z = args[1].clone();
    if z.num().is_some_and(|n| !n.is_exact()) {
        return None;
    }
    use crate::expr::Func;
    let s = div(
        sqrt(Expr::int(2)),
        mul2(sqrt(Expr::Const(Const::Pi)), sqrt(z.clone())),
    );
    let fz = |g: Func| mul2(s.clone(), func(g, z.clone()));
    // values at -1/2 and 1/2
    let (mut lo, mut hi) = match f {
        "besselj" => (fz(Func::Cos), fz(Func::Sin)),
        "bessely" => (fz(Func::Sin), neg(fz(Func::Cos))),
        _ => (fz(Func::Cosh), fz(Func::Sinh)),
    };
    let sign = if f == "besseli" { -1 } else { 1 };
    // 2v/z * Z(v), with v = k/2
    let step = |k: i128, zv: &Expr| {
        mul(vec![
            Expr::int(k),
            pow(z.clone(), Expr::int(-1)),
            zv.clone(),
        ])
    };
    let r = if twice > 0 {
        // up from (lo, hi) = (Z(-1/2), Z(1/2)): Z(v+1) = (2v/z) Z(v) - Z(v-1)
        let mut k = 1; // hi = Z(k/2)
        while k < twice {
            let next = if sign == 1 {
                sub(step(k, &hi), lo.clone())
            } else {
                sub(lo.clone(), step(k, &hi))
            };
            lo = hi;
            hi = next;
            k += 2;
        }
        hi
    } else {
        // down: Z(v-1) = (2v/z) Z(v) - Z(v+1), for besseli Z(v-1) = Z(v+1) + (2v/z) Z(v)
        let mut k = -1; // lo = Z(k/2), hi = Z(k/2 + 1)
        while k > twice {
            let next = if sign == 1 {
                sub(step(k, &lo), hi.clone())
            } else {
                add2(hi.clone(), step(k, &lo))
            };
            hi = lo;
            lo = next;
            k -= 2;
        }
        lo
    };
    Some(crate::calc::simplify(&r))
}
