//! Antiderivatives by recognized shape, tried after the general methods of
//! [`crate::cas::antiderivative`]:
//!
//! * sqrt(c + c sin u), a half angle in disguise;
//! * powers of x + sqrt(x^2 + c), rational after t = x + sqrt(x^2 + c);
//! * integrands with atan(x) and powers of 1 + x^2, by x = tan(t);
//! * two square roots of quadratics a - b x^2 (elliptic F and E of asin), 1/sqrt(a + b x^4)
//!   and 1/sqrt(1 - x^3) (elliptic F);
//! * half-integer powers of sin or cos, reduced by two at a time to the elliptic cases;
//! * 1/(A x^2 + C)^n with letters, reduced one power at a time;
//! * combinations of Bessel functions that are the derivative of one of them.
//!
//! Answers of the rules that guess a form are checked by differentiation at sample points.

use crate::build::*;
use crate::calc::{self, deriv, simplify, subst};
use crate::cas;
use crate::expr::{Expr, Func};
use crate::numeric;
use Expr::*;

const T: &str = "\u{1d464}"; // a name the user can't type

type Integ<'a> = &'a dyn Fn(&Expr, &str) -> Option<Expr>;

fn int(n: i128) -> Expr {
    Expr::int(n)
}

fn is_x(e: &Expr, x: &str) -> bool {
    matches!(e, Sym(s) if s == x)
}

fn factors(e: &Expr) -> Vec<Expr> {
    match e {
        Mul(v) => v.clone(),
        o => vec![o.clone()],
    }
}

/// (a, b) when u = a x + b
fn linear(u: &Expr, x: &str) -> Option<(Expr, Expr)> {
    let c = cas::poly_coeffs(&calc::expand(u), x)?;
    if c.len() != 2 || cas::is_zero(&c[1]) {
        return None;
    }
    Some((c[1].clone(), c[0].clone()))
}

/// 2 p when p is a number with 2 p a whole number
fn twice(p: &Expr) -> Option<i128> {
    p.num()?;
    let v = 2.0 * numeric::value(p);
    (v.is_finite() && (v - v.round()).abs() < 1e-12 && v.abs() < 60.0).then_some(v.round() as i128)
}

fn num(e: &Expr) -> Option<f64> {
    if !e.symbols().is_empty() {
        return None;
    }
    let v = numeric::value(e);
    v.is_finite().then_some(v)
}

/// every occurrence of `from` in e replaced by `to`
fn replace(e: &Expr, from: &Expr, to: &Expr) -> Expr {
    if e == from {
        return to.clone();
    }
    e.map_children(&mut |c| replace(c, from, to))
}

/// F' = f at sample points (f without letters)
fn checked(f: &Expr, big_f: &Expr, x: &str) -> bool {
    if f.symbols().iter().any(|s| s != x) {
        return false;
    }
    let d = deriv(big_f, x);
    let (cd, cf) = (numeric::compile(&d, &[x]), numeric::compile(f, &[x]));
    let mut good = 0;
    for v in [0.31, 0.57, -0.43, 0.73, -0.21, 1.37, 1.9, 2.6, 0.11] {
        let (p, q) = (numeric::run(&cd, &[v]), numeric::run(&cf, &[v]));
        if !p.is_finite() || !q.is_finite() {
            continue;
        }
        if (p - q).abs() > 1e-7 * (1.0 + q.abs()) {
            return false;
        }
        good += 1;
    }
    good >= 3
}

pub fn shapes(e: &Expr, x: &str, integ: Integ) -> Option<Expr> {
    let (c, v): (Vec<Expr>, Vec<Expr>) = factors(e).into_iter().partition(|f| !f.contains_sym(x));
    let f = mul(v.clone());
    let r = half_angle_sin(&v, x)
        .or_else(|| elliptic_quadratics(&v, x))
        .or_else(|| elliptic_quartic(&v, x))
        .or_else(|| elliptic_cubic(&v, x))
        .or_else(|| half_powers(&v, x))
        .or_else(|| quadratic_power(&v, x, integ))
        .or_else(|| bessel_derivative(&f, x))
        .or_else(|| nested_root(&f, x, integ))
        .or_else(|| atan_sub(&f, x, integ))?;
    Some(mul2(mul(c), r))
}

/// sqrt(c0 + c1 sin(u)) with c0 = +-c1: -2 c1 cos(u)/(b sqrt(c0 + c1 sin(u)))
fn half_angle_sin(v: &[Expr], x: &str) -> Option<Expr> {
    let [f] = v else { return None };
    let Pow(base, p) = f else { return None };
    if twice(p) != Some(1) {
        return None;
    }
    let Add(t) = &**base else { return None };
    if t.len() != 2 {
        return None;
    }
    for (c0, ct) in [(&t[0], &t[1]), (&t[1], &t[0])] {
        if c0.contains_sym(x) {
            continue;
        }
        let (c1, su): (Vec<Expr>, Vec<Expr>) =
            factors(ct).into_iter().partition(|g| !g.contains_sym(x));
        let c1 = mul(c1);
        let [Func(Func::Sin, u)] = &su[..] else {
            continue;
        };
        let Some((b, _)) = linear(u, x) else { continue };
        if cas::is_zero(&simplify(&sub(c0.clone(), c1.clone())))
            || cas::is_zero(&simplify(&add2(c0.clone(), c1.clone())))
        {
            return Some(div(
                mul(vec![int(-2), c1, func(Func::Cos, (**u).clone())]),
                mul2(b, f.clone()),
            ));
        }
    }
    None
}

/// (c0, c2) of a base c0 + c2 x^2 made of numbers, c0 > 0
fn even_quadratic(b: &Expr, x: &str) -> Option<(Expr, Expr)> {
    let c = cas::poly_coeffs(&calc::expand(b), x)?;
    if c.len() != 3 || !cas::is_zero(&c[1]) || num(&c[0])? <= 0.0 {
        return None;
    }
    num(&c[2])?;
    Some((c[0].clone(), c[2].clone()))
}

/// 1/(sqrt(a1 - b1 x^2) sqrt(a2 - b2 x^2)) and sqrt(a2 - b2 x^2)/sqrt(a1 - b1 x^2): with
/// k_i = b_i/a_i and phi = asin(sqrt(k1) x) these are F(phi | k2/k1) and E(phi | k2/k1)
fn elliptic_quadratics(v: &[Expr], x: &str) -> Option<Expr> {
    let [p, q] = v else { return None };
    for (first, second) in [(p, q), (q, p)] {
        let (Pow(b1, e1), Pow(b2, e2)) = (first, second) else {
            continue;
        };
        if twice(e1) != Some(-1) {
            continue;
        }
        let e2 = twice(e2)?;
        if e2 != 1 && e2 != -1 {
            continue;
        }
        let ((a1, c1), (a2, c2)) = (even_quadratic(b1, x)?, even_quadratic(b2, x)?);
        let k1 = simplify(&neg(div(c1, a1.clone())));
        let k2 = simplify(&neg(div(c2, a2.clone())));
        let (k1v, k2v) = (num(&k1)?, num(&k2)?);
        // the root that reaches zero first is the one under asin
        if k1v <= 0.0 || (e2 == -1 && k2v > k1v) {
            continue;
        }
        let m = simplify(&div(k2, k1.clone()));
        let phi = func(Func::Asin, mul2(sqrt(k1.clone()), Expr::sym(x)));
        let name = if e2 == 1 { "elliptice" } else { "ellipticf" };
        let scale = if e2 == 1 {
            div(sqrt(a2), mul2(sqrt(a1), sqrt(k1)))
        } else {
            div(int(1), mul(vec![sqrt(a1), sqrt(a2), sqrt(k1)]))
        };
        return Some(mul2(
            simplify(&scale),
            crate::special::apply(name, vec![phi, m]),
        ));
    }
    None
}

/// 1/sqrt(a + b x^4), a and b positive: with s = (b/a)^(1/4) x it is F(2 atan(s) | 1/2)/(2 (a^3 b)^(1/4)) ... a^(1/2) (b/a)^(1/4)
fn elliptic_quartic(v: &[Expr], x: &str) -> Option<Expr> {
    let [Pow(b, p)] = v else { return None };
    if twice(p) != Some(-1) {
        return None;
    }
    let c = cas::poly_coeffs(&calc::expand(b), x)?;
    if c.len() != 5 || !c[1..4].iter().all(cas::is_zero) || num(&c[0])? <= 0.0 || num(&c[4])? <= 0.0
    {
        return None;
    }
    let k = simplify(&pow(div(c[4].clone(), c[0].clone()), rat(1, 4)));
    let s = mul2(k.clone(), Expr::sym(x));
    let phi = mul2(int(2), func(Func::Atan, s));
    let r = div(
        crate::special::apply("ellipticf", vec![phi, rat(1, 2)]),
        mul(vec![int(2), k, sqrt(c[0].clone())]),
    );
    Some(simplify(&r))
}

/// 1/sqrt(1 - x^3) and 1/sqrt(1 + x^3)
fn elliptic_cubic(v: &[Expr], x: &str) -> Option<Expr> {
    let [f @ Pow(b, p)] = v else { return None };
    if twice(p) != Some(-1) {
        return None;
    }
    let c = cas::poly_coeffs(&calc::expand(b), x)?;
    if c.len() != 4 || !c[0].is_one() || !cas::is_zero(&c[1]) || !cas::is_zero(&c[2]) {
        return None;
    }
    let s = num(&c[3])?;
    if s.abs() != 1.0 {
        return None;
    }
    // y = x for 1 - x^3 and y = -x for 1 + x^3
    let y = if s < 0.0 {
        Expr::sym(x)
    } else {
        neg(Expr::sym(x))
    };
    let r3 = sqrt(int(3));
    let arg = div(
        add(vec![r3.clone(), int(-1), y.clone()]),
        add(vec![r3.clone(), int(1), neg(y)]),
    );
    let m = div(add2(int(2), r3.clone()), int(4));
    let big = mul2(
        pow(int(3), rat(-1, 4)),
        crate::special::apply("ellipticf", vec![func(Func::Acos, arg), m]),
    );
    for cand in [neg(big.clone()), big] {
        if checked(f, &cand, x) {
            return Some(cand);
        }
    }
    None
}

/// sin(u)^m cos(u)^n with one exponent a half integer and the other an even whole number >= 0
fn half_powers(v: &[Expr], x: &str) -> Option<Expr> {
    let mut exps: [Option<i128>; 2] = [None, None]; // twice the exponents of sin and cos
    let mut arg: Option<Expr> = None;
    for f in v {
        let (b, p) = match f {
            Pow(b, p) => ((**b).clone(), twice(p)?),
            o => (o.clone(), 2),
        };
        let Func(h @ (Func::Sin | Func::Cos), u) = &b else {
            return None;
        };
        if arg.as_ref().is_some_and(|a| a != &**u) {
            return None;
        }
        arg = Some((**u).clone());
        let i = if *h == Func::Sin { 0 } else { 1 };
        if exps[i].is_some() {
            return None;
        }
        exps[i] = Some(p);
    }
    let u = arg?;
    let (c, _) = linear(&u, x)?;
    let (m2, n2) = (exps[0].unwrap_or(0), exps[1].unwrap_or(0));
    // which is the half power, and the even power of the other one
    let (h, q2, even) = if m2 % 2 != 0 && n2 % 4 == 0 && n2 >= 0 {
        (Func::Sin, m2, n2 / 4)
    } else if n2 % 2 != 0 && m2 % 4 == 0 && m2 >= 0 {
        (Func::Cos, n2, m2 / 4)
    } else {
        return None;
    };
    if q2.abs() == 1 && even == 0 {
        return None; // the base cases belong to the elliptic rule
    }
    // (1 - h^2)^even = sum of binomial(even, j) (-1)^j h^(2 j)
    let mut terms = vec![];
    let mut coef: i128 = 1;
    for j in 0..=even {
        let part = half_power(h, &u, &c, q2 + 4 * j, x)?;
        terms.push(mul2(int(if j % 2 == 0 { coef } else { -coef }), part));
        coef = coef * (even - j) / (j + 1);
    }
    Some(simplify(&add(terms)))
}

/// the integral of h(u)^(q2/2), h = sin or cos, by raising or lowering the power by 2
fn half_power(h: Func, u: &Expr, c: &Expr, q2: i128, x: &str) -> Option<Expr> {
    let hp = |k2: i128| pow(func(h, u.clone()), rat(k2, 2));
    let other = func(
        if h == Func::Sin { Func::Cos } else { Func::Sin },
        u.clone(),
    );
    let sg = if h == Func::Sin { -1 } else { 1 };
    if q2.abs() == 1 {
        return crate::intmore::special(&hp(q2), x);
    }
    if q2 > 1 {
        // q I(q) = sg h^(q-1) other / c + (q - 1) I(q - 2)
        let rest = half_power(h, u, c, q2 - 4, x)?;
        let lead = div(mul(vec![int(sg), hp(q2 - 2), other]), c.clone());
        return Some(div(add2(lead, mul2(rat(q2 - 2, 2), rest)), rat(q2, 2)));
    }
    // (q + 1) I(q) = -sg h^(q+1) other / c + (q + 2) I(q + 2)
    let rest = half_power(h, u, c, q2 + 4, x)?;
    let lead = div(mul(vec![int(-sg), hp(q2 + 2), other]), c.clone());
    Some(div(add2(lead, mul2(rat(q2 + 4, 2), rest)), rat(q2 + 2, 2)))
}

/// 1/(A x^2 + C)^n with letters in A or C, n >= 2:
/// x/(2 C (n-1) (A x^2 + C)^(n-1)) + (2n-3)/(2 C (n-1)) times the integral with n - 1
fn quadratic_power(v: &[Expr], x: &str, integ: Integ) -> Option<Expr> {
    let [Pow(b, p)] = v else { return None };
    let n = -twice(p)?;
    if n < 4 || n % 2 != 0 || n > 16 {
        return None;
    }
    let n = n / 2;
    let c = cas::poly_coeffs(&calc::expand(b), x)?;
    if c.len() != 3
        || !cas::is_zero(&c[1])
        || (c[0].symbols().is_empty() && c[2].symbols().is_empty())
    {
        return None;
    }
    let lower = integ(&pow((**b).clone(), int(1 - n)), x)?;
    let k = mul(vec![int(2), c[0].clone(), int(n - 1)]);
    Some(add2(
        div(
            Expr::sym(x),
            mul2(k.clone(), pow((**b).clone(), int(n - 1))),
        ),
        mul2(div(int(2 * n - 3), k), lower),
    ))
}

/// an integrand built from Bessel functions of x that is c times the derivative of
/// x^j B(n, x) for a nearby order n
fn bessel_derivative(f: &Expr, x: &str) -> Option<Expr> {
    fn kernels(e: &Expr, x: &str, out: &mut Vec<(String, i128)>) {
        if let Apply(name, a) = e {
            if matches!(name.as_str(), "besselj" | "bessely" | "besseli" | "besselk")
                && a.len() == 2
                && is_x(&a[1], x)
            {
                if let Some(n) = a[0].num().and_then(|n| n.as_int()) {
                    if !out.contains(&(name.clone(), n)) {
                        out.push((name.clone(), n));
                    }
                }
            }
        }
        e.map_children(&mut |c| {
            kernels(c, x, out);
            c.clone()
        });
    }
    if f.symbols().iter().any(|s| s != x) {
        return None;
    }
    let mut ks = vec![];
    kernels(f, x, &mut ks);
    if ks.is_empty() || ks.len() > 3 {
        return None;
    }
    let cf = numeric::compile(f, &[x]);
    let pts = [0.7, 1.3, 2.1, 3.4];
    for (name, n) in &ks {
        for order in [*n, n - 1, n + 1] {
            if order < 0 {
                continue;
            }
            for j in [0i128, 1, -1, 2, -2] {
                let cand = mul2(
                    pow(Expr::sym(x), int(j)),
                    crate::special::apply(name, vec![int(order), Expr::sym(x)]),
                );
                let cd = numeric::compile(&deriv(&cand, x), &[x]);
                let ratios: Vec<f64> = pts
                    .iter()
                    .map(|&p| numeric::run(&cf, &[p]) / numeric::run(&cd, &[p]))
                    .collect();
                let r0 = ratios[0];
                if !r0.is_finite()
                    || r0 == 0.0
                    || ratios
                        .iter()
                        .any(|r| !r.is_finite() || (r - r0).abs() > 1e-8 * r0.abs())
                {
                    continue;
                }
                // the constant as a small fraction
                for den in 1..=12i128 {
                    let nm = r0 * den as f64;
                    if (nm - nm.round()).abs() < 1e-8 {
                        return Some(mul2(rat(nm.round() as i128, den), cand));
                    }
                }
            }
        }
    }
    None
}

/// x + sqrt(x^2 + c) under a power: t = x + sqrt(x^2 + c) gives x = (t^2 - c)/(2 t),
/// sqrt(x^2 + c) = (t^2 + c)/(2 t) and dx = (t^2 + c)/(2 t^2) dt
fn nested_root(f: &Expr, x: &str, integ: Integ) -> Option<Expr> {
    fn find(e: &Expr, x: &str) -> Option<(Expr, Expr)> {
        if let Add(t) = e {
            if t.len() == 2 {
                for (p, q) in [(&t[0], &t[1]), (&t[1], &t[0])] {
                    if let (true, Pow(b, h)) = (is_x(p, x), q) {
                        if twice(h) == Some(1) {
                            let c = simplify(&sub((**b).clone(), pow(Expr::sym(x), int(2))));
                            if !c.contains_sym(x) && !cas::is_zero(&c) {
                                return Some((e.clone(), c));
                            }
                        }
                    }
                }
            }
        }
        let mut found = None;
        e.map_children(&mut |ch| {
            if found.is_none() {
                found = find(ch, x);
            }
            ch.clone()
        });
        found
    }
    let (s, c) = find(f, x)?;
    if f == &s {
        return None;
    }
    let t = Expr::sym(T);
    let root = sqrt(add2(pow(Expr::sym(x), int(2)), c.clone()));
    let t2c = add2(pow(t.clone(), int(2)), c.clone());
    let g = replace(f, &s, &t);
    let g = replace(&g, &root, &div(t2c.clone(), mul2(int(2), t.clone())));
    let g = subst(
        &g,
        x,
        &div(sub(pow(t.clone(), int(2)), c), mul2(int(2), t.clone())),
    );
    let g = simplify(&mul2(g, div(t2c, mul2(int(2), pow(t, int(2))))));
    if g.contains_sym(x) {
        return None;
    }
    let big = integ(&calc::expand(&g), T).or_else(|| integ(&g, T))?;
    let r = subst(&big, T, &s);
    (f.symbols().iter().any(|n| n != x) || checked(f, &r, x)).then_some(r)
}

/// atan(x) with powers of 1 + x^2 around it: x = tan(t) turns sqrt(1 + x^2) into 1/cos(t)
fn atan_sub(f: &Expr, x: &str, integ: Integ) -> Option<Expr> {
    let xs = Expr::sym(x);
    let at = func(Func::Atan, xs.clone());
    fn has(e: &Expr, what: &Expr) -> bool {
        if e == what {
            return true;
        }
        let mut found = false;
        e.map_children(&mut |c| {
            found = found || has(c, what);
            c.clone()
        });
        found
    }
    // only with a half-integer power of 1 + x^2: other atan integrands have their own rules
    fn half_power_of(e: &Expr, base: &Expr) -> bool {
        if let Pow(b, p) = e {
            if &**b == base && twice(p).is_some_and(|k| k % 2 != 0) {
                return true;
            }
        }
        let mut found = false;
        e.map_children(&mut |c| {
            found = found || half_power_of(c, base);
            c.clone()
        });
        found
    }
    if !has(f, &at) || !half_power_of(f, &add2(int(1), pow(xs.clone(), int(2)))) {
        return None;
    }
    let t = Expr::sym(T);
    let one_x2 = add2(int(1), pow(xs.clone(), int(2)));
    fn powers(e: &Expr, base: &Expr, t: &Expr) -> Expr {
        if let Pow(b, p) = e {
            if &**b == base {
                return pow(func(Func::Cos, t.clone()), mul2(int(-2), (**p).clone()));
            }
        }
        if e == base {
            return pow(func(Func::Cos, t.clone()), int(-2));
        }
        e.map_children(&mut |c| powers(c, base, t))
    }
    let g = replace(f, &at, &t);
    let g = powers(&g, &one_x2, &t);
    let g = subst(
        &g,
        x,
        &div(func(Func::Sin, t.clone()), func(Func::Cos, t.clone())),
    );
    let g = simplify(&mul2(g, pow(func(Func::Cos, t.clone()), int(-2))));
    if g.contains_sym(x) {
        return None;
    }
    let big = integ(&g, T)?;
    let root = sqrt(one_x2);
    let r = replace(
        &big,
        &func(Func::Sin, t.clone()),
        &div(xs.clone(), root.clone()),
    );
    let r = replace(&r, &func(Func::Cos, t.clone()), &div(int(1), root));
    let r = replace(&r, &func(Func::Tan, t), &xs);
    let r = simplify(&subst(&r, T, &at));
    (f.symbols().iter().any(|n| n != x) || checked(f, &r, x)).then_some(r)
}
