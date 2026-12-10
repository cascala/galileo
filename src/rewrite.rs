//! rewrite(expr, target): the same expression written with other functions,
//! such as tan in sines and cosines or the trigonometric functions in
//! exponentials. Each rule is an identity that holds for all complex
//! arguments where both sides are defined.

use crate::build::{add, add2, div, exp, mul, mul2, neg, pow, rat, sqrt, sub};
use crate::expr::{Const, Expr, Func};

type R<T> = Result<T, String>;

/// the function families a target name stands for
#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Target {
    /// sin and cos
    SinCos,
    /// sinh and cosh
    SinhCosh,
    Exp,
    Log,
    Gamma,
    Factorial,
}

pub const TARGETS: &str = "sin, cos, sinh, cosh, exp, log, gamma or factorial";

/// the target from the names given: rewrite(e, sin), rewrite(e, [sin, cos])
pub fn target(names: &[String]) -> R<Target> {
    let pick = |n: &str| -> R<Target> {
        Ok(match n {
            "sin" | "cos" => Target::SinCos,
            "sinh" | "cosh" => Target::SinhCosh,
            "exp" => Target::Exp,
            "log" => Target::Log,
            "gamma" => Target::Gamma,
            "factorial" => Target::Factorial,
            other => {
                return Err(format!(
                    "rewrite: no rules for {}; the targets are {}",
                    other, TARGETS
                ));
            }
        })
    };
    let first = names
        .first()
        .ok_or_else(|| format!("rewrite(expr, target): the target is one of {}", TARGETS))?;
    let t = pick(first)?;
    for n in &names[1..] {
        if pick(n)? != t {
            return Err(format!(
                "rewrite: {} and {} are different targets; rewrite once for each",
                first, n
            ));
        }
    }
    Ok(t)
}

fn i() -> Expr {
    Expr::Const(Const::I)
}

fn f(func: Func, x: Expr) -> Expr {
    crate::build::func(func, x)
}

fn app(name: &str, args: Vec<Expr>) -> Expr {
    crate::special::apply(name, args)
}

/// z = a + i*b with the terms holding i in b (formal: letters may be complex)
fn split_i(z: &Expr) -> (Expr, Expr) {
    let terms = match crate::calc::expand(z) {
        Expr::Add(v) => v,
        other => vec![other],
    };
    let (mut re, mut im) = (vec![], vec![]);
    for t in terms {
        let b = crate::calc::simplify(&div(t.clone(), i()));
        if !b.contains_const_i() {
            im.push(b);
        } else {
            re.push(t);
        }
    }
    (add(re), add(im))
}

/// the expression with every function of the target's kind rewritten
pub fn rewrite(e: &Expr, t: Target) -> Expr {
    let e = e.map_children(&mut |c| rewrite(c, t));
    rule(&e, t).unwrap_or(e)
}

fn rule(e: &Expr, t: Target) -> Option<Expr> {
    use Func::*;
    let ei = |u: &Expr| exp(mul2(i(), u.clone()));
    let emi = |u: &Expr| exp(neg(mul2(i(), u.clone())));
    let ep = |u: &Expr| exp(u.clone());
    let em = |u: &Expr| exp(neg(u.clone()));
    match (t, e) {
        // in sines and cosines
        (Target::SinCos, Expr::Func(Tan, u)) => {
            Some(div(f(Sin, (**u).clone()), f(Cos, (**u).clone())))
        }
        (Target::SinCos, Expr::Pow(b, z))
            if **b == Expr::Const(Const::E) && z.contains_const_i() =>
        {
            // exp(a + i*b) = exp(a) (cos b + i sin b)
            let (a, b) = split_i(z);
            let euler = add2(f(Cos, b.clone()), mul2(i(), f(Sin, b)));
            Some(if a.is_zero() {
                euler
            } else {
                mul2(exp(a), euler)
            })
        }
        // in sinh and cosh
        (Target::SinhCosh, Expr::Func(Tanh, u)) => {
            Some(div(f(Sinh, (**u).clone()), f(Cosh, (**u).clone())))
        }
        (Target::SinhCosh, Expr::Pow(b, z))
            if **b == Expr::Const(Const::E) && !z.contains_const_i() =>
        {
            Some(add2(f(Cosh, (**z).clone()), f(Sinh, (**z).clone())))
        }
        // in exponentials
        (Target::Exp, Expr::Func(Sin, u)) => Some(div(sub(ei(u), emi(u)), mul2(Expr::int(2), i()))),
        (Target::Exp, Expr::Func(Cos, u)) => Some(div(add2(ei(u), emi(u)), Expr::int(2))),
        (Target::Exp, Expr::Func(Tan, u)) => {
            Some(mul2(neg(i()), div(sub(ei(u), emi(u)), add2(ei(u), emi(u)))))
        }
        (Target::Exp, Expr::Func(Sinh, u)) => Some(div(sub(ep(u), em(u)), Expr::int(2))),
        (Target::Exp, Expr::Func(Cosh, u)) => Some(div(add2(ep(u), em(u)), Expr::int(2))),
        (Target::Exp, Expr::Func(Tanh, u)) => Some(div(sub(ep(u), em(u)), add2(ep(u), em(u)))),
        // inverse functions as logarithms
        (Target::Log, Expr::Func(func, u)) => {
            let u = (**u).clone();
            let l = |x: Expr| f(Log, x);
            let one = Expr::one;
            Some(match func {
                // asin u = -i log(i u + sqrt(1 - u^2))
                Asin => mul2(
                    neg(i()),
                    l(add2(
                        mul2(i(), u.clone()),
                        sqrt(sub(one(), pow(u, Expr::int(2)))),
                    )),
                ),
                // acos u = -i log(u + i sqrt(1 - u^2))
                Acos => mul2(
                    neg(i()),
                    l(add2(
                        u.clone(),
                        mul2(i(), sqrt(sub(one(), pow(u, Expr::int(2))))),
                    )),
                ),
                // atan u = (i/2) (log(1 - i u) - log(1 + i u))
                Atan => mul(vec![
                    i(),
                    rat(1, 2),
                    sub(
                        l(sub(one(), mul2(i(), u.clone()))),
                        l(add2(one(), mul2(i(), u))),
                    ),
                ]),
                Asinh => l(add2(u.clone(), sqrt(add2(pow(u, Expr::int(2)), one())))),
                // acosh u = log(u + sqrt(u + 1) sqrt(u - 1)), right for complex u too
                Acosh => l(add2(
                    u.clone(),
                    mul2(sqrt(add2(u.clone(), one())), sqrt(sub(u, one()))),
                )),
                Atanh => mul2(rat(1, 2), sub(l(add2(one(), u.clone())), l(sub(one(), u)))),
                _ => return None,
            })
        }
        // gamma
        (Target::Gamma, Expr::Apply(name, a)) => match (name.as_str(), a.as_slice()) {
            ("factorial", [n]) => Some(app("gamma", vec![add2(n.clone(), Expr::one())])),
            ("binomial", [n, k]) => Some(div(
                app("gamma", vec![add2(n.clone(), Expr::one())]),
                mul2(
                    app("gamma", vec![add2(k.clone(), Expr::one())]),
                    app(
                        "gamma",
                        vec![add(vec![n.clone(), neg(k.clone()), Expr::one()])],
                    ),
                ),
            )),
            ("beta", [p, q]) => Some(div(
                mul2(app("gamma", vec![p.clone()]), app("gamma", vec![q.clone()])),
                app("gamma", vec![add2(p.clone(), q.clone())]),
            )),
            _ => None,
        },
        // factorial
        (Target::Factorial, Expr::Apply(name, a)) => match (name.as_str(), a.as_slice()) {
            ("gamma", [x]) => Some(app("factorial", vec![sub(x.clone(), Expr::one())])),
            ("binomial", [n, k]) => Some(div(
                app("factorial", vec![n.clone()]),
                mul2(
                    app("factorial", vec![k.clone()]),
                    app("factorial", vec![sub(n.clone(), k.clone())]),
                ),
            )),
            _ => None,
        },
        _ => None,
    }
}
