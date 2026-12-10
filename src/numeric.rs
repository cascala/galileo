//! Fast numeric evaluation of expressions, for sampling plots and integrating ODEs.
//!
//! An expression is compiled once into a small tree over variable slots and then
//! evaluated many times. Anything that has no real value (an unbound symbol, `i`,
//! a matrix) evaluates to NaN.

use crate::expr::{Const, Expr, Func};

#[derive(Clone, Debug)]
pub enum Code {
    K(f64),
    Var(usize),
    Add(Vec<Code>),
    Mul(Vec<Code>),
    PowI(Box<Code>, i32),
    Pow(Box<Code>, Box<Code>),
    F(Func, Box<Code>),
    Atan2(Box<Code>, Box<Code>),
    /// a special function (gamma, erf, besselj, ...)
    Sp(&'static str, Vec<Code>),
    /// max (true) or min (false) of the values
    Extreme(bool, Vec<Code>),
    /// a comparison: 0 <, 1 >, 2 <=, 3 >=; 1 when true, 0 when false
    Cmp(u8, Box<Code>, Box<Code>),
    /// if(condition, a, b)
    If(Box<Code>, Box<Code>, Box<Code>),
    /// sum of the term over k = a, a+1, ..., b (b = None: to infinity); k is the last slot
    Series(Box<Code>, i64, Option<i64>, usize),
    /// evaluated in complex arithmetic, real part kept when the imaginary part vanishes
    /// (rootsum); the names of the slots
    Complex(Box<Expr>, Vec<String>),
}

/// Compile `e` as a function of the named variables (in that order)
pub fn compile(e: &Expr, names: &[&str]) -> Code {
    use Code::*;
    match e {
        Expr::Num(n) => K(n.to_f64()),
        Expr::Const(Const::Pi) => K(std::f64::consts::PI),
        Expr::Const(Const::E) => K(std::f64::consts::E),
        Expr::Const(Const::EulerGamma) => K(crate::expr::EULER_GAMMA),
        Expr::Const(Const::Catalan) => K(crate::expr::CATALAN),
        Expr::Sym(s) => match names.iter().position(|n| n == s) {
            Some(i) => Var(i),
            None => K(f64::NAN),
        },
        Expr::Add(v) => fold(Add(v.iter().map(|x| compile(x, names)).collect())),
        Expr::Mul(v) => fold(Mul(v.iter().map(|x| compile(x, names)).collect())),
        Expr::Pow(b, p) => {
            let cb = compile(b, names);
            match p.num() {
                Some(n) if n.is_integer() && n.to_f64().abs() < 1e6 => {
                    fold(PowI(Box::new(cb), n.to_f64() as i32))
                }
                _ => fold(Pow(Box::new(cb), Box::new(compile(p, names)))),
            }
        }
        Expr::Func(f, a) => fold(F(*f, Box::new(compile(a, names)))),
        Expr::Apply(f, v) if f == "atan2" && v.len() == 2 => fold(Atan2(
            Box::new(compile(&v[0], names)),
            Box::new(compile(&v[1], names)),
        )),
        Expr::Apply(f, v) if (f == "max" || f == "min") && !v.is_empty() => fold(Extreme(
            f == "max",
            v.iter().map(|x| compile(x, names)).collect(),
        )),
        Expr::Apply(f, v) if crate::special::is_held_logic(f, v.len()) && f != "if" => {
            let op = match f.as_str() {
                "<" => 0,
                ">" => 1,
                "<=" => 2,
                _ => 3,
            };
            fold(Cmp(
                op,
                Box::new(compile(&v[0], names)),
                Box::new(compile(&v[1], names)),
            ))
        }
        Expr::Apply(f, v) if f == "if" && v.len() == 3 => fold(If(
            Box::new(compile(&v[0], names)),
            Box::new(compile(&v[1], names)),
            Box::new(compile(&v[2], names)),
        )),
        // a series kept as sum(f, k, a, b): added term by term
        Expr::Apply(f, v) if f == "sum" && v.len() == 4 => {
            let whole = |e: &Expr| {
                e.num()
                    .filter(|n| n.is_integer())
                    .map(|n| n.to_f64() as i64)
            };
            let (Expr::Sym(k), Some(a)) = (&v[1], whole(&v[2])) else {
                return K(f64::NAN);
            };
            let b = if v[3] == Expr::sym("inf") {
                None
            } else {
                match whole(&v[3]) {
                    Some(b) => Some(b),
                    None => return K(f64::NAN),
                }
            };
            let mut all: Vec<&str> = names.to_vec();
            all.push(k);
            Series(Box::new(compile(&v[0], &all)), a, b, names.len())
        }
        Expr::Apply(f, v) if f == "rootsum" && v.len() == 3 => Complex(
            Box::new(e.clone()),
            names.iter().map(|s| s.to_string()).collect(),
        ),
        Expr::Bool(b) => K(if *b { 1.0 } else { 0.0 }),
        Expr::Apply(f, v) if crate::special::is_special(f, v.len()) => {
            let name = crate::special::NAMES.iter().find(|p| p.0 == f).unwrap().0;
            fold(Sp(name, v.iter().map(|x| compile(x, names)).collect()))
        }
        _ => K(f64::NAN),
    }
}

/// constant folding
fn fold(c: Code) -> Code {
    let constant = match &c {
        Code::Add(v) | Code::Mul(v) | Code::Sp(_, v) | Code::Extreme(_, v) => {
            v.iter().all(|x| matches!(x, Code::K(_)))
        }
        Code::Cmp(_, a, b) => matches!(**a, Code::K(_)) && matches!(**b, Code::K(_)),
        Code::If(c, a, b) => [c, a, b].iter().all(|x| matches!(***x, Code::K(_))),
        Code::PowI(b, _) | Code::F(_, b) => matches!(**b, Code::K(_)),
        Code::Pow(a, b) | Code::Atan2(a, b) => {
            matches!(**a, Code::K(_)) && matches!(**b, Code::K(_))
        }
        _ => false,
    };
    if constant { Code::K(run(&c, &[])) } else { c }
}

pub fn run(c: &Code, x: &[f64]) -> f64 {
    match c {
        Code::K(v) => *v,
        Code::Var(i) => x[*i],
        Code::Add(v) => v.iter().map(|t| run(t, x)).sum(),
        Code::Mul(v) => v.iter().map(|t| run(t, x)).product(),
        Code::PowI(b, n) => run(b, x).powi(*n),
        Code::Pow(b, p) => run(b, x).powf(run(p, x)),
        Code::F(f, a) => f.apply(run(a, x)),
        Code::Atan2(y, xx) => run(y, x).atan2(run(xx, x)),
        Code::Sp(f, v) => {
            let a: Vec<f64> = v.iter().map(|t| run(t, x)).collect();
            crate::special::value(f, &a)
        }
        Code::Extreme(max, v) => {
            let mut it = v.iter().map(|t| run(t, x));
            let first = it.next().unwrap_or(f64::NAN);
            it.fold(first, |a, b| {
                if a.is_nan() || b.is_nan() {
                    f64::NAN
                } else if *max {
                    a.max(b)
                } else {
                    a.min(b)
                }
            })
        }
        Code::Cmp(op, a, b) => {
            let (p, q) = (run(a, x), run(b, x));
            if p.is_nan() || q.is_nan() {
                return f64::NAN;
            }
            let t = match op {
                0 => p < q,
                1 => p > q,
                2 => p <= q,
                _ => p >= q,
            };
            if t { 1.0 } else { 0.0 }
        }
        Code::Complex(e, names) => {
            let env: Vec<(&str, crate::cnum::C)> = names
                .iter()
                .zip(x)
                .map(|(n, v)| (n.as_str(), crate::cnum::C::new(*v, 0.0)))
                .collect();
            match crate::cnum::ceval(e, &env) {
                Some(c) if c.im.abs() <= 1e-9 * (1.0 + c.re.abs()) => c.re,
                _ => f64::NAN,
            }
        }
        Code::Series(t, a, b, slot) => {
            let mut y = x[..*slot].to_vec();
            y.push(0.0);
            // Kahan summation; an infinite series stops once 30 terms in a row are below
            // 1e-11 of the sum (enough for plots and steps), or after 200000 terms
            let (mut acc, mut comp, mut still) = (0.0f64, 0.0f64, 0);
            let last = b.unwrap_or(a + 200_000);
            let mut j = *a;
            while j <= last {
                y[*slot] = j as f64;
                let v = run(t, &y);
                if !v.is_finite() {
                    return f64::NAN;
                }
                let z = v - comp;
                let s = acc + z;
                comp = (s - acc) - z;
                acc = s;
                if b.is_none() {
                    still = if v.abs() <= 1e-11 * acc.abs() || (v == 0.0 && acc == 0.0) {
                        still + 1
                    } else {
                        0
                    };
                    if still >= 30 && j - a > 60 {
                        break;
                    }
                }
                j += 1;
            }
            acc
        }
        Code::If(c, a, b) => {
            let v = run(c, x);
            if v.is_nan() {
                f64::NAN
            } else if v != 0.0 {
                run(a, x)
            } else {
                run(b, x)
            }
        }
    }
}

/// Value of an expression without free variables (NaN if it has none)
pub fn value(e: &Expr) -> f64 {
    run(&compile(e, &[]), &[])
}

/// Free symbols of `e` other than `bound`, in order of appearance
pub fn free(e: &Expr, bound: &[&str]) -> Vec<String> {
    e.symbols()
        .into_iter()
        .filter(|s| !bound.contains(&s.as_str()))
        .collect()
}

#[cfg(test)]
mod series_tests {
    use super::*;

    #[test]
    fn heat_series_samples() {
        // sum over odd n of 8 sin(pi n x)/(pi n)^3 is x(1 - x)
        let mut s = crate::eval::Session::new();
        let e = match s
            .run("sum(sin(pi*n*x)*(4-4*(-1)^n)/(pi^3*n^3), n, 1, inf)")
            .pop()
        {
            Some(Ok(crate::Output::Value(v))) => v,
            o => panic!("{:?}", o.map(|r| r.is_ok())),
        };
        let c = compile(&e, &["x"]);
        for x in [0.1, 0.5, 0.8] {
            assert!((run(&c, &[x]) - x * (1.0 - x)).abs() < 1e-9);
        }
    }
}
