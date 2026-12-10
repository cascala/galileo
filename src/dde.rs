//! Delay differential equations: right-hand sides that read an unknown at an
//! earlier time, y(t - tau). Solved by the method of steps: classical
//! Runge-Kutta steps of fixed size, with each delayed value read from the
//! history before t0 or from the solution found so far (cubic Hermite
//! interpolation between stored steps, so the interpolation is as accurate
//! as the steps themselves).

use crate::expr::Expr;
use crate::numeric::{Code, compile, run};
use std::cell::RefCell;

/// The name that stands for the k-th delayed term inside a compiled rhs
pub fn lag_name(k: usize) -> String {
    format!("#lag{}", k)
}

/// Replace every y_i(arg) of an unknown y_i by a lag symbol; returns the new
/// right-hand sides and, for each lag, the unknown's index and the time it is read at.
pub fn split(
    rhs: &[Expr],
    vars: &[String],
    t: &str,
) -> Result<(Vec<Expr>, Vec<(usize, Expr)>), String> {
    fn go(
        e: &Expr,
        vars: &[String],
        t: &str,
        lags: &mut Vec<(usize, Expr)>,
        err: &mut Option<String>,
    ) -> Expr {
        if let Expr::Apply(name, args) = e {
            if let Some(i) = vars.iter().position(|v| v == name) {
                if args.len() != 1 {
                    *err = Some(format!(
                        "{} takes one argument, the time it is read at, as in {}(t - 1)",
                        name, name
                    ));
                    return e.clone();
                }
                // y(t) is the current value; inner y(t) inside a delay too
                let arg = go_plain(&args[0], vars, t);
                if arg == Expr::Sym(t.to_string()) {
                    return Expr::Sym(name.clone());
                }
                if has_apply(&arg, vars) {
                    *err = Some("a delayed time can't itself contain a delayed unknown".into());
                    return e.clone();
                }
                let k = match lags.iter().position(|(j, a)| *j == i && *a == arg) {
                    Some(k) => k,
                    None => {
                        lags.push((i, arg));
                        lags.len() - 1
                    }
                };
                return Expr::Sym(lag_name(k));
            }
        }
        e.map_children(&mut |c| go(c, vars, t, lags, err))
    }
    // replace y(t) by y, leave other applications alone
    fn go_plain(e: &Expr, vars: &[String], t: &str) -> Expr {
        if let Expr::Apply(name, args) = e {
            if vars.contains(name) && args.len() == 1 && args[0] == Expr::Sym(t.to_string()) {
                return Expr::Sym(name.clone());
            }
        }
        e.map_children(&mut |c| go_plain(c, vars, t))
    }
    let mut lags = vec![];
    let mut err = None;
    let out: Vec<Expr> = rhs
        .iter()
        .map(|r| go(r, vars, t, &mut lags, &mut err))
        .collect();
    match err {
        Some(e) => Err(e),
        None => Ok((out, lags)),
    }
}

fn has_apply(e: &Expr, vars: &[String]) -> bool {
    match e {
        Expr::Apply(n, v) => vars.contains(n) || v.iter().any(|x| has_apply(x, vars)),
        Expr::Add(v) | Expr::Mul(v) | Expr::Held(_, v) => v.iter().any(|x| has_apply(x, vars)),
        Expr::Pow(a, b) => has_apply(a, vars) || has_apply(b, vars),
        Expr::Func(_, a) => has_apply(a, vars),
        Expr::Matrix(r) => r.iter().flatten().any(|x| has_apply(x, vars)),
        _ => false,
    }
}

/// True when some right-hand side reads an unknown at another time
pub fn has_lags(rhs: &[Expr], vars: &[String]) -> bool {
    rhs.iter().any(|r| has_apply(r, vars))
}

/// A compiled delay system: rhs codes over [y..., t, lag...], and per lag the
/// unknown's index and the code of its read time over [y..., t].
pub struct System {
    pub rhs: Vec<Code>,
    pub lags: Vec<(usize, Code)>,
    pub n: usize,
}

impl System {
    pub fn new(rhs: &[Expr], lags: &[(usize, Expr)], vars: &[String], t: &str) -> System {
        let mut nm: Vec<String> = vars.to_vec();
        nm.push(t.to_string());
        let base: Vec<&str> = nm.iter().map(|s| s.as_str()).collect();
        let lag_codes = lags.iter().map(|(i, a)| (*i, compile(a, &base))).collect();
        let mut all = nm.clone();
        all.extend((0..lags.len()).map(lag_name));
        let alln: Vec<&str> = all.iter().map(|s| s.as_str()).collect();
        System {
            rhs: rhs.iter().map(|r| compile(r, &alln)).collect(),
            lags: lag_codes,
            n: vars.len(),
        }
    }

    /// Fixed-step RK4 by the method of steps. `history(t)` gives the unknowns
    /// for t <= t0. Stops early (like the ODE solver) when the solution blows up.
    pub fn solve(
        &self,
        history: &dyn Fn(f64) -> Vec<f64>,
        t0: f64,
        t1: f64,
        steps: usize,
    ) -> Result<Vec<(f64, Vec<f64>)>, String> {
        let n = self.n;
        let h = (t1 - t0) / steps as f64;
        // accepted steps: time, state, derivative
        let ts: RefCell<Vec<f64>> = RefCell::new(vec![t0]);
        let ys: RefCell<Vec<Vec<f64>>> = RefCell::new(vec![history(t0)]);
        let ds: RefCell<Vec<Vec<f64>>> = RefCell::new(vec![]);
        let err: RefCell<Option<String>> = RefCell::new(None);
        // the unknown i at time tau, for a stage at time t with state y
        let read = |tau: f64, i: usize, t: f64| -> f64 {
            if !tau.is_finite() {
                return f64::NAN;
            }
            let fwd = if h > 0.0 {
                tau > t + 1e-9 * h.abs()
            } else {
                tau < t - 1e-9 * h.abs()
            };
            if fwd {
                if err.borrow().is_some() {
                    return f64::NAN;
                }
                *err.borrow_mut() = Some(format!(
                    "a delayed term reads the future (time {} at t = {}); delays must be zero or positive",
                    crate::num::fmt_float(tau),
                    crate::num::fmt_float(t)
                ));
                return f64::NAN;
            }
            let before = if h > 0.0 { tau <= t0 } else { tau >= t0 };
            if before {
                return history(tau)[i];
            }
            let ts = ts.borrow();
            let ys = ys.borrow();
            let ds = ds.borrow();
            let last = ts.len() - 1;
            let k = (((tau - t0) / h).floor() as usize).min(last);
            if k >= last || k >= ds.len() {
                // inside the step being taken: extend the last accepted point
                let j = last.min(ds.len().saturating_sub(1));
                if ds.is_empty() {
                    return ys[last][i];
                }
                return ys[j][i] + (tau - ts[j]) * ds[j][i];
            }
            let (ta, ya, da) = (ts[k], ys[k][i], ds[k][i]);
            let (yb, db) = (
                ys[k + 1][i],
                if k + 1 < ds.len() { ds[k + 1][i] } else { da },
            );
            let s = (tau - ta) / h;
            let (s2, s3) = (s * s, s * s * s);
            (2.0 * s3 - 3.0 * s2 + 1.0) * ya
                + (s3 - 2.0 * s2 + s) * h * da
                + (-2.0 * s3 + 3.0 * s2) * yb
                + (s3 - s2) * h * db
        };
        let f = |t: f64, y: &[f64]| -> Vec<f64> {
            let mut a = y.to_vec();
            a.push(t);
            let lagv: Vec<f64> = self
                .lags
                .iter()
                .map(|(i, c)| read(run(c, &a), *i, t))
                .collect();
            a.extend(lagv);
            self.rhs.iter().map(|c| run(c, &a)).collect()
        };
        let axpy = |a: &[f64], s: f64, b: &[f64]| -> Vec<f64> {
            (0..n).map(|i| a[i] + s * b[i]).collect()
        };
        let mut out = vec![(t0, ys.borrow()[0].clone())];
        for step in 0..steps {
            let t = t0 + step as f64 * h;
            let y = ys.borrow()[step].clone();
            let k1 = f(t, &y);
            ds.borrow_mut().push(k1.clone());
            let k2 = f(t + h / 2.0, &axpy(&y, h / 2.0, &k1));
            let k3 = f(t + h / 2.0, &axpy(&y, h / 2.0, &k2));
            let k4 = f(t + h, &axpy(&y, h, &k3));
            if let Some(e) = err.borrow_mut().take() {
                return Err(e);
            }
            let next: Vec<f64> = (0..n)
                .map(|j| y[j] + h / 6.0 * (k1[j] + 2.0 * k2[j] + 2.0 * k3[j] + k4[j]))
                .collect();
            if !next.iter().all(|v| v.is_finite() && v.abs() < 1e12) {
                break;
            }
            let tn = t0 + (step + 1) as f64 * h;
            ts.borrow_mut().push(tn);
            ys.borrow_mut().push(next.clone());
            out.push((tn, next));
        }
        Ok(out)
    }
}
