//! Finance: net present value, internal rate of return, bond prices and
//! simulated share prices (geometric Brownian motion).
//!
//! npv and bondprice build their answer from the arguments with ordinary
//! arithmetic, so a symbolic rate or yield gives an expression that can be
//! differentiated (duration, convexity); irr and gbm are numeric.

use crate::build;
use crate::eval::{R, Session, rand_f64};
use crate::expr::Expr;
use crate::parser::Node;
use crate::print::show;

const NAMES: &[&str] = &["npv", "irr", "bondprice", "gbm"];

fn normal() -> f64 {
    // Box–Muller
    let u = rand_f64().max(1e-300);
    let v = rand_f64();
    (-2.0 * u.ln()).sqrt() * (std::f64::consts::TAU * v).cos()
}

/// the entries of a row or column vector
fn entries(e: &Expr, f: &str, what: &str) -> R<Vec<Expr>> {
    match e {
        Expr::Matrix(m) if m.len() == 1 => Ok(m[0].clone()),
        Expr::Matrix(m) if m.iter().all(|r| r.len() == 1) => {
            Ok(m.iter().map(|r| r[0].clone()).collect())
        }
        _ => Err(format!("{}: {} must be a vector, got {}", f, what, show(e))),
    }
}

/// a plain number as a decimal (a long exact fraction says little about money)
fn decimal_if_number(e: Expr) -> Expr {
    match &e {
        Expr::Num(n) if n.is_exact() && n.is_integer() => e,
        _ if build::real_constant(&e) => float_of(&e).map_or(e, Expr::float),
        _ => e,
    }
}

fn float_of(e: &Expr) -> Option<f64> {
    let v = crate::numeric::value(e);
    v.is_finite().then_some(v)
}

/// sum of c_k (1 + r)^(-t_k)
fn npv_expr(r: &Expr, cf: &[Expr], t: &[Expr]) -> Expr {
    let g = build::add2(Expr::one(), r.clone());
    build::add(
        cf.iter()
            .zip(t)
            .map(|(c, tk)| build::mul2(c.clone(), build::pow(g.clone(), build::neg(tk.clone()))))
            .collect(),
    )
}

fn npv_f(r: f64, cf: &[f64], t: &[f64]) -> f64 {
    cf.iter()
        .zip(t)
        .map(|(c, tk)| c * (1.0 + r).powf(-tk))
        .sum()
}

impl Session {
    pub(crate) fn finance_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        if !NAMES.contains(&f) {
            return None;
        }
        Some(self.finance(f, args))
    }

    fn finance_times(&mut self, f: &str, cf: &[Expr], tn: Option<&Node>) -> R<Vec<Expr>> {
        match tn {
            None => Ok((0..cf.len()).map(|k| Expr::int(k as i128)).collect()),
            Some(n) => {
                let t = entries(&self.eval(n)?, f, "the times")?;
                if t.len() != cf.len() {
                    return Err(format!(
                        "{}: {} cash flows but {} times",
                        f,
                        cf.len(),
                        t.len()
                    ));
                }
                Ok(t)
            }
        }
    }

    fn finance(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        match f {
            "npv" => {
                let (rn, cn, tn) = match args {
                    [r, c] => (r, c, None),
                    [r, c, t] => (r, c, Some(t)),
                    _ => return Err("usage: npv(r, cashflows) for cash flows at times 0, 1, 2, ... (years); npv(r, cashflows, times) for other times".into()),
                };
                let r = self.eval(rn)?;
                let cf = entries(&self.eval(cn)?, f, "the cash flows")?;
                let t = self.finance_times(f, &cf, tn)?;
                self.note("Net present value: each cash flow c at time t is worth c/(1 + r)^t today; npv adds them up. The first cash flow is at time 0 unless times are given.");
                Ok(decimal_if_number(npv_expr(&r, &cf, &t)))
            }
            "irr" => {
                let (cn, tn) = match args {
                    [c] => (c, None),
                    [c, t] => (c, Some(t)),
                    _ => return Err("usage: irr(cashflows) for cash flows at times 0, 1, 2, ...; irr(cashflows, times) for other times".into()),
                };
                let cfe = entries(&self.eval(cn)?, f, "the cash flows")?;
                let te = self.finance_times(f, &cfe, tn)?;
                let cf: Vec<f64> = cfe
                    .iter()
                    .map(float_of)
                    .collect::<Option<_>>()
                    .ok_or("irr: the cash flows must be numbers")?;
                let t: Vec<f64> = te
                    .iter()
                    .map(float_of)
                    .collect::<Option<_>>()
                    .ok_or("irr: the times must be numbers")?;
                if !(cf.iter().any(|&c| c > 0.0) && cf.iter().any(|&c| c < 0.0)) {
                    return Err("irr: the cash flows need both signs (money paid and money received), or no rate makes their value 0".into());
                }
                // scan for sign changes of npv on a grid of rates above -1, then bisect each
                let grid: Vec<f64> = (0..=4000)
                    .map(|k| {
                        let x = k as f64 / 4000.0;
                        // from -0.99 to 10 (1000%), denser near 0
                        -0.99 + 10.99 * x * x
                    })
                    .collect();
                let mut roots = vec![];
                for w in grid.windows(2) {
                    let (mut a, mut b) = (w[0], w[1]);
                    let (mut fa, fb) = (npv_f(a, &cf, &t), npv_f(b, &cf, &t));
                    if fa == 0.0 {
                        roots.push(a);
                        continue;
                    }
                    if fa * fb > 0.0 {
                        continue;
                    }
                    for _ in 0..200 {
                        let m = 0.5 * (a + b);
                        let fm = npv_f(m, &cf, &t);
                        if fa * fm <= 0.0 {
                            b = m;
                        } else {
                            a = m;
                            fa = fm;
                        }
                        if b - a < 1e-15 * (1.0 + a.abs()) {
                            break;
                        }
                    }
                    roots.push(0.5 * (a + b));
                }
                roots.dedup_by(|x, y| (*x - *y).abs() < 1e-12);
                match roots.len() {
                    0 => Err(
                        "irr: no rate between -99% and 1000% makes the net present value 0".into(),
                    ),
                    1 => {
                        self.note(format!(
                            "The internal rate of return is the rate r at which npv(r, cashflows) = 0: here {}.",
                            crate::num::fmt_float(roots[0])
                        ));
                        Ok(Expr::float(roots[0]))
                    }
                    _ => {
                        self.note("The cash flows change sign more than once, so several rates make the net present value 0; all of them are given, smallest first.");
                        Ok(Expr::Matrix(vec![
                            roots.into_iter().map(Expr::float).collect(),
                        ]))
                    }
                }
            }
            "bondprice" => {
                let (cn, yn, tn, mn) = match args {
                    [c, y, t] => (c, y, t, None),
                    [c, y, t, m] => (c, y, t, Some(m)),
                    _ => return Err("usage: bondprice(c, y, T): price per 100 of face value of a bond with yearly coupon rate c, yield y and T years to maturity; bondprice(c, y, T, m) with m payments a year".into()),
                };
                let c = self.eval(cn)?;
                let y = self.eval(yn)?;
                let t = self.eval(tn)?;
                let m = match mn {
                    Some(n) => crate::extra_cmd::int_of(&self.eval(n)?, f)?,
                    None => 1,
                };
                if !(1..=365).contains(&m) {
                    return Err(
                        "bondprice: payments a year m must be a whole number from 1 to 365".into(),
                    );
                }
                let periods = build::mul2(t.clone(), Expr::int(m));
                let n = crate::extra_cmd::int_of(&periods, f)
                    .ok()
                    .filter(|&n| n >= 1)
                    .ok_or_else(|| {
                        format!(
                            "bondprice: T times m must be a whole number of payments, got {}",
                            show(&periods)
                        )
                    })?;
                let mm = Expr::int(m);
                let coupon = build::div(build::mul2(Expr::int(100), c.clone()), mm.clone());
                let g = build::add2(Expr::one(), build::div(y.clone(), mm.clone()));
                let disc = build::pow(g, Expr::int(-n));
                let price = if y.is_zero() {
                    build::add2(build::mul2(coupon, Expr::int(n)), Expr::int(100))
                } else {
                    // coupons as an annuity, plus the face value
                    build::add2(
                        build::mul2(
                            build::div(build::mul2(Expr::int(100), c.clone()), y.clone()),
                            build::sub(Expr::one(), disc.clone()),
                        ),
                        build::mul2(Expr::int(100), disc),
                    )
                };
                let mut note = format!(
                    "Price per 100 of face value: {} coupons of 100*c/m and the face value 100 at the end, each discounted at y/m per period: 100*c/y*(1 - (1 + y/m)^(-{})) + 100*(1 + y/m)^(-{}).",
                    n, n, n
                );
                if let (Some(cv), Some(yv)) = (float_of(&c), float_of(&y)) {
                    // duration and convexity from the cash flows
                    let mf = m as f64;
                    let (mut p, mut dp, mut ddp) = (0.0, 0.0, 0.0);
                    for k in 1..=n {
                        let cash = 100.0 * cv / mf + if k == n { 100.0 } else { 0.0 };
                        let tk = k as f64 / mf;
                        let v = cash * (1.0 + yv / mf).powf(-(k as f64));
                        p += v;
                        dp += tk * v;
                        ddp += tk * (tk + 1.0 / mf) * v;
                    }
                    let mac = dp / p;
                    let modd = mac / (1.0 + yv / mf);
                    let conv = ddp / (p * (1.0 + yv / mf).powi(2));
                    note.push_str(&format!(
                        " Macaulay duration {:.4} years, modified duration {:.4}, convexity {:.4}: a small change dy in the yield changes the price by about -{:.4}*dy + {:.4}/2*dy^2 per unit of price.",
                        mac, modd, conv, modd, conv
                    ));
                }
                self.note(note);
                Ok(decimal_if_number(price))
            }
            "gbm" => {
                let (sn, mun, sgn, tn, kn, pn) = match args {
                    [s, mu, sg, t, k] => (s, mu, sg, t, k, None),
                    [s, mu, sg, t, k, p] => (s, mu, sg, t, k, Some(p)),
                    _ => return Err("usage: gbm(S0, mu, sigma, T, n): a share price path at the n + 1 times 0, T/n, ..., T, with drift mu and volatility sigma a year; gbm(S0, mu, sigma, T, n, paths) for several, one per row".into()),
                };
                let num = |s: &mut Session, n: &Node, what: &str| -> R<f64> {
                    let v = s.eval(n)?;
                    float_of(&v)
                        .ok_or_else(|| format!("gbm: {} must be a number, got {}", what, show(&v)))
                };
                let s0 = num(self, sn, "S0")?;
                let mu = num(self, mun, "mu")?;
                let sg = num(self, sgn, "sigma")?;
                let t = num(self, tn, "T")?;
                let count = |s: &mut Session, n: &Node, what: &str, hi: i128| -> R<usize> {
                    let k = crate::extra_cmd::int_of(&s.eval(n)?, "gbm")?;
                    if k < 1 || k > hi {
                        return Err(format!(
                            "gbm: {} must be a whole number from 1 to {}",
                            what, hi
                        ));
                    }
                    Ok(k as usize)
                };
                let k = count(self, kn, "the number of steps", 10_000_000)?;
                let paths = match pn {
                    Some(p) => count(self, p, "the number of paths", 100_000)?,
                    None => 1,
                };
                if s0 <= 0.0 || sg < 0.0 || t <= 0.0 {
                    return Err("gbm: S0 and T must be positive and sigma not negative".into());
                }
                if k * paths > 20_000_000 {
                    return Err("gbm: too many points (steps times paths at most 20000000)".into());
                }
                let dt = t / k as f64;
                let (drift, sd) = ((mu - sg * sg / 2.0) * dt, sg * dt.sqrt());
                let rows: Vec<Vec<Expr>> = (0..paths)
                    .map(|_| {
                        let mut x = 0.0;
                        let mut r = vec![Expr::float(s0)];
                        for _ in 0..k {
                            x += drift + sd * normal();
                            r.push(Expr::float(s0 * x.exp()));
                        }
                        r
                    })
                    .collect();
                self.note(format!(
                    "Geometric Brownian motion dS = mu S dt + sigma S dW, simulated exactly: S(t) = S0 exp((mu - sigma^2/2) t + sigma W(t)), in steps of T/n = {}. E[S(T)] = S0 e^(mu T); linspace(0, T, n + 1) gives the times",
                    crate::num::fmt_float(dt)
                ));
                Ok(Expr::Matrix(rows))
            }
            _ => unreachable!(),
        }
    }
}
