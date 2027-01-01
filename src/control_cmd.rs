//! Control and signal commands: transfer functions are plain expressions in s
//! (or z), state-space models are matrices.
//!
//! step, impulse, bode, nyquist, rlocus, margin, place, lqr, c2d, tf, pade;
//! polyroots, polycoeffs, dfilter, unwrap, argmax, argmin, lineplot, logx, logy.

use crate::build::*;
use crate::calc::{self, expand, simplify, subst};
use crate::control::{self, C, cabs, cdiv, cexpr, cmul, horner};
use crate::eval::{R, Session};
use crate::expr::{Const, Expr, Obj};
use crate::linalg::{self, Mat};
use crate::parser::Node;
use crate::plot::{Figure, Series};
use crate::print::show;
use std::rc::Rc;

const NAMES: &[&str] = &[
    "polyroots",
    "polycoeffs",
    "dfilter",
    "unwrap",
    "argmax",
    "argmin",
    "lineplot",
    "logx",
    "logy",
    "step",
    "impulse",
    "bode",
    "nyquist",
    "rlocus",
    "margin",
    "place",
    "lqr",
    "c2d",
    "tf",
    "pade",
];

fn ident(n: &Node, what: &str) -> R<String> {
    crate::commands::ident(n, what)
}

fn fig(f: Figure) -> Expr {
    Expr::Obj(Rc::new(Obj::Figure(f)))
}

/// the entries of a vector (row or column), or a single value
fn entries(e: &Expr) -> Vec<Expr> {
    match e {
        Expr::Matrix(m) if m.len() == 1 => m[0].clone(),
        Expr::Matrix(m) if m.iter().all(|r| r.len() == 1) => {
            m.iter().map(|r| r[0].clone()).collect()
        }
        Expr::Matrix(m) => m.iter().flatten().cloned().collect(),
        o => vec![o.clone()],
    }
}

fn floats(e: &Expr, what: &str) -> R<Vec<f64>> {
    entries(e)
        .iter()
        .map(|x| {
            let v = crate::numeric::value(x);
            if v.is_finite() {
                Ok(v)
            } else {
                Err(format!("{} must be numbers, got {}", what, show(x)))
            }
        })
        .collect()
}

fn fmatrix(e: &Expr, what: &str) -> R<control::M> {
    match e {
        Expr::Matrix(m) => m
            .iter()
            .map(|r| {
                r.iter()
                    .map(|x| {
                        let v = crate::numeric::value(x);
                        if v.is_finite() {
                            Ok(v)
                        } else {
                            Err(format!("{} must be a matrix of numbers", what))
                        }
                    })
                    .collect()
            })
            .collect(),
        x => {
            let v = crate::numeric::value(x);
            if v.is_finite() {
                Ok(vec![vec![v]])
            } else {
                Err(format!("{} must be a matrix of numbers", what))
            }
        }
    }
}

fn row(v: Vec<Expr>) -> Expr {
    Expr::Matrix(vec![v])
}

/// a float shown with 10 significant digits (the numerics are not more accurate)
fn f10(x: f64) -> Expr {
    if !x.is_finite() {
        return Expr::float(x);
    }
    Expr::float(format!("{:.9e}", x).parse().unwrap_or(x))
}

fn log_space(lo: f64, hi: f64, n: usize) -> Vec<f64> {
    let (a, b) = (lo.log10(), hi.log10());
    (0..n)
        .map(|k| 10f64.powf(a + (b - a) * k as f64 / (n - 1) as f64))
        .collect()
}

/// G(s) = num(s)/den(s) e^(-delay s) with number coefficients
struct Freq {
    num: Vec<f64>,
    den: Vec<f64>,
    delay: f64,
}

impl Freq {
    fn at(&self, w: f64) -> C {
        let s = (0.0, w);
        let g = cdiv(horner(&self.num, s), horner(&self.den, s));
        if self.delay == 0.0 {
            g
        } else {
            cmul(g, ((-w * self.delay).cos(), (-w * self.delay).sin()))
        }
    }

    /// a frequency range that shows the poles and zeros: two decades beyond them
    fn range(&self) -> (f64, f64) {
        let mut mags: Vec<f64> = vec![];
        for p in [&self.num, &self.den] {
            if p.len() > 1 {
                if let Some(r) = control::roots(p) {
                    mags.extend(r.iter().map(|z| cabs(*z)).filter(|m| *m > 1e-9));
                }
            }
        }
        if self.delay > 0.0 {
            mags.push(1.0 / self.delay);
        }
        if mags.is_empty() {
            return (0.01, 100.0);
        }
        let lo = mags.iter().cloned().fold(f64::INFINITY, f64::min);
        let hi = mags.iter().cloned().fold(0.0, f64::max);
        let lo = 10f64.powf((lo / 100.0).log10().floor());
        let hi = 10f64.powf((hi * 100.0).log10().ceil());
        (lo, hi)
    }
}

/// split e^(-a s) factors off an expression: (rest, a)
fn split_delay(e: &Expr, s: &str) -> R<(Expr, f64)> {
    let fs = match e {
        Expr::Mul(v) => v.clone(),
        o => vec![o.clone()],
    };
    let mut rest = vec![];
    let mut delay = 0.0;
    for f in fs {
        match &f {
            Expr::Pow(b, u) if **b == Expr::Const(Const::E) && u.contains_sym(s) => {
                let c = crate::cas::poly_coeffs(&expand(u), s)
                    .filter(|c| c.len() == 2)
                    .ok_or("a delay must be e^(-T s)")?;
                let a = crate::numeric::value(&c[1]);
                if !a.is_finite() {
                    return Err("a delay e^(-T s) needs a number T".into());
                }
                delay -= a;
                rest.push(exp(c[0].clone()));
            }
            _ => rest.push(f),
        }
    }
    Ok((mul(rest), delay))
}

fn coeffs_f(e: &Expr, s: &str, what: &str) -> R<Vec<f64>> {
    let c = crate::cas::poly_coeffs(&expand(e), s)
        .ok_or_else(|| format!("{} must be a ratio of polynomials in {}", what, s))?;
    c.iter()
        .map(|x| {
            let v = crate::numeric::value(&simplify(x));
            if v.is_finite() {
                Ok(v)
            } else {
                Err(format!("{}: the coefficients must be numbers, got {}; give the other letters values first", what, show(x)))
            }
        })
        .collect()
}

fn freq_model(g: &Expr, s: &str, what: &str) -> R<Freq> {
    let (n, d) = calc::num_den(&calc::together(g));
    let (n, dn) = split_delay(&n, s)?;
    let (d, dd) = split_delay(&d, s)?;
    let num = coeffs_f(&n, s, what)?;
    let den = coeffs_f(&d, s, what)?;
    if den.iter().all(|c| *c == 0.0) {
        return Err(format!("{}: the denominator is 0", what));
    }
    Ok(Freq {
        num,
        den,
        delay: dn - dd,
    })
}

/// phases (radians) made continuous: jumps of more than half a period are undone
pub fn unwrap(p: &[f64], period: f64) -> Vec<f64> {
    let mut out: Vec<f64> = Vec::with_capacity(p.len());
    let mut shift = 0.0;
    for (k, &x) in p.iter().enumerate() {
        if k > 0 {
            let d = x + shift - out[k - 1];
            shift -= period * (d / period).round();
        }
        out.push(x + shift);
    }
    out
}

/// magnitudes and continuous phases (degrees) of G(i w) on a grid
fn response(f: &Freq, ws: &[f64]) -> (Vec<f64>, Vec<f64>) {
    let vals: Vec<C> = ws.iter().map(|&w| f.at(w)).collect();
    let mag: Vec<f64> = vals.iter().map(|v| cabs(*v)).collect();
    let ph: Vec<f64> = vals.iter().map(|v| v.1.atan2(v.0).to_degrees()).collect();
    let mut ph = unwrap(&ph, 360.0);
    // start the phase where the low-frequency behaviour puts it: a k-fold integrator at -90k
    if let Some(first) = ph.first().copied() {
        let z = f.den.iter().take_while(|c| **c == 0.0).count() as f64
            - f.num.iter().take_while(|c| **c == 0.0).count() as f64;
        let want = -90.0 * z;
        let k = ((want - first) / 360.0).round();
        ph.iter_mut().for_each(|p| *p += 360.0 * k);
    }
    (mag, ph)
}

struct Margins {
    gm: f64,
    wpc: f64,
    pm: f64,
    wgc: f64,
}

fn margins(f: &Freq) -> Margins {
    let (lo, hi) = f.range();
    let ws = log_space(lo / 10.0, hi * 10.0, 20001);
    let (mag, ph) = response(f, &ws);
    let bisect = |g: &dyn Fn(f64) -> f64, a: f64, b: f64| -> f64 {
        let (mut a, mut b) = (a.ln(), b.ln());
        let fa0 = g(a.exp());
        let mut fa = fa0;
        for _ in 0..100 {
            let m = 0.5 * (a + b);
            let fm = g(m.exp());
            if (fm < 0.0) == (fa < 0.0) {
                a = m;
                fa = fm;
            } else {
                b = m;
            }
        }
        (0.5 * (a + b)).exp()
    };
    // gain crossovers |L| = 1: the smallest phase margin
    let mut pm = f64::INFINITY;
    let mut wgc = f64::NAN;
    for k in 1..ws.len() {
        let (a, b) = (mag[k - 1] - 1.0, mag[k] - 1.0);
        if a == 0.0 || (a < 0.0) != (b < 0.0) {
            let w = bisect(&|w| cabs(f.at(w)) - 1.0, ws[k - 1], ws[k]);
            // phase there, continuous with the grid
            let t = (w.ln() - ws[k - 1].ln()) / (ws[k].ln() - ws[k - 1].ln());
            let p = ph[k - 1] + t * (ph[k] - ph[k - 1]);
            let m = (p + 180.0).rem_euclid(360.0);
            let m = if m > 180.0 { m - 360.0 } else { m };
            if m.abs() < pm.abs() || pm.is_infinite() {
                pm = m;
                wgc = w;
            }
        }
    }
    // phase crossovers: phase = -180 (mod 360): the smallest gain margin
    let mut gm = f64::INFINITY;
    let mut wpc = f64::NAN;
    for k in 1..ws.len() {
        let c = ((ph[k - 1] + 180.0) / 360.0).round();
        let target = -180.0 + 360.0 * c;
        let (a, b) = (ph[k - 1] - target, ph[k] - target);
        if (a < 0.0) != (b < 0.0) || a == 0.0 {
            if (ph[k] - ph[k - 1]).abs() > 90.0 {
                continue;
            }
            let t = a / (a - b);
            let w = (ws[k - 1].ln() + t * (ws[k].ln() - ws[k - 1].ln())).exp();
            // polish on the imaginary part of L (zero at a phase crossover)
            let w = if f.at(ws[k - 1]).1.signum() != f.at(ws[k]).1.signum() {
                bisect(&|w| f.at(w).1, ws[k - 1], ws[k])
            } else {
                w
            };
            let g = 1.0 / cabs(f.at(w));
            if g < gm {
                gm = g;
                wpc = w;
            }
        }
    }
    Margins { gm, wpc, pm, wgc }
}

/// the step or impulse response from ilaplace
fn time_response(g: &Expr, s: &str, t: &str, step: bool) -> R<Expr> {
    let f = if step {
        div(g.clone(), Expr::sym(s))
    } else {
        g.clone()
    };
    crate::laplace::ilaplace(&simplify(&f), s, t)
        .map_err(|e| e.replace("ilaplace", if step { "step" } else { "impulse" }))
}

impl Session {
    pub(crate) fn control_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        if !NAMES.contains(&f) || self.funcs.contains_key(f) {
            return None;
        }
        Some(self.control(f, args))
    }

    fn control(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        match f {
            "polyroots" => {
                let c: Vec<f64> = match args {
                    [p] => {
                        let pv = self.eval(p)?;
                        if !matches!(pv, Expr::Matrix(_)) && !pv.symbols().is_empty() {
                            let s = pv.symbols();
                            let x = if s.len() == 1 { s[0].clone() } else { "x".into() };
                            return Err(format!(
                                "polyroots: name the variable, polyroots({}, {}), or give the coefficients highest power first, as in polyroots([1 0 -2 1]); solve gives exact roots",
                                show(&crate::eval::equation_lhs(&pv)),
                                x
                            ));
                        }
                        let mut v = floats(&pv, "polyroots: the coefficients")?;
                        v.reverse();
                        v
                    }
                    [p, x] => {
                        let x = ident(x, "polyroots: x")?;
                        let p = self.eval_hidden(p, std::slice::from_ref(&x))?;
                        let p = crate::eval::equation_lhs(&p);
                        coeffs_f(&p, &x, "polyroots")?
                    }
                    _ => return Err("usage: polyroots(p, x) for a polynomial in x, or polyroots([a_n ... a_1 a_0]) for its coefficients".into()),
                };
                if c.iter().all(|v| *v == 0.0) {
                    return Err("polyroots: the polynomial is 0".into());
                }
                let r = control::roots(&c).ok_or("polyroots: the roots could not be found")?;
                self.note("polyroots: the roots numerically, as the eigenvalues of the companion matrix polished by Newton's method; a root that repeats is listed as often as it repeats. Real roots first, then complex pairs, each in increasing order.");
                Ok(row(r.into_iter().map(cexpr).collect()))
            }
            "polycoeffs" => {
                let [p, x] = args else {
                    return Err("usage: polycoeffs(p, x): the coefficients of the polynomial p in x, highest power first".into());
                };
                let x = ident(x, "polycoeffs: x")?;
                let p = self.eval_hidden(p, std::slice::from_ref(&x))?;
                let p = crate::eval::equation_lhs(&p);
                const MAX_DEG: usize = 1_000_000;
                // a quotient that divides exactly, such as (x^n - 1)/cyclotomic(n) after
                // expand, is a polynomial once the division is done
                let mut c = exact_quotient(&p, &x, MAX_DEG)
                    .or_else(|| crate::cas::poly_coeffs_upto(&expand(&p), &x, MAX_DEG))
                    .or_else(|| exact_quotient(&crate::calc::together(&p), &x, MAX_DEG))
                    .or_else(|| crate::cas::poly_coeffs_upto(&simplify(&p), &x, MAX_DEG))
                    .ok_or_else(|| {
                        format!(
                            "polycoeffs: {} is not a polynomial in {} of degree at most {}",
                            show(&p),
                            x,
                            MAX_DEG
                        )
                    })?;
                c.reverse();
                let c: Vec<Expr> = c.iter().map(simplify).collect();
                Ok(row(c))
            }
            "dfilter" => {
                let [b, a, x] = args else {
                    return Err("usage: dfilter(b, a, x): the output of the difference equation a1 y(n) + a2 y(n-1) + ... = b1 x(n) + b2 x(n-1) + ... for the input samples x".into());
                };
                let (be, ae, xe) = (
                    entries(&self.eval(b)?),
                    entries(&self.eval(a)?),
                    entries(&self.eval(x)?),
                );
                let exact = |v: &[Expr]| v.iter().all(|e| e.num().is_some_and(|n| n.is_exact()));
                if ae.is_empty() || ae[0].is_zero() {
                    return Err(
                        "dfilter: the first coefficient of a (for y(n)) must not be 0".into(),
                    );
                }
                self.note("dfilter runs the difference equation sample by sample: y(n) = (b1 x(n) + b2 x(n-1) + ... - a2 y(n-1) - a3 y(n-2) - ...)/a1, with x and y zero before the first sample.");
                if exact(&be) && exact(&ae) && exact(&xe) && (ae.len() == 1 || xe.len() <= 64) {
                    let mut y: Vec<Expr> = vec![];
                    for n in 0..xe.len() {
                        let mut acc = vec![];
                        for (k, bk) in be.iter().enumerate() {
                            if k <= n {
                                acc.push(mul2(bk.clone(), xe[n - k].clone()));
                            }
                        }
                        for (k, ak) in ae.iter().enumerate().skip(1) {
                            if k <= n {
                                acc.push(neg(mul2(ak.clone(), y[n - k].clone())));
                            }
                        }
                        y.push(simplify(&div(add(acc), ae[0].clone())));
                    }
                    return Ok(row(y));
                }
                let (bf, af, xf) = (
                    floats(&Expr::Matrix(vec![be]), "dfilter: b")?,
                    floats(&Expr::Matrix(vec![ae]), "dfilter: a")?,
                    floats(&Expr::Matrix(vec![xe]), "dfilter: x")?,
                );
                let mut y = vec![0.0; xf.len()];
                for n in 0..xf.len() {
                    let mut acc = 0.0;
                    for (k, bk) in bf.iter().enumerate() {
                        if k <= n {
                            acc += bk * xf[n - k];
                        }
                    }
                    for (k, ak) in af.iter().enumerate().skip(1) {
                        if k <= n {
                            acc -= ak * y[n - k];
                        }
                    }
                    y[n] = acc / af[0];
                }
                Ok(row(y.into_iter().map(Expr::float).collect()))
            }
            "unwrap" => {
                let (v, period) = match args {
                    [v] => (self.eval(v)?, std::f64::consts::TAU),
                    [v, p] => {
                        let p = crate::numeric::value(&self.eval(p)?);
                        if !(p.is_finite() && p > 0.0) {
                            return Err("unwrap(v, period): the period must be a positive number, 360 for degrees".into());
                        }
                        (self.eval(v)?, p)
                    }
                    _ => {
                        return Err(
                            "usage: unwrap(phases) for radians, unwrap(phases, 360) for degrees"
                                .into(),
                        );
                    }
                };
                let p = floats(&v, "unwrap: the phases")?;
                self.note("unwrap: where a phase jumps by more than half a turn from one entry to the next, whole turns (2 pi, or the period given) are added to the rest, so the phase runs on continuously.");
                Ok(row(unwrap(&p, period)
                    .into_iter()
                    .map(Expr::float)
                    .collect()))
            }
            "argmax" | "argmin" => {
                let [v] = args else {
                    return Err(format!(
                        "usage: {}(v): the position (from 1) of the {} entry of v",
                        f,
                        if f == "argmax" { "largest" } else { "smallest" }
                    ));
                };
                let p = floats(&self.eval(v)?, &format!("{}: the entries", f))?;
                if p.is_empty() {
                    return Err(format!("{}: the vector is empty", f));
                }
                let mut best = 0;
                for (k, x) in p.iter().enumerate() {
                    if (f == "argmax" && *x > p[best]) || (f == "argmin" && *x < p[best]) {
                        best = k;
                    }
                }
                Ok(Expr::int(best as i128 + 1))
            }
            "lineplot" => {
                let r = self
                    .command_call("scatter", args)
                    .map_err(|e| e.replace("scatter", "lineplot"))?;
                let Expr::Obj(o) = &r else { return Ok(r) };
                let Obj::Figure(g) = &**o else { return Ok(r) };
                let mut g = g.clone();
                for s in &mut g.series {
                    s.markers = false;
                    s.errors.clear();
                    s.points.sort_by(|a, b| a.0.total_cmp(&b.0));
                }
                self.notes.retain(|n| !n.plain.starts_with("scatter"));
                self.note("lineplot: the points joined by lines, in order of x.");
                Ok(fig(g))
            }
            "logx" | "logy" => {
                let [p] = args else {
                    return Err(format!(
                        "usage: {}(p): a copy of the plot p with a logarithmic {} axis",
                        f,
                        &f[3..]
                    ));
                };
                let v = self.eval(p)?;
                let Expr::Obj(o) = &v else {
                    return Err(format!("{}: give a 2D plot", f));
                };
                let Obj::Figure(g) = &**o else {
                    return Err(format!("{}: only 2D plots have logarithmic axes", f));
                };
                Ok(fig(g.with_log(f == "logx")))
            }
            "step" | "impulse" => {
                let [g, s, t] = args else {
                    return Err(format!(
                        "usage: {}(G, s, t): the {} response of the transfer function G(s), as a function of t",
                        f, f
                    ));
                };
                let (s, t) = (
                    ident(s, &format!("{}: s", f))?,
                    ident(t, &format!("{}: t", f))?,
                );
                let gx = self.eval_hidden(g, &[s.clone(), t.clone()])?;
                let y = time_response(&gx, &s, &t, f == "step")?;
                self.note(if f == "step" {
                    "The step response: the output when the input jumps from 0 to 1 at t = 0, starting at rest. Its transform is G(s)/s, so y(t) = ilaplace(G(s)/s). As t grows it settles at G(0) when every pole of G has a negative real part."
                } else {
                    "The impulse response: the output after a unit impulse at t = 0 (dirac), starting at rest. Its transform is G(s) itself, so g(t) = ilaplace(G(s)); every output is the convolution of g with the input."
                });
                Ok(y)
            }
            "tf" => {
                let [a, b, c, d, s] = args else {
                    return Err("usage: tf(A, B, C, D, s): the transfer function C (s I - A)^-1 B + D of the state-space model x' = A x + B u, y = C x + D u".into());
                };
                let s = ident(s, "tf: s")?;
                let (am, bm, cm, dm) = (
                    self.mat(a, "tf: A")?,
                    self.mat(b, "tf: B")?,
                    self.mat(c, "tf: C")?,
                    self.mat(d, "tf: D")?,
                );
                let n = am.len();
                let si: Mat = (0..n)
                    .map(|i| {
                        (0..n)
                            .map(|j| {
                                simplify(&sub(
                                    if i == j { Expr::sym(&s) } else { Expr::zero() },
                                    am[i][j].clone(),
                                ))
                            })
                            .collect()
                    })
                    .collect();
                let x = linalg::solve(&si, &bm)?;
                let g = linalg::matmul(&cm, &x)?;
                let (gr, gc) = linalg::dims(&g);
                if linalg::dims(&dm) != (gr, gc)
                    && !(dm.len() == 1 && dm[0].len() == 1 && dm[0][0].is_zero())
                {
                    return Err(format!("tf: D must be {} by {}", gr, gc));
                }
                let out: Mat = g
                    .iter()
                    .enumerate()
                    .map(|(i, r)| {
                        r.iter()
                            .enumerate()
                            .map(|(j, x)| {
                                crate::ratfun::tidy(&simplify(&add2(
                                    x.clone(),
                                    dm.get(i)
                                        .and_then(|r| r.get(j))
                                        .cloned()
                                        .unwrap_or(Expr::zero()),
                                )))
                            })
                            .collect()
                    })
                    .collect();
                self.note("The transfer function of a state-space model: Laplace-transforming x' = A x + B u (from rest) gives X = (s I - A)^-1 B U, so Y = (C (s I - A)^-1 B + D) U. Its poles are among the eigenvalues of A.");
                Ok(if gr == 1 && gc == 1 {
                    out[0][0].clone()
                } else {
                    Expr::Matrix(out)
                })
            }
            "pade" => {
                let (tn, s, n) = match args {
                    [t, s] => (t, s, None),
                    [t, s, n] => (t, s, Some(n)),
                    _ => return Err("usage: pade(T, s) or pade(T, s, n): a ratio of polynomials of degree n (default 1) close to the delay e^(-T s)".into()),
                };
                let s = ident(s, "pade: s")?;
                let t = self.eval(tn)?;
                let n = match n {
                    Some(n) => self
                        .eval(n)?
                        .num()
                        .and_then(|k| k.as_int())
                        .filter(|k| (1..=10).contains(k))
                        .ok_or("pade: n is a whole number from 1 to 10")?
                        as usize,
                    None => 1,
                };
                // c_k = (2n - k)! n! / ((2n)! k! (n - k)!)
                let fact = |k: usize| crate::cas::factorial(k as i128).unwrap();
                let st = mul2(t.clone(), Expr::sym(&s));
                let mut num = vec![];
                let mut den = vec![];
                for k in 0..=n {
                    let c = div(
                        mul2(fact(2 * n - k), fact(n)),
                        mul(vec![fact(2 * n), fact(k), fact(n - k)]),
                    );
                    let term = mul2(c, pow(st.clone(), Expr::int(k as i128)));
                    den.push(term.clone());
                    num.push(if k % 2 == 1 { neg(term) } else { term });
                }
                self.note(format!("Padé approximation of order {n}: the ratio of two polynomials of degree {n} whose series in s agrees with e^(-T s) up to s^{}. Its poles are in the left half plane and its zeros mirror them, so its magnitude on the imaginary axis is exactly 1, like the delay's.", 2 * n));
                Ok(div(simplify(&add(num)), simplify(&add(den))))
            }
            "bode" => {
                let (g, s, range) = match args {
                    [g, s] => (g, s, None),
                    [g, s, a, b] => (g, s, Some((a, b))),
                    _ => return Err("usage: bode(G, s) or bode(G, s, w1, w2): magnitude (dB) and phase (degrees) of G(i w) against the frequency w on a log scale".into()),
                };
                let s = ident(s, "bode: s")?;
                let gx = self.eval_hidden(g, std::slice::from_ref(&s))?;
                let fm = freq_model(&gx, &s, "bode")?;
                let (lo, hi) = match range {
                    Some((a, b)) => {
                        let (a, b) = (
                            crate::numeric::value(&self.eval(a)?),
                            crate::numeric::value(&self.eval(b)?),
                        );
                        if !(a > 0.0 && b > a) {
                            return Err("bode: the frequencies need 0 < w1 < w2".into());
                        }
                        (a, b)
                    }
                    None => fm.range(),
                };
                let ws = log_space(lo, hi, 600);
                let (mag, ph) = response(&fm, &ws);
                let x: Vec<f64> = ws.iter().map(|w| w.log10()).collect();
                let label = crate::commands::label(g, &gx);
                let mut top = Figure::new(
                    vec![Series {
                        label: format!("|{}| in dB", label),
                        points: x
                            .iter()
                            .zip(&mag)
                            .map(|(a, m)| (*a, 20.0 * m.log10()))
                            .collect(),
                        ..Default::default()
                    }],
                    "w",
                    "magnitude (dB)",
                    false,
                );
                top.log_x = true;
                top.title = format!("Bode plot of {}", label);
                let mut bot = Figure::new(
                    vec![Series {
                        label: format!("phase of {} in degrees", label),
                        points: x.iter().copied().zip(ph.iter().copied()).collect(),
                        ..Default::default()
                    }],
                    "w",
                    "phase (degrees)",
                    false,
                );
                bot.log_x = true;
                top.below = vec![bot];
                self.note("Bode plot: G(i w) for frequencies w on a logarithmic axis. Top, the gain 20 log10|G(i w)| in decibels (20 dB is a factor 10); bottom, the phase of G(i w) in degrees, kept continuous. A pole bends the gain down by 20 dB per decade and turns the phase by -90 degrees; a zero does the opposite.");
                Ok(fig(top))
            }
            "nyquist" => {
                let (g, s) = match args {
                    [g, s] => (g, s),
                    _ => return Err("usage: nyquist(L, s): the curve L(i w) for w from -inf to inf, with the point -1".into()),
                };
                let s = ident(s, "nyquist: s")?;
                let gx = self.eval_hidden(g, std::slice::from_ref(&s))?;
                let fm = freq_model(&gx, &s, "nyquist")?;
                let (lo, hi) = fm.range();
                let ws = log_space(lo / 10.0, hi * 10.0, 1200);
                let pos: Vec<(f64, f64)> = ws.iter().map(|&w| fm.at(w)).collect();
                let mut neg_: Vec<(f64, f64)> = pos.iter().rev().map(|p| (p.0, -p.1)).collect();
                neg_.retain(|p| p.0.is_finite() && p.1.is_finite());
                let label = crate::commands::label(g, &gx);
                let f = Figure::new(
                    vec![
                        Series {
                            label: format!("{} for w > 0", label),
                            points: pos,
                            ..Default::default()
                        },
                        Series {
                            label: "w < 0 (mirror image)".into(),
                            points: neg_,
                            thin: true,
                            ..Default::default()
                        },
                        Series {
                            label: "-1".into(),
                            points: vec![(-1.0, 0.0)],
                            markers: true,
                            color: Some("#dc2626".into()),
                            ..Default::default()
                        },
                    ],
                    "Re",
                    "Im",
                    false,
                );
                self.note("Nyquist plot: L(i w) in the complex plane as w runs from 0 to infinity (and its mirror image for negative w). The closed loop 1/(1 + L) is stable when the number of counterclockwise turns of the curve around -1 equals the number of poles of L in the right half plane (Z = N + P with Z = 0); for a stable L, the curve must not circle -1 at all. Poles of L on the imaginary axis (an integrator) make the curve run off to infinity.");
                Ok(fig(f))
            }
            "rlocus" => {
                let (g, s, kmax) = match args {
                    [g, s] => (g, s, None),
                    [g, s, k] => (g, s, Some(k)),
                    _ => return Err("usage: rlocus(L, s) or rlocus(L, s, kmax): the poles of the closed loop 1 + K L(s) = 0 as K runs from 0 up".into()),
                };
                let s = ident(s, "rlocus: s")?;
                let gx = self.eval_hidden(g, std::slice::from_ref(&s))?;
                let fm = freq_model(&gx, &s, "rlocus")?;
                if fm.delay != 0.0 {
                    return Err("rlocus: a delay has infinitely many poles; replace it with pade(T, s, n) first".into());
                }
                let kmax = match kmax {
                    Some(k) => {
                        let k = crate::numeric::value(&self.eval(k)?);
                        if !(k > 0.0) {
                            return Err("rlocus: kmax must be a positive number".into());
                        }
                        k
                    }
                    None => {
                        let a = fm.den.iter().fold(0.0f64, |m, c| m.max(c.abs()));
                        let b = fm
                            .num
                            .iter()
                            .fold(0.0f64, |m, c| m.max(c.abs()))
                            .max(1e-300);
                        1000.0 * a / b
                    }
                };
                let n = fm.den.len().max(fm.num.len()) - 1;
                let char_at = |k: f64| -> Vec<f64> {
                    (0..=n)
                        .map(|i| {
                            fm.den.get(i).copied().unwrap_or(0.0)
                                + k * fm.num.get(i).copied().unwrap_or(0.0)
                        })
                        .collect()
                };
                let mut ks = vec![0.0];
                ks.extend(log_space(kmax * 1e-6, kmax, 1500));
                let mut branches: Vec<Vec<(f64, f64)>> = vec![];
                let mut prev: Vec<C> = vec![];
                for &k in &ks {
                    let Some(mut r) = control::roots(&char_at(k)) else {
                        continue;
                    };
                    if prev.is_empty() {
                        prev = r.clone();
                        branches = r.iter().map(|z| vec![*z]).collect();
                        continue;
                    }
                    // follow each branch to its nearest new root
                    let mut order = vec![];
                    for p in &prev {
                        let (j, _) = r
                            .iter()
                            .enumerate()
                            .map(|(j, z)| (j, cabs(control::csub(*z, *p))))
                            .fold(
                                (usize::MAX, f64::INFINITY),
                                |b, x| if x.1 < b.1 { x } else { b },
                            );
                        if j == usize::MAX {
                            break;
                        }
                        order.push(r.remove(j));
                    }
                    if order.len() != branches.len() {
                        continue;
                    }
                    for (b, z) in branches.iter_mut().zip(&order) {
                        b.push(*z);
                    }
                    prev = order;
                }
                let label = crate::commands::label(g, &gx);
                let mut series: Vec<Series> = branches
                    .into_iter()
                    .enumerate()
                    .map(|(i, b)| Series {
                        label: if i == 0 {
                            if label.chars().all(|c| c.is_alphanumeric() || c == '_') {
                                format!("poles of 1 + K*{}", label)
                            } else {
                                format!("poles of 1 + K*({})", label)
                            }
                        } else {
                            String::new()
                        },
                        points: b,
                        color: Some("#2563eb".into()),
                        ..Default::default()
                    })
                    .collect();
                let poles = control::roots(&fm.den).unwrap_or_default();
                series.push(Series {
                    label: "K = 0: poles of L".into(),
                    points: poles.iter().map(|z| (z.0, z.1)).collect(),
                    markers: true,
                    color: Some("#dc2626".into()),
                    ..Default::default()
                });
                if fm.num.len() > 1 {
                    let zeros = control::roots(&fm.num).unwrap_or_default();
                    if !zeros.is_empty() {
                        series.push(Series {
                            label: "zeros of L".into(),
                            points: zeros.iter().map(|z| (z.0, z.1)).collect(),
                            markers: true,
                            color: Some("#16a34a".into()),
                            ..Default::default()
                        });
                    }
                }
                let f = Figure::new(series, "Re", "Im", false);
                self.note(format!("Root locus: the poles of the closed loop, the roots of den(s) + K num(s) = 0 for L = num/den, as the gain K grows from 0 to {}. Each branch starts at a pole of L (K = 0) and ends at a zero of L or runs off to infinity along an asymptote. Where a branch crosses into the right half plane, the loop becomes unstable.", show(&f10(kmax))));
                Ok(fig(f))
            }
            "margin" => {
                let [g, s] = args else {
                    return Err(
                        "usage: margin(L, s): gain and phase margins of the loop L(s)".into(),
                    );
                };
                let s = ident(s, "margin: s")?;
                let gx = self.eval_hidden(g, std::slice::from_ref(&s))?;
                let fm = freq_model(&gx, &s, "margin")?;
                let m = margins(&fm);
                let gmdb = 20.0 * m.gm.log10();
                // rounding noise around 0 dB and 0 degrees (a loop on the edge of stability)
                let gmdb = if gmdb.abs() < 1e-9 { 0.0 } else { gmdb };
                let gm = if (m.gm - 1.0).abs() < 1e-10 {
                    1.0
                } else {
                    m.gm
                };
                let pm = if m.pm.abs() < 1e-8 { 0.0 } else { m.pm };
                let m = Margins { gm, pm, ..m };
                self.note(format!(
                    "Stability margins of the loop L: gm is the gain margin, the factor by which the gain can grow before the loop goes unstable, 1/|L(i w)| at the phase crossover wpc where the phase of L is -180 degrees ({} dB); pm is the phase margin, 180 degrees plus the phase of L at the gain crossover wgc where |L(i w)| = 1. A margin Inf (and its frequency NaN) means there is no such crossover. With several crossovers, the smallest margin is given. Margins say how far a stable loop is from instability; they assume the closed loop is stable to begin with (check its poles, or the Nyquist plot).",
                    show(&f10(gmdb))
                ));
                Ok(crate::lang::record(vec![
                    ("gm".into(), f10(m.gm)),
                    ("gmdb".into(), f10(gmdb)),
                    ("wpc".into(), f10(m.wpc)),
                    ("pm".into(), f10(m.pm)),
                    ("wgc".into(), f10(m.wgc)),
                ]))
            }
            "place" => {
                let [a, b, p] = args else {
                    return Err("usage: place(A, B, poles): the gain K that gives A - B K the eigenvalues poles (one input: B is a column)".into());
                };
                let am = self.mat(a, "place: A")?;
                let bm = self.mat(b, "place: B")?;
                let n = am.len();
                if am.iter().any(|r| r.len() != n) {
                    return Err("place: A must be square".into());
                }
                if bm.len() != n || bm[0].len() != 1 {
                    return Err(format!(
                        "place: B must be a column with {} entries (one input)",
                        n
                    ));
                }
                let poles = entries(&self.eval(p)?);
                if poles.len() != n {
                    return Err(format!("place: give {} poles, one per state", n));
                }
                // controllability matrix [B AB ... A^(n-1)B]
                let mut cols: Vec<Mat> = vec![bm.clone()];
                for k in 1..n {
                    cols.push(linalg::matmul(&am, &cols[k - 1])?);
                }
                let ctrb: Mat = (0..n)
                    .map(|i| cols.iter().map(|c| simplify(&c[i][0])).collect())
                    .collect();
                if simplify(&linalg::det(&ctrb)?).is_zero() {
                    return Err("place: (A, B) is not controllable: the matrix [B, A B, ..., A^(n-1) B] is singular, so some poles can't be moved".into());
                }
                // desired polynomial (s - p1)...(s - pn): coefficients low to high
                let mut c: Vec<Expr> = vec![Expr::one()];
                for p in &poles {
                    let mut nc = vec![Expr::zero(); c.len() + 1];
                    for (k, ck) in c.iter().enumerate() {
                        nc[k + 1] = add2(nc[k + 1].clone(), ck.clone());
                        nc[k] = sub(nc[k].clone(), mul2(ck.clone(), p.clone()));
                    }
                    c = nc.iter().map(|x| simplify(&expand(x))).collect();
                }
                if c.iter().any(|x| x.contains_const_i()) {
                    return Err("place: complex poles must come in conjugate pairs".into());
                }
                // phi(A) = sum c_k A^k
                let mut phi = vec![vec![Expr::zero(); n]; n];
                let mut ak = linalg::identity(n, n);
                for ck in &c {
                    for i in 0..n {
                        for j in 0..n {
                            phi[i][j] = add2(phi[i][j].clone(), mul2(ck.clone(), ak[i][j].clone()));
                        }
                    }
                    ak = linalg::matmul(&ak, &am)?;
                }
                let mut last = vec![vec![Expr::zero(); n]];
                last[0][n - 1] = Expr::one();
                let k = linalg::matmul(&linalg::matmul(&last, &linalg::inverse(&ctrb)?)?, &phi)?;
                let k: Vec<Expr> = k[0].iter().map(|x| simplify(&expand(x))).collect();
                self.note("Pole placement (Ackermann's formula): with u = -K x the closed loop is x' = (A - B K) x, and K = [0 ... 0 1] C^-1 p(A) gives A - B K the characteristic polynomial p(s) = (s - p1)...(s - pn), where C = [B, A B, ..., A^(n-1) B] is the controllability matrix. eig(A - B*K) checks it.");
                Ok(row(k))
            }
            "lqr" => {
                let [a, b, q, r] = args else {
                    return Err("usage: lqr(A, B, Q, R): the gain K of u = -K x that minimizes the integral of x' Q x + u' R u".into());
                };
                let (am, bm, qm, rm) = (self.eval(a)?, self.eval(b)?, self.eval(q)?, self.eval(r)?);
                let (af, bf, qf, rf) = (
                    fmatrix(&am, "lqr: A")?,
                    fmatrix(&bm, "lqr: B")?,
                    fmatrix(&qm, "lqr: Q")?,
                    fmatrix(&rm, "lqr: R")?,
                );
                let n = af.len();
                if af.iter().any(|r| r.len() != n)
                    || bf.len() != n
                    || qf.len() != n
                    || qf.iter().any(|r| r.len() != n)
                {
                    return Err("lqr: A and Q must be n by n and B must have n rows".into());
                }
                let m = bf[0].len();
                if rf.len() != m || rf.iter().any(|r| r.len() != m) {
                    return Err(format!(
                        "lqr: R must be {} by {} (one row and column per input)",
                        m, m
                    ));
                }
                let p = control::care(&af, &bf, &qf, &rf).ok_or("lqr: no stabilizing solution of the Riccati equation (is (A, B) stabilizable and Q positive semidefinite?)")?;
                let k = control::mmul(
                    &control::msolve(&rf, &control::mtrans(&bf))
                        .ok_or("lqr: R must be invertible")?,
                    &p,
                );
                let pe: Vec<Vec<Expr>> = p
                    .iter()
                    .map(|r| r.iter().map(|x| f10(*x)).collect())
                    .collect();
                self.note(format!(
                    "Linear-quadratic regulator: u = -K x minimizes the integral of x' Q x + u' R u (Q weighs the error in the states, R the effort). K = R^-1 B' P, where P solves the Riccati equation A' P + P A - P B R^-1 B' P + Q = 0; here P = {}. The closed loop A - B K is stable.",
                    show(&Expr::Matrix(pe))
                ));
                let ke: Vec<Vec<Expr>> = k
                    .iter()
                    .map(|r| r.iter().map(|x| f10(*x)).collect())
                    .collect();
                Ok(Expr::Matrix(ke))
            }
            "c2d" => {
                let (g, s, z, tn, method) = match args {
                    [g, s, z, t] => (g, s, z, t, "zoh".to_string()),
                    [g, s, z, t, m] => {
                        let Expr::Str(m) = self.eval(m)? else { return Err("c2d: the method is \"zoh\" or \"tustin\"".into()) };
                        (g, s, z, t, m)
                    }
                    _ => return Err("usage: c2d(G, s, z, T) or c2d(G, s, z, T, \"tustin\"): the discrete-time transfer function in z of G(s) sampled every T".into()),
                };
                let (s, z) = (ident(s, "c2d: s")?, ident(z, "c2d: z")?);
                let gx = self.eval_hidden(g, &[s.clone(), z.clone()])?;
                let t = self.eval(tn)?;
                let zv = Expr::sym(&z);
                match method.as_str() {
                    "tustin" => {
                        let sub_s = mul(vec![
                            Expr::int(2),
                            pow(t.clone(), Expr::int(-1)),
                            sub(zv.clone(), Expr::one()),
                            pow(add2(zv.clone(), Expr::one()), Expr::int(-1)),
                        ]);
                        let r = crate::ratfun::tidy(&simplify(&subst(&gx, &s, &sub_s)));
                        self.note("Tustin's rule (the bilinear transform): s is replaced by (2/T)(z - 1)/(z + 1), the trapezoidal rule for integration. It maps the left half plane onto the inside of the unit circle, so a stable G gives a stable discrete system, and it warps frequencies a little.");
                        Ok(r)
                    }
                    "zoh" => {
                        // G(z) = (z - 1)/z Z{ samples of the step response }
                        let y = time_response(&gx, &s, "t_c2d", true)
                            .map_err(|e| e.replace("step", "c2d"))?;
                        let n = "n_c2d";
                        let yn = simplify(&subst(&y, "t_c2d", &mul2(Expr::sym(n), t.clone())));
                        let yz = crate::transform::ztrans(&yn, n, &z)
                            .map_err(|e| format!("c2d: {}", e))?;
                        let r = simplify(&mul2(div(sub(zv.clone(), Expr::one()), zv.clone()), yz));
                        let r = crate::ratfun::tidy(&r);
                        self.note("Zero-order hold: the input is held constant over each sampling interval T, and the output is read every T. Then G(z) = (z - 1)/z Z{y(k T)}, with y the step response of G. A pole p of G becomes a pole e^(p T) of G(z).");
                        Ok(r)
                    }
                    other => Err(format!(
                        "c2d: the method is \"zoh\" or \"tustin\", not \"{}\"",
                        other
                    )),
                }
            }
            _ => unreachable!(),
        }
    }

    fn mat(&mut self, n: &Node, what: &str) -> R<Mat> {
        match self.eval(n)? {
            Expr::Matrix(m) => Ok(m),
            x if x.is_scalar() => Ok(vec![vec![x]]),
            x => Err(format!("{} must be a matrix, got {}", what, show(&x))),
        }
    }
}

/// The coefficients of p = num/den when both are polynomials in x with exact number
/// coefficients and den divides num exactly, lowest power first
fn exact_quotient(p: &Expr, x: &str, max_deg: usize) -> Option<Vec<Expr>> {
    use crate::cas;
    let (n, d) = crate::calc::num_den(p);
    if d.is_one() {
        return None;
    }
    let a = cas::exact_rats(&cas::poly_coeffs_upto(&expand(&n), x, max_deg)?)?;
    let b = cas::exact_rats(&cas::poly_coeffs_upto(&expand(&d), x, max_deg)?)?;
    let (q, r) = cas::rat_divmod(&a, &b)?;
    if !r.is_empty() {
        return None;
    }
    Some(
        q.into_iter()
            .map(|c| Expr::Num(crate::num::Number::from_big(c)))
            .collect(),
    )
}
