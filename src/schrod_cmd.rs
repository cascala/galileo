//! The Schrödinger equation on a grid: schrodinger(V, x, a, b, N) finds the energy
//! levels and wavefunctions of a particle in a potential V(x) between walls at
//! a and b (finite differences, hbar = m = 1), and evolve(psi0, H, t) moves a
//! state forward in time, psi(t) = e^(-i H t) psi0, by expanding it in the
//! eigenvectors of H.

use crate::commands::ident;
use crate::eval::{R, Session};
use crate::expr::{Const, Expr, Obj};
use crate::numeric::{compile, run};
use crate::parser::Node;
use std::rc::Rc;

const NAMES: &[&str] = &["schrodinger", "evolve"];

fn record(v: Vec<(&str, Expr)>) -> Expr {
    Expr::Obj(Rc::new(Obj::Record(
        v.into_iter().map(|(k, x)| (k.to_string(), x)).collect(),
    )))
}

fn floats_row(v: &[f64]) -> Expr {
    Expr::Matrix(vec![v.iter().map(|&x| Expr::float(x)).collect()])
}

fn complex(re: f64, im: f64) -> Expr {
    if im == 0.0 {
        Expr::float(re)
    } else {
        crate::build::add2(
            Expr::float(re),
            crate::build::mul2(Expr::float(im), Expr::Const(Const::I)),
        )
    }
}

/// Householder reduction of a symmetric matrix to tridiagonal form (tred2):
/// a becomes the orthogonal transform, d the diagonal, e the subdiagonal (e[0] = 0)
fn tred2(a: &mut [Vec<f64>], d: &mut [f64], e: &mut [f64]) {
    let n = a.len();
    for i in (1..n).rev() {
        let l = i - 1;
        let mut h = 0.0;
        if l > 0 {
            let scale: f64 = (0..=l).map(|k| a[i][k].abs()).sum();
            if scale == 0.0 {
                e[i] = a[i][l];
            } else {
                for k in 0..=l {
                    a[i][k] /= scale;
                    h += a[i][k] * a[i][k];
                }
                let f = a[i][l];
                let g = if f >= 0.0 { -h.sqrt() } else { h.sqrt() };
                e[i] = scale * g;
                h -= f * g;
                a[i][l] = f - g;
                let mut f = 0.0;
                for j in 0..=l {
                    a[j][i] = a[i][j] / h;
                    let mut g = 0.0;
                    for k in 0..=j {
                        g += a[j][k] * a[i][k];
                    }
                    for k in j + 1..=l {
                        g += a[k][j] * a[i][k];
                    }
                    e[j] = g / h;
                    f += e[j] * a[i][j];
                }
                let hh = f / (h + h);
                for j in 0..=l {
                    let f = a[i][j];
                    let g = e[j] - hh * f;
                    e[j] = g;
                    for k in 0..=j {
                        a[j][k] -= f * e[k] + g * a[i][k];
                    }
                }
            }
        } else {
            e[i] = a[i][l];
        }
        d[i] = h;
    }
    d[0] = 0.0;
    e[0] = 0.0;
    for i in 0..n {
        if d[i] != 0.0 {
            for j in 0..i {
                let mut g = 0.0;
                for k in 0..i {
                    g += a[i][k] * a[k][j];
                }
                for k in 0..i {
                    a[k][j] -= g * a[k][i];
                }
            }
        }
        d[i] = a[i][i];
        a[i][i] = 1.0;
        for j in 0..i {
            a[j][i] = 0.0;
            a[i][j] = 0.0;
        }
    }
}

/// Implicit QL on a symmetric tridiagonal matrix (tqli): d the diagonal, e the
/// subdiagonal with e[i] beside d[i] (e[0] unused); z collects the eigenvectors
/// in its columns. None if it does not converge.
fn tqli(d: &mut [f64], e: &mut [f64], z: &mut [Vec<f64>]) -> Option<()> {
    let n = d.len();
    for i in 1..n {
        e[i - 1] = e[i];
    }
    if n > 0 {
        e[n - 1] = 0.0;
    }
    for l in 0..n {
        let mut iter = 0;
        loop {
            let mut m = l;
            while m + 1 < n {
                let dd = d[m].abs() + d[m + 1].abs();
                if e[m].abs() <= f64::EPSILON * dd {
                    break;
                }
                m += 1;
            }
            if m == l {
                break;
            }
            iter += 1;
            if iter > 60 {
                return None;
            }
            let mut g = (d[l + 1] - d[l]) / (2.0 * e[l]);
            let mut r = g.hypot(1.0);
            g = d[m] - d[l] + e[l] / (g + if g >= 0.0 { r.abs() } else { -r.abs() });
            let (mut s, mut c, mut p) = (1.0, 1.0, 0.0);
            let mut i = m;
            let mut early = false;
            while i > l {
                i -= 1;
                let mut f = s * e[i];
                let b = c * e[i];
                r = f.hypot(g);
                e[i + 1] = r;
                if r == 0.0 {
                    d[i + 1] -= p;
                    e[m] = 0.0;
                    early = true;
                    break;
                }
                s = f / r;
                c = g / r;
                g = d[i + 1] - p;
                r = (d[i] - g) * s + 2.0 * c * b;
                p = s * r;
                d[i + 1] = g + p;
                g = c * r - b;
                for row in z.iter_mut() {
                    f = row[i + 1];
                    row[i + 1] = s * row[i] + c * f;
                    row[i] = c * row[i] - s * f;
                }
            }
            if early {
                continue;
            }
            d[l] -= p;
            e[l] = g;
            e[m] = 0.0;
        }
    }
    Some(())
}

/// Eigenvalues (ascending) and eigenvectors (columns) of a real symmetric matrix
pub fn sym_eig(a: &[Vec<f64>]) -> Option<(Vec<f64>, Vec<Vec<f64>>)> {
    let n = a.len();
    let mut z = a.to_vec();
    let (mut d, mut e) = (vec![0.0; n], vec![0.0; n]);
    tred2(&mut z, &mut d, &mut e);
    tqli(&mut d, &mut e, &mut z)?;
    let mut idx: Vec<usize> = (0..n).collect();
    idx.sort_by(|&i, &j| d[i].total_cmp(&d[j]));
    let vals = idx.iter().map(|&i| d[i]).collect();
    let vecs = (0..n)
        .map(|r| idx.iter().map(|&i| z[r][i]).collect())
        .collect();
    Some((vals, vecs))
}

impl Session {
    pub(crate) fn schrod_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        if !NAMES.contains(&f) {
            return None;
        }
        Some(match f {
            "schrodinger" => self.schrodinger(args),
            _ => self.evolve(args),
        })
    }

    fn qnum(&mut self, n: &Node, what: &str) -> R<f64> {
        let v = self.eval(n)?;
        crate::calc::evalf(&v)
            .num()
            .map(|x| x.to_f64())
            .filter(|x| x.is_finite())
            .ok_or_else(|| format!("{} must be a number", what))
    }

    /// a numeric real matrix
    fn qmatrix(&mut self, e: &Expr, what: &str) -> R<Vec<Vec<f64>>> {
        let Expr::Matrix(m) = e else {
            return Err(format!("{} must be a matrix", what));
        };
        m.iter()
            .map(|r| {
                r.iter()
                    .map(|x| {
                        crate::calc::evalf(x)
                            .num()
                            .map(|v| v.to_f64())
                            .filter(|v| v.is_finite())
                            .ok_or_else(|| format!("{} must hold real numbers", what))
                    })
                    .collect()
            })
            .collect()
    }

    fn schrodinger(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: schrodinger(V, x, a, b) or schrodinger(V, x, a, b, N): energy levels and wavefunctions in the potential V(x) between walls at a and b, on N grid points (default 200)";
        let (v, x, a, b, n) = match args {
            [v, x, a, b] => (v, x, a, b, None),
            [v, x, a, b, n] => (v, x, a, b, Some(n)),
            _ => return Err(usage.into()),
        };
        let x = ident(x, "schrodinger: x")?;
        let (a, b) = (
            self.qnum(a, "schrodinger: a")?,
            self.qnum(b, "schrodinger: b")?,
        );
        if b <= a {
            return Err("schrodinger: the right wall b must lie to the right of a".into());
        }
        let n = match n {
            Some(n) => self.qnum(n, "schrodinger: N")?,
            None => 200.0,
        };
        if n.fract() != 0.0 || !(3.0..=2000.0).contains(&n) {
            return Err("schrodinger: N is a whole number of grid points from 3 to 2000".into());
        }
        let n = n as usize;
        let ve = self.eval_hidden(v, std::slice::from_ref(&x))?;
        let free: Vec<String> = ve.symbols().into_iter().filter(|s| *s != x).collect();
        if !free.is_empty() {
            return Err(format!(
                "schrodinger: give values to {} first",
                free.join(", ")
            ));
        }
        let code = compile(&ve, &[x.as_str()]);
        let h = (b - a) / (n + 1) as f64;
        let xs: Vec<f64> = (1..=n).map(|i| a + i as f64 * h).collect();
        let vs: Vec<f64> = xs.iter().map(|&p| run(&code, &[p])).collect();
        if vs.iter().any(|v| !v.is_finite()) {
            return Err("schrodinger: the potential has no finite value at some grid point".into());
        }
        // -1/2 psi'' + V psi: 1/h^2 + V on the diagonal, -1/(2 h^2) beside it
        let k = 1.0 / (h * h);
        let mut d: Vec<f64> = vs.iter().map(|v| k + v).collect();
        let mut e = vec![-k / 2.0; n];
        e[0] = 0.0;
        let mut z: Vec<Vec<f64>> = (0..n)
            .map(|i| (0..n).map(|j| if i == j { 1.0 } else { 0.0 }).collect())
            .collect();
        tqli(&mut d, &mut e, &mut z)
            .ok_or("schrodinger: the eigenvalue iteration did not converge")?;
        let mut idx: Vec<usize> = (0..n).collect();
        idx.sort_by(|&i, &j| d[i].total_cmp(&d[j]));
        let energies: Vec<f64> = idx.iter().map(|&i| d[i]).collect();
        // columns scaled so that sum |psi|^2 h = 1, each starting with a positive lobe
        let scale = 1.0 / h.sqrt();
        let cols: Vec<Vec<f64>> = idx
            .iter()
            .map(|&c| {
                let col: Vec<f64> = (0..n).map(|r| z[r][c] * scale).collect();
                let big = col.iter().fold(0.0f64, |m, v| m.max(v.abs()));
                let first = col
                    .iter()
                    .find(|v| v.abs() > 1e-3 * big)
                    .copied()
                    .unwrap_or(1.0);
                let s = if first < 0.0 { -1.0 } else { 1.0 };
                col.into_iter().map(|v| s * v).collect()
            })
            .collect();
        let psi = Expr::Matrix(
            (0..n)
                .map(|r| cols.iter().map(|c| Expr::float(c[r])).collect())
                .collect(),
        );
        let hm = Expr::Matrix(
            (0..n)
                .map(|i| {
                    (0..n)
                        .map(|j| {
                            Expr::float(if i == j {
                                k + vs[i]
                            } else if i.abs_diff(j) == 1 {
                                -k / 2.0
                            } else {
                                0.0
                            })
                        })
                        .collect()
                })
                .collect(),
        );
        self.note(format!(
            "The Schrödinger equation -1/2 ψ'' + V ψ = E ψ (ħ = m = 1) on {} grid points between walls at {} and {} (ψ = 0 there), spacing h = {}: ψ'' becomes (ψ(i-1) - 2ψ(i) + ψ(i+1))/h², so H is a matrix with 1/h² + V on the diagonal and -1/(2h²) beside it, and the energies are its eigenvalues. x holds the grid points, E the energies from the lowest up, psi the wavefunctions in columns (scaled so that the sum of |ψ|² h is 1), H the matrix. The lowest levels are accurate; levels whose wavefunction wiggles on the scale of h are not.",
            n,
            crate::print::show(&Expr::float(a)),
            crate::print::show(&Expr::float(b)),
            crate::print::show(&Expr::float(h))
        ));
        Ok(record(vec![
            ("x", floats_row(&xs)),
            ("E", floats_row(&energies)),
            ("psi", psi),
            ("H", hm),
        ]))
    }

    fn evolve(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: evolve(psi0, H, t): the state psi0 after time t under the Hamiltonian H (a real symmetric matrix, or the result of schrodinger), hbar = 1; t can be a list of times";
        let [p, hn, tn] = args else {
            return Err(usage.into());
        };
        let psi0 = self.eval(p)?;
        let hv = self.eval(hn)?;
        let hv = match &hv {
            Expr::Obj(o) => match &**o {
                Obj::Record(fs) => fs
                    .iter()
                    .find(|f| f.0 == "H")
                    .map(|f| f.1.clone())
                    .ok_or("evolve: the record has no H")?,
                _ => return Err(usage.into()),
            },
            _ => hv,
        };
        let hm = self.qmatrix(&hv, "evolve: H")?;
        let n = hm.len();
        if hm.iter().any(|r| r.len() != n) {
            return Err("evolve: H must be a square matrix".into());
        }
        let big = hm.iter().flatten().fold(0.0f64, |m, v| m.max(v.abs()));
        for i in 0..n {
            for j in 0..i {
                if (hm[i][j] - hm[j][i]).abs() > 1e-9 * big.max(1.0) {
                    return Err(
                        "evolve: H must be symmetric (real and equal to its transpose)".into(),
                    );
                }
            }
        }
        let Expr::Matrix(pm) = &psi0 else {
            return Err("evolve: psi0 must be a vector".into());
        };
        let column = pm.len() > 1;
        let entries: Vec<&Expr> = pm.iter().flatten().collect();
        if entries.len() != n || !(pm.len() == 1 || pm.iter().all(|r| r.len() == 1)) {
            return Err(format!(
                "evolve: psi0 must be a vector of {} entries, one per row of H",
                n
            ));
        }
        let c0: Vec<crate::cnum::C> = entries
            .iter()
            .map(|x| crate::cnum::ceval(x, &[]).ok_or("evolve: psi0 must hold numbers"))
            .collect::<Result<_, _>>()?;
        let times: Vec<f64> = match self.eval(tn)? {
            Expr::Matrix(m) => m
                .iter()
                .flatten()
                .map(|x| crate::calc::evalf(x).num().map(|v| v.to_f64()))
                .collect::<Option<_>>()
                .ok_or("evolve: t must be a number or a list of numbers")?,
            v => vec![
                crate::calc::evalf(&v)
                    .num()
                    .map(|x| x.to_f64())
                    .ok_or("evolve: t must be a number or a list of numbers")?,
            ],
        };
        let (vals, vecs) =
            sym_eig(&hm).ok_or("evolve: the eigenvalue iteration did not converge")?;
        // coefficients of psi0 in the eigenvectors: c_k = v_k . psi0
        let coef: Vec<(f64, f64)> = (0..n)
            .map(|k| {
                (0..n).fold((0.0, 0.0), |s, r| {
                    (s.0 + vecs[r][k] * c0[r].re, s.1 + vecs[r][k] * c0[r].im)
                })
            })
            .collect();
        let state = |t: f64| -> Vec<Expr> {
            // each coefficient turns by e^(-i E_k t)
            let turned: Vec<(f64, f64)> = coef
                .iter()
                .zip(&vals)
                .map(|(&(re, im), &e)| {
                    let (c, s) = ((e * t).cos(), -(e * t).sin());
                    (re * c - im * s, re * s + im * c)
                })
                .collect();
            let parts: Vec<(f64, f64)> = (0..n)
                .map(|r| {
                    turned.iter().enumerate().fold((0.0, 0.0), |s, (k, c)| {
                        (s.0 + vecs[r][k] * c.0, s.1 + vecs[r][k] * c.1)
                    })
                })
                .collect();
            // rounding noise far below the size of the state is zero
            let big = parts.iter().fold(0.0f64, |m, p| m.max(p.0.hypot(p.1)));
            let tiny = |v: f64| if v.abs() < 1e-13 * big { 0.0 } else { v };
            parts
                .into_iter()
                .map(|(re, im)| complex(tiny(re), tiny(im)))
                .collect()
        };
        self.note("ψ(t) = e^(-iHt) ψ0 (ħ = 1): ψ0 is written in the eigenvectors of H, ψ0 = Σ c_k v_k, and each part turns in the complex plane at its own rate, ψ(t) = Σ c_k e^(-i E_k t) v_k. The probabilities |c_k|² stay the same, so the norm and the mean energy are conserved.");
        if times.len() == 1 {
            let s = state(times[0]);
            return Ok(if column {
                Expr::Matrix(s.into_iter().map(|x| vec![x]).collect())
            } else {
                Expr::Matrix(vec![s])
            });
        }
        Ok(Expr::Matrix(times.iter().map(|&t| state(t)).collect()))
    }
}
