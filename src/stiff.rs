//! An implicit solver for stiff ODE systems: the 3-stage Radau IIA method
//! (order 5, L-stable) with simplified Newton iterations on the exact
//! Jacobian and step-size control by step doubling.

type R<T> = Result<T, String>;

const S6: f64 = 2.449_489_742_783_178; // sqrt(6)

fn tableau() -> ([f64; 3], [[f64; 3]; 3]) {
    let c = [(4.0 - S6) / 10.0, (4.0 + S6) / 10.0, 1.0];
    let a = [
        [
            (88.0 - 7.0 * S6) / 360.0,
            (296.0 - 169.0 * S6) / 1800.0,
            (-2.0 + 3.0 * S6) / 225.0,
        ],
        [
            (296.0 + 169.0 * S6) / 1800.0,
            (88.0 + 7.0 * S6) / 360.0,
            (-2.0 - 3.0 * S6) / 225.0,
        ],
        [(16.0 - S6) / 36.0, (16.0 + S6) / 36.0, 1.0 / 9.0],
    ];
    (c, a)
}

/// LU factorization with partial pivoting, in place; None when singular
pub(crate) fn lu(a: &mut [Vec<f64>]) -> Option<Vec<usize>> {
    let n = a.len();
    let mut p: Vec<usize> = (0..n).collect();
    for k in 0..n {
        let r = (k..n).max_by(|&i, &j| {
            a[i][k]
                .abs()
                .partial_cmp(&a[j][k].abs())
                .unwrap_or(std::cmp::Ordering::Equal)
        })?;
        if a[r][k] == 0.0 || !a[r][k].is_finite() {
            return None;
        }
        a.swap(k, r);
        p.swap(k, r);
        for i in k + 1..n {
            let f = a[i][k] / a[k][k];
            a[i][k] = f;
            for j in k + 1..n {
                a[i][j] -= f * a[k][j];
            }
        }
    }
    Some(p)
}

pub(crate) fn lu_solve(a: &[Vec<f64>], p: &[usize], b: &[f64]) -> Vec<f64> {
    let n = a.len();
    let mut x: Vec<f64> = p.iter().map(|&i| b[i]).collect();
    for i in 0..n {
        for j in 0..i {
            x[i] -= a[i][j] * x[j];
        }
    }
    for i in (0..n).rev() {
        for j in i + 1..n {
            x[i] -= a[i][j] * x[j];
        }
        x[i] /= a[i][i];
    }
    x
}

pub struct Stiff<'a> {
    pub f: &'a dyn Fn(f64, &[f64]) -> Vec<f64>,
    /// J[i][j] = d f_i / d y_j
    pub jac: &'a dyn Fn(f64, &[f64]) -> Vec<Vec<f64>>,
    pub rtol: f64,
    pub atol: f64,
}

impl Stiff<'_> {
    fn norm(&self, v: &[f64], y: &[f64]) -> f64 {
        let s: f64 = v
            .iter()
            .zip(y)
            .map(|(e, yi)| (e / (self.atol + self.rtol * yi.abs())).powi(2))
            .sum();
        (s / v.len().max(1) as f64).sqrt()
    }

    /// One Radau step of size h from (t, y); None when Newton does not converge
    fn step(&self, t: f64, y: &[f64], h: f64) -> Option<Vec<f64>> {
        let n = y.len();
        let (c, a) = tableau();
        let j = (self.jac)(t, y);
        let mut m = vec![vec![0.0; 3 * n]; 3 * n];
        for p in 0..3 {
            for q in 0..3 {
                for r in 0..n {
                    for s in 0..n {
                        m[p * n + r][q * n + s] =
                            -h * a[p][q] * j[r][s] + if p == q && r == s { 1.0 } else { 0.0 };
                    }
                }
            }
        }
        let piv = lu(&mut m)?;
        let mut zv = vec![0.0; 3 * n];
        let mut prev = f64::INFINITY;
        for _ in 0..10 {
            let fs: Vec<Vec<f64>> = (0..3)
                .map(|q| {
                    let yq: Vec<f64> = (0..n).map(|r| y[r] + zv[q * n + r]).collect();
                    (self.f)(t + c[q] * h, &yq)
                })
                .collect();
            let mut g = vec![0.0; 3 * n];
            for p in 0..3 {
                for r in 0..n {
                    let s: f64 = (0..3).map(|q| a[p][q] * fs[q][r]).sum();
                    g[p * n + r] = -(zv[p * n + r] - h * s);
                }
            }
            let dz = lu_solve(&m, &piv, &g);
            if dz.iter().any(|v| !v.is_finite()) {
                return None;
            }
            for (zi, d) in zv.iter_mut().zip(&dz) {
                *zi += d;
            }
            let dn = self.norm(&dz, y);
            if dn < 1e-3 {
                return Some((0..n).map(|r| y[r] + zv[2 * n + r]).collect());
            }
            if dn > 0.9 * prev && prev.is_finite() {
                return None;
            }
            prev = dn;
        }
        None
    }

    /// The solution from t0 to t1 at every accepted step (at most hmax apart)
    pub fn solve(&self, y0: &[f64], t0: f64, t1: f64, hmax: f64) -> R<Vec<(f64, Vec<f64>)>> {
        let dir = if t1 >= t0 { 1.0 } else { -1.0 };
        let span = (t1 - t0).abs();
        let mut out = vec![(t0, y0.to_vec())];
        if span == 0.0 {
            return Ok(out);
        }
        let hmax = hmax.min(span);
        let mut h = (span * 1e-4).min(hmax);
        let (mut t, mut y) = (t0, y0.to_vec());
        let mut steps = 0;
        while (t1 - t) * dir > 0.0 {
            steps += 1;
            if steps > 200_000 {
                return Err(format!(
                    "the stiff solver needs too many steps (stopped at t = {})",
                    t
                ));
            }
            if h < 1e-14 * t.abs().max(1.0) {
                return Err(format!(
                    "the stiff solver's step size shrank to nothing at t = {}: the solution may blow up there",
                    t
                ));
            }
            let left = (t1 - t).abs();
            let last = h >= left;
            let hs = if last { left } else { h } * dir;
            let big = self.step(t, &y, hs);
            let fine = self
                .step(t, &y, hs / 2.0)
                .and_then(|m| self.step(t + hs / 2.0, &m, hs / 2.0));
            let (Some(big), Some(fine)) = (big, fine) else {
                // Newton did not converge: try a much smaller step
                h = hs.abs() / 4.0;
                continue;
            };
            let diff: Vec<f64> = big.iter().zip(&fine).map(|(a, b)| a - b).collect();
            let scale: Vec<f64> = y
                .iter()
                .zip(&fine)
                .map(|(a, b)| a.abs().max(b.abs()))
                .collect();
            let err = self.norm(&diff, &scale) / 31.0;
            if !err.is_finite() {
                h = hs.abs() / 4.0;
                continue;
            }
            let fac = if err == 0.0 {
                4.0
            } else {
                (0.9 * err.powf(-1.0 / 6.0)).clamp(0.2, 4.0)
            };
            if err <= 1.0 {
                t = if last { t1 } else { t + hs };
                y = fine;
                out.push((t, y.clone()));
            }
            h = (hs.abs() * fac).min(hmax);
        }
        Ok(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stiff_decay() {
        // y' = -1000 (y - cos t): y follows cos t closely after a fast transient
        let f = |t: f64, y: &[f64]| vec![-1000.0 * (y[0] - t.cos())];
        let j = |_t: f64, _y: &[f64]| vec![vec![-1000.0]];
        let s = Stiff {
            f: &f,
            jac: &j,
            rtol: 1e-8,
            atol: 1e-10,
        };
        let out = s.solve(&[0.0], 0.0, 1.0, 1.0).unwrap();
        let (t, y) = out.last().unwrap();
        assert_eq!(*t, 1.0);
        // exact: (1e6 cos t + 1e3 sin t - 1e6 e^(-1000 t)) / (1e6 + 1)
        let exact = (1e6 * 1f64.cos() + 1e3 * 1f64.sin()) / (1e6 + 1.0);
        assert!((y[0] - exact).abs() < 1e-8, "{} vs {}", y[0], exact);
        assert!(out.len() < 400, "{} steps", out.len());
    }
}
