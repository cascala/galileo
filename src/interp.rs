//! Interpolation, splines, least-squares polynomials and the trapezoid rule
//! on data. Everything runs on `Number`, so exact data (integers, fractions,
//! decimals as typed) give exact results and floats give floats.

use crate::num::Number;
use std::cmp::Ordering;

type R<T> = Result<T, String>;

/// One cubic piece a + b (x − x0) + c (x − x0)^2 + d (x − x0)^3 on [x0, x1]
#[derive(Clone, Debug)]
pub struct Piece {
    pub x0: Number,
    pub x1: Number,
    pub c: [Number; 4],
}

impl Piece {
    pub fn at(&self, x: &Number) -> Number {
        let u = x.sub(&self.x0);
        let [a, b, c, d] = &self.c;
        d.mul(&u).add(c).mul(&u).add(b).mul(&u).add(a)
    }
}

fn q(a: &Number, b: &Number) -> Number {
    a.div(b).expect("nonzero step")
}

fn n(k: i128) -> Number {
    Number::int(k)
}

/// The data as (x, y) pairs sorted by x; equal x values are an error
pub fn sorted(xs: &[Number], ys: &[Number], f: &str) -> R<(Vec<Number>, Vec<Number>)> {
    if xs.len() != ys.len() {
        return Err(format!(
            "{}: xs and ys need the same length ({} and {})",
            f,
            xs.len(),
            ys.len()
        ));
    }
    let mut p: Vec<(Number, Number)> = xs.iter().cloned().zip(ys.iter().cloned()).collect();
    p.sort_by(|a, b| a.0.cmp_value(&b.0));
    for w in p.windows(2) {
        if w[0].0.cmp_value(&w[1].0) == Ordering::Equal {
            return Err(format!("{}: the x value {} appears twice", f, w[0].0));
        }
    }
    Ok(p.into_iter().unzip())
}

/// Straight lines between neighbouring points
pub fn linear(x: &[Number], y: &[Number]) -> Vec<Piece> {
    (0..x.len() - 1)
        .map(|i| {
            let h = x[i + 1].sub(&x[i]);
            Piece {
                x0: x[i].clone(),
                x1: x[i + 1].clone(),
                c: [y[i].clone(), q(&y[i + 1].sub(&y[i]), &h), n(0), n(0)],
            }
        })
        .collect()
}

/// End conditions of a cubic spline
#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Ends {
    /// second derivative 0 at both ends
    Natural,
    /// third derivative continuous at the second and second-to-last points
    NotAKnot,
}

/// The cubic spline through the points: pieces with matching value, slope and
/// curvature at every inner point. Needs at least 2 points; 2 give a line.
pub fn cubic(x: &[Number], y: &[Number], ends: Ends) -> Vec<Piece> {
    let m = x.len();
    if m == 2 {
        return linear(x, y);
    }
    let h: Vec<Number> = (0..m - 1).map(|i| x[i + 1].sub(&x[i])).collect();
    let s: Vec<Number> = (0..m - 1).map(|i| q(&y[i + 1].sub(&y[i]), &h[i])).collect();
    // unknowns: the second derivatives M_0 .. M_{m-1}
    let mut a = vec![vec![n(0); m]; m];
    let mut rhs = vec![n(0); m];
    for i in 1..m - 1 {
        a[i][i - 1] = h[i - 1].clone();
        a[i][i] = n(2).mul(&h[i - 1].add(&h[i]));
        a[i][i + 1] = h[i].clone();
        rhs[i] = n(6).mul(&s[i].sub(&s[i - 1]));
    }
    if ends == Ends::NotAKnot && m >= 4 {
        // (M1 − M0)/h0 = (M2 − M1)/h1, and the same at the right end
        a[0][0] = h[1].clone();
        a[0][1] = h[0].add(&h[1]).neg();
        a[0][2] = h[0].clone();
        let k = m - 1;
        a[k][k - 2] = h[k - 1].clone();
        a[k][k - 1] = h[k - 2].add(&h[k - 1]).neg();
        a[k][k] = h[k - 2].clone();
    } else if ends == Ends::NotAKnot {
        // three points: one parabola, so M0 = M1 = M2
        a[0][0] = n(1);
        a[0][1] = n(-1);
        a[2][1] = n(1);
        a[2][2] = n(-1);
    } else {
        a[0][0] = n(1);
        a[m - 1][m - 1] = n(1);
    }
    let mm = solve(a, rhs).expect("the spline system is nonsingular");
    (0..m - 1)
        .map(|i| {
            let b = s[i].sub(&q(&h[i].mul(&n(2).mul(&mm[i]).add(&mm[i + 1])), &n(6)));
            Piece {
                x0: x[i].clone(),
                x1: x[i + 1].clone(),
                c: [
                    y[i].clone(),
                    b,
                    q(&mm[i], &n(2)),
                    q(&mm[i + 1].sub(&mm[i]), &n(6).mul(&h[i])),
                ],
            }
        })
        .collect()
}

fn sign(v: &Number) -> i32 {
    match v.cmp_value(Number::zero()) {
        Ordering::Less => -1,
        Ordering::Equal => 0,
        Ordering::Greater => 1,
    }
}

/// Cubic pieces that keep the shape of the data: no overshoot, monotone
/// where the data are monotone (slopes from weighted harmonic means, set to 0
/// at a local maximum or minimum of the data).
pub fn monotone(x: &[Number], y: &[Number]) -> Vec<Piece> {
    let m = x.len();
    if m == 2 {
        return linear(x, y);
    }
    let h: Vec<Number> = (0..m - 1).map(|i| x[i + 1].sub(&x[i])).collect();
    let s: Vec<Number> = (0..m - 1).map(|i| q(&y[i + 1].sub(&y[i]), &h[i])).collect();
    let mut d = vec![n(0); m];
    for k in 1..m - 1 {
        if sign(&s[k - 1]) * sign(&s[k]) > 0 {
            let w1 = n(2).mul(&h[k]).add(&h[k - 1]);
            let w2 = h[k].add(&n(2).mul(&h[k - 1]));
            let den = q(&w1, &s[k - 1]).add(&q(&w2, &s[k]));
            d[k] = q(&n(3).mul(&h[k - 1].add(&h[k])), &den);
        }
    }
    let end = |h0: &Number, h1: &Number, s0: &Number, s1: &Number| -> Number {
        let v = q(&n(2).mul(h0).add(h1).mul(s0).sub(&h0.mul(s1)), &h0.add(h1));
        if sign(&v) != sign(s0) {
            n(0)
        } else if sign(s0) != sign(s1)
            && v.abs().cmp_value(n(3).mul(&s0.abs())) == Ordering::Greater
        {
            n(3).mul(s0)
        } else {
            v
        }
    };
    d[0] = end(&h[0], &h[1], &s[0], &s[1]);
    d[m - 1] = end(&h[m - 2], &h[m - 3], &s[m - 2], &s[m - 3]);
    (0..m - 1)
        .map(|i| {
            let c = q(&n(3).mul(&s[i]).sub(&n(2).mul(&d[i])).sub(&d[i + 1]), &h[i]);
            let e = q(&d[i].add(&d[i + 1]).sub(&n(2).mul(&s[i])), &h[i].mul(&h[i]));
            Piece {
                x0: x[i].clone(),
                x1: x[i + 1].clone(),
                c: [y[i].clone(), d[i].clone(), c, e],
            }
        })
        .collect()
}

/// The piece that holds t, or None outside [x_0, x_last]
pub fn locate<'a>(p: &'a [Piece], t: &Number) -> Option<&'a Piece> {
    let first = p.first()?;
    let last = p.last()?;
    if t.cmp_value(&first.x0) == Ordering::Less || t.cmp_value(&last.x1) == Ordering::Greater {
        return None;
    }
    p.iter().find(|pc| t.cmp_value(&pc.x1) != Ordering::Greater)
}

/// The value of the nearest data point (the right one at a tie)
pub fn nearest(x: &[Number], y: &[Number], t: &Number) -> Option<Number> {
    let last = x.len() - 1;
    if t.cmp_value(&x[0]) == Ordering::Less || t.cmp_value(&x[last]) == Ordering::Greater {
        return None;
    }
    let mut best = 0;
    for i in 1..x.len() {
        let di = t.sub(&x[i]).abs();
        let db = t.sub(&x[best]).abs();
        if di.cmp_value(&db) != Ordering::Greater {
            best = i;
        }
    }
    Some(y[best].clone())
}

/// Gaussian elimination on Numbers: exact for exact entries. Pivots on the
/// largest entry, so floats stay as accurate as the data allow. None when singular.
pub fn solve(mut a: Vec<Vec<Number>>, mut b: Vec<Number>) -> Option<Vec<Number>> {
    let m = b.len();
    for c in 0..m {
        let p = (c..m).filter(|&r| !a[r][c].is_zero()).max_by(|&r, &s| {
            a[r][c]
                .to_f64()
                .abs()
                .partial_cmp(&a[s][c].to_f64().abs())
                .unwrap_or(Ordering::Equal)
        })?;
        a.swap(c, p);
        b.swap(c, p);
        for r in c + 1..m {
            if a[r][c].is_zero() {
                continue;
            }
            let f = a[r][c].div(&a[c][c])?;
            for k in c..m {
                let v = a[r][k].sub(&f.mul(&a[c][k]));
                a[r][k] = v;
            }
            let v = b[r].sub(&f.mul(&b[c]));
            b[r] = v;
        }
    }
    let mut x = vec![n(0); m];
    for r in (0..m).rev() {
        let mut v = b[r].clone();
        for k in r + 1..m {
            v = v.sub(&a[r][k].mul(&x[k]));
        }
        x[r] = v.div(&a[r][r])?;
    }
    Some(x)
}

/// Least-squares polynomial of degree d: coefficients c0 .. cd of
/// c0 + c1 x + ... + cd x^d. Exact data are solved exactly (normal
/// equations over the rationals); floats by Householder QR.
pub fn polyfit(x: &[Number], y: &[Number], d: usize) -> Option<Vec<Number>> {
    let floats = x.iter().chain(y).any(|v| !v.is_exact());
    if floats {
        let xf: Vec<f64> = x.iter().map(|v| v.to_f64()).collect();
        let yf: Vec<f64> = y.iter().map(|v| v.to_f64()).collect();
        return qr_fit(&xf, &yf, d).map(|c| c.into_iter().map(Number::Float).collect());
    }
    let p: Vec<Vec<Number>> = x
        .iter()
        .map(|xi| {
            let mut row = vec![n(1)];
            for k in 1..=d {
                let v = row[k - 1].mul(xi);
                row.push(v);
            }
            row
        })
        .collect();
    let mut a = vec![vec![n(0); d + 1]; d + 1];
    let mut b = vec![n(0); d + 1];
    for (row, yi) in p.iter().zip(y) {
        for j in 0..=d {
            b[j] = b[j].add(&row[j].mul(yi));
            for k in 0..=d {
                a[j][k] = a[j][k].add(&row[j].mul(&row[k]));
            }
        }
    }
    solve(a, b)
}

fn qr_fit(x: &[f64], y: &[f64], d: usize) -> Option<Vec<f64>> {
    let m = x.len();
    let k = d + 1;
    // scale x to [-1, 1] for conditioning, fit there, then convert back
    let (lo, hi) = x
        .iter()
        .fold((f64::INFINITY, f64::NEG_INFINITY), |(a, b), v| {
            (a.min(*v), b.max(*v))
        });
    let (mid, half) = ((hi + lo) / 2.0, ((hi - lo) / 2.0).max(f64::MIN_POSITIVE));
    let mut a: Vec<Vec<f64>> = x
        .iter()
        .map(|xi| {
            let u = (xi - mid) / half;
            (0..k).map(|j| u.powi(j as i32)).collect()
        })
        .collect();
    let mut b = y.to_vec();
    for c in 0..k {
        let norm: f64 = (c..m).map(|r| a[r][c] * a[r][c]).sum::<f64>().sqrt();
        if norm == 0.0 {
            return None;
        }
        let alpha = if a[c][c] > 0.0 { -norm } else { norm };
        let mut v: Vec<f64> = (c..m).map(|r| a[r][c]).collect();
        v[0] -= alpha;
        let vv: f64 = v.iter().map(|t| t * t).sum();
        if vv == 0.0 {
            continue;
        }
        for j in c..k {
            let dot: f64 = (c..m).map(|r| v[r - c] * a[r][j]).sum();
            let f = 2.0 * dot / vv;
            for r in c..m {
                a[r][j] -= f * v[r - c];
            }
        }
        let dot: f64 = (c..m).map(|r| v[r - c] * b[r]).sum();
        let f = 2.0 * dot / vv;
        for r in c..m {
            b[r] -= f * v[r - c];
        }
    }
    let mut u = vec![0.0; k];
    for r in (0..k).rev() {
        if a[r][r] == 0.0 {
            return None;
        }
        let mut v = b[r];
        for j in r + 1..k {
            v -= a[r][j] * u[j];
        }
        u[r] = v / a[r][r];
    }
    // p(x) = sum u_j ((x − mid)/half)^j, expanded in powers of x
    let mut c = vec![0.0; k];
    let mut basis = vec![1.0]; // ((x − mid)/half)^j as coefficients in x
    for (j, uj) in u.iter().enumerate() {
        if j > 0 {
            let mut next = vec![0.0; basis.len() + 1];
            for (i, b) in basis.iter().enumerate() {
                next[i + 1] += b / half;
                next[i] -= b * mid / half;
            }
            basis = next;
        }
        for (i, b) in basis.iter().enumerate() {
            c[i] += uj * b;
        }
    }
    Some(c)
}

/// Trapezoid rule: sum of (x_{i+1} − x_i)(y_i + y_{i+1})/2
pub fn trapz(x: &[Number], y: &[Number]) -> Number {
    let mut s = n(0);
    for i in 0..x.len() - 1 {
        s = s.add(&x[i + 1].sub(&x[i]).mul(&y[i].add(&y[i + 1])));
    }
    q(&s, &n(2))
}

#[cfg(test)]
mod tests {
    use super::*;
    fn ns(v: &[i128]) -> Vec<Number> {
        v.iter().map(|k| Number::int(*k)).collect()
    }

    #[test]
    fn natural_spline_is_exact() {
        let x = ns(&[0, 1, 2]);
        let y = ns(&[0, 1, 0]);
        let p = cubic(&x, &y, Ends::Natural);
        assert_eq!(
            p[0].at(&Number::rat(1, 2).unwrap()),
            Number::rat(11, 16).unwrap()
        );
    }

    #[test]
    fn not_a_knot_reproduces_cubics() {
        let x = ns(&[0, 1, 3, 4, 7]);
        let y: Vec<Number> = x.iter().map(|v| v.mul(v).mul(v)).collect();
        let p = cubic(&x, &y, Ends::NotAKnot);
        let t = Number::rat(5, 2).unwrap();
        assert_eq!(locate(&p, &t).unwrap().at(&t), t.mul(&t).mul(&t));
    }

    #[test]
    fn exact_polyfit() {
        let x = ns(&[0, 1, 2, 3]);
        let y = ns(&[1, 3, 7, 13]); // x^2 + x + 1
        assert_eq!(polyfit(&x, &y, 2).unwrap(), ns(&[1, 1, 1]));
    }

    #[test]
    fn float_polyfit() {
        let x: Vec<Number> = (0..6).map(|k| Number::Float(k as f64)).collect();
        let y: Vec<Number> = x
            .iter()
            .map(|v| Number::Float(2.0 - 3.0 * v.to_f64() + 0.5 * v.to_f64().powi(2)))
            .collect();
        let c = polyfit(&x, &y, 2).unwrap();
        for (a, b) in c.iter().zip([2.0, -3.0, 0.5]) {
            assert!((a.to_f64() - b).abs() < 1e-12);
        }
    }

    #[test]
    fn monotone_has_no_overshoot() {
        let x = ns(&[0, 1, 2, 3]);
        let y = ns(&[0, 0, 1, 1]);
        let p = monotone(&x, &y);
        for k in 0..=30 {
            let t = Number::rat(k, 10).unwrap();
            let v = locate(&p, &t).unwrap().at(&t).to_f64();
            assert!((0.0..=1.0).contains(&v), "{} at {}", v, k);
        }
    }
}
