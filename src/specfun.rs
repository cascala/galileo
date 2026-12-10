//! Numeric values of the special functions of mathematical physics: the Airy
//! functions, complete and incomplete elliptic integrals (through Carlson's
//! symmetric forms), the Jacobi elliptic functions sn, cn, dn, the
//! hypergeometric functions 0F1, 1F1 and 2F1, and the Lambert W function.
//!
//! Everything here works on f64 and gives NaN where a value is undefined or
//! not real. The exact values, symmetries and derivatives live in
//! `special.rs`, which calls these functions for decimal arguments.

use crate::special::gamma;
use std::f64::consts::PI;

// ---------- Airy functions ----------

/// Ai(0) and -Ai'(0)
const AI0: f64 = 0.355_028_053_887_817_2;
const AIP0: f64 = 0.258_819_403_792_806_8;

/// [Ai(x), Ai'(x), Bi(x), Bi'(x)]
pub fn airy(x: f64) -> [f64; 4] {
    if x.is_nan() {
        return [f64::NAN; 4];
    }
    if x == f64::INFINITY {
        return [0.0, 0.0, f64::INFINITY, f64::INFINITY];
    }
    if x == f64::NEG_INFINITY {
        return [0.0, f64::NAN, 0.0, f64::NAN];
    }
    if x < -8.0 {
        return airy_negative(-x);
    }
    let s3 = 3f64.sqrt();
    let start_ai = [AI0, -AIP0];
    let start_bi = [s3 * AI0, s3 * AIP0];
    let bi = taylor_steps(start_bi, x);
    let ai = if x > 1.0 {
        // Ai is the solution that decays, so stepping forward would let Bi
        // swamp it; use Ai(x) = sqrt(x/3)/pi K_(1/3)(zeta) instead
        let z = 2.0 / 3.0 * x.powf(1.5);
        [
            (x / 3.0).sqrt() / PI * bessel_k_frac(1.0 / 3.0, z),
            -x / (PI * s3) * bessel_k_frac(2.0 / 3.0, z),
        ]
    } else {
        taylor_steps(start_ai, x)
    };
    [ai[0], ai[1], bi[0], bi[1]]
}

/// Solves y'' = x y from x = 0 to `to`, starting from [y(0), y'(0)], with
/// Taylor steps of length at most 1/2
fn taylor_steps(start: [f64; 2], to: f64) -> [f64; 2] {
    let n = (to.abs() / 0.5).ceil().max(1.0) as usize;
    let h = to / n as f64;
    let (mut y, mut yp) = (start[0], start[1]);
    for k in 0..n {
        let x0 = k as f64 * h;
        // a_(j+2) = (x0 a_j + a_(j-1)) / ((j + 2)(j + 1))
        let mut a = vec![y, yp];
        let (mut val, mut der) = (y + yp * h, yp);
        let mut hp = h; // h^(j+1)
        let mut small = 0;
        for j in 0..200usize {
            let prev = if j == 0 { 0.0 } else { a[j - 1] };
            let next = (x0 * a[j] + prev) / ((j + 2) as f64 * (j + 1) as f64);
            a.push(next);
            // term a_(j+2) h^(j+2) in y, (j+2) a_(j+2) h^(j+1) in y'
            der += (j + 2) as f64 * next * hp;
            hp *= h;
            let t = next * hp;
            val += t;
            // a few small terms in a row: one alone may be a zero coefficient
            if t.abs() < 1e-18 * val.abs().max(1e-300)
                && (next * hp / h).abs() < 1e-18 * der.abs().max(1e-300)
            {
                small += 1;
                if small >= 3 {
                    break;
                }
            } else {
                small = 0;
            }
        }
        y = val;
        yp = der;
    }
    [y, yp]
}

/// K_nu(z) for z > 0 from K_nu(z) = integral over t >= 0 of e^(-z cosh t) cosh(nu t):
/// the trapezoid rule is exponentially accurate on it
fn bessel_k_frac(nu: f64, z: f64) -> f64 {
    let h = (1.0 / (3.0 * z.sqrt())).min(0.1);
    // e^(-z) times the integral of e^(-z (cosh t - 1)) cosh(nu t)
    let mut s = 0.5;
    let mut k = 1;
    loop {
        let t = k as f64 * h;
        let v = (-z * (t.cosh() - 1.0) + nu * t).exp() * 0.5 * (1.0 + (-2.0 * nu * t).exp());
        s += v;
        if v < 1e-18 * s || k > 200_000 {
            break;
        }
        k += 1;
    }
    (-z).exp() * s * h
}

/// Ai, Ai', Bi, Bi' at x = -z for z > 8, from the asymptotic series
fn airy_negative(z: f64) -> [f64; 4] {
    let zeta = 2.0 / 3.0 * z.powf(1.5);
    // u_k and v_k: u_k = (6k-5)(6k-3)(6k-1) / ((2k-1) 216 k) u_(k-1), v_k = -(6k+1)/(6k-1) u_k
    let (mut pu, mut qu, mut pv, mut qv) = (0.0, 0.0, 0.0, 0.0);
    let mut u = 1.0;
    let mut zk = 1.0; // zeta^-k
    let mut last = f64::INFINITY;
    for k in 0..60usize {
        if k > 0 {
            let kf = k as f64;
            u *= (6.0 * kf - 5.0) * (6.0 * kf - 3.0) * (6.0 * kf - 1.0)
                / ((2.0 * kf - 1.0) * 216.0 * kf);
            zk /= zeta;
        }
        let v = if k == 0 {
            1.0
        } else {
            -(6.0 * k as f64 + 1.0) / (6.0 * k as f64 - 1.0) * u
        };
        let tu = u * zk;
        if tu.abs() > last {
            break; // the series is asymptotic: stop at its smallest term
        }
        last = tu.abs();
        // sum over k of (-1)^j u_(2j) zeta^(-2j) and (-1)^j u_(2j+1) zeta^(-2j-1)
        let sign = if (k / 2) % 2 == 0 { 1.0 } else { -1.0 };
        if k % 2 == 0 {
            pu += sign * tu;
            pv += sign * v * zk;
        } else {
            qu += sign * tu;
            qv += sign * v * zk;
        }
        if tu.abs() < 1e-18 {
            break;
        }
    }
    let th = zeta - PI / 4.0;
    let (s, c) = th.sin_cos();
    let a = 1.0 / (PI.sqrt() * z.powf(0.25));
    let b = z.powf(0.25) / PI.sqrt();
    [
        a * (c * pu + s * qu),
        b * (s * pv - c * qv),
        a * (-s * pu + c * qu),
        b * (c * pv + s * qv),
    ]
}

// ---------- Carlson's symmetric elliptic integrals ----------

/// R_F(x, y, z), for x, y, z >= 0 with at most one of them 0
pub fn carlson_rf(x: f64, y: f64, z: f64) -> f64 {
    if x < 0.0 || y < 0.0 || z < 0.0 || [x, y, z].iter().filter(|v| **v == 0.0).count() > 1 {
        return f64::NAN;
    }
    let (mut x, mut y, mut z) = (x, y, z);
    for _ in 0..200 {
        let (sx, sy, sz) = (x.sqrt(), y.sqrt(), z.sqrt());
        let lam = sx * (sy + sz) + sy * sz;
        x = 0.25 * (x + lam);
        y = 0.25 * (y + lam);
        z = 0.25 * (z + lam);
        let ave = (x + y + z) / 3.0;
        let (dx, dy, dz) = ((ave - x) / ave, (ave - y) / ave, (ave - z) / ave);
        if dx.abs().max(dy.abs()).max(dz.abs()) < 1e-4 {
            let e2 = dx * dy - dz * dz;
            let e3 = dx * dy * dz;
            return (1.0 + (e2 / 24.0 - 0.1 - 3.0 / 44.0 * e3) * e2 + e3 / 14.0) / ave.sqrt();
        }
    }
    f64::NAN
}

/// R_D(x, y, z), for x, y >= 0 (not both 0) and z > 0
pub fn carlson_rd(x: f64, y: f64, z: f64) -> f64 {
    if x < 0.0 || y < 0.0 || z <= 0.0 || x + y == 0.0 {
        return f64::NAN;
    }
    let (mut x, mut y, mut z) = (x, y, z);
    let (mut sum, mut fac) = (0.0, 1.0);
    for _ in 0..200 {
        let (sx, sy, sz) = (x.sqrt(), y.sqrt(), z.sqrt());
        let lam = sx * (sy + sz) + sy * sz;
        sum += fac / (sz * (z + lam));
        fac *= 0.25;
        x = 0.25 * (x + lam);
        y = 0.25 * (y + lam);
        z = 0.25 * (z + lam);
        let ave = 0.2 * (x + y + 3.0 * z);
        let (dx, dy, dz) = ((ave - x) / ave, (ave - y) / ave, (ave - z) / ave);
        if dx.abs().max(dy.abs()).max(dz.abs()) < 1e-4 {
            let (c1, c2, c3, c4) = (3.0 / 14.0, 1.0 / 6.0, 9.0 / 22.0, 3.0 / 26.0);
            let (c5, c6) = (0.25 * c3, 1.5 * c4);
            let ea = dx * dy;
            let eb = dz * dz;
            let ec = ea - eb;
            let ed = ea - 6.0 * eb;
            let ee = ed + ec + ec;
            return 3.0 * sum
                + fac
                    * (1.0
                        + ed * (-c1 + c5 * ed - c6 * dz * ee)
                        + dz * (c2 * ee + dz * (-c3 * ec + dz * c4 * ea)))
                    / (ave * ave.sqrt());
        }
    }
    f64::NAN
}

/// R_C(x, y) for x >= 0, y > 0
fn carlson_rc(x: f64, y: f64) -> f64 {
    let (mut x, mut y) = (x, y);
    for _ in 0..200 {
        let lam = 2.0 * x.sqrt() * y.sqrt() + y;
        x = 0.25 * (x + lam);
        y = 0.25 * (y + lam);
        let ave = (x + y + y) / 3.0;
        let s = (y - ave) / ave;
        if s.abs() < 1e-4 {
            return (1.0 + s * s * (0.3 + s * (1.0 / 7.0 + s * (0.375 + s * 9.0 / 22.0))))
                / ave.sqrt();
        }
    }
    f64::NAN
}

/// R_J(x, y, z, p), for x, y, z >= 0 (at most one 0) and p > 0
pub fn carlson_rj(x: f64, y: f64, z: f64, p: f64) -> f64 {
    if x < 0.0
        || y < 0.0
        || z < 0.0
        || p <= 0.0
        || [x, y, z].iter().filter(|v| **v == 0.0).count() > 1
    {
        return f64::NAN;
    }
    let (mut x, mut y, mut z, mut p) = (x, y, z, p);
    let (mut sum, mut fac) = (0.0, 1.0);
    for _ in 0..200 {
        let (sx, sy, sz) = (x.sqrt(), y.sqrt(), z.sqrt());
        let lam = sx * (sy + sz) + sy * sz;
        let alpha = (p * (sx + sy + sz) + sx * sy * sz).powi(2);
        let beta = p * (p + lam).powi(2);
        sum += fac * carlson_rc(alpha, beta);
        fac *= 0.25;
        x = 0.25 * (x + lam);
        y = 0.25 * (y + lam);
        z = 0.25 * (z + lam);
        p = 0.25 * (p + lam);
        let ave = 0.2 * (x + y + z + p + p);
        let (dx, dy, dz, dp) = (
            (ave - x) / ave,
            (ave - y) / ave,
            (ave - z) / ave,
            (ave - p) / ave,
        );
        if dx.abs().max(dy.abs()).max(dz.abs()).max(dp.abs()) < 1e-4 {
            let (c1, c2, c3, c4) = (3.0 / 14.0, 1.0 / 3.0, 3.0 / 22.0, 3.0 / 26.0);
            let (c5, c6, c7, c8) = (0.75 * c3, 1.5 * c4, 0.5 * c2, c3 + c3);
            let ea = dx * (dy + dz) + dy * dz;
            let eb = dx * dy * dz;
            let ec = dp * dp;
            let ed = ea - 3.0 * ec;
            let ee = eb + 2.0 * dp * (ea - ec);
            return 3.0 * sum
                + fac
                    * (1.0
                        + ed * (-c1 + c5 * ed - c6 * ee)
                        + eb * (c7 + dp * (-c8 + dp * c4))
                        + dp * ea * (c2 - dp * c3)
                        - c2 * dp * ec)
                    / (ave * ave.sqrt());
        }
    }
    f64::NAN
}

// ---------- elliptic integrals (parameter m = k^2) ----------

/// K(m), the complete integral of the first kind, for m < 1
pub fn ellk(m: f64) -> f64 {
    if !(m < 1.0) {
        return if m == 1.0 { f64::INFINITY } else { f64::NAN };
    }
    carlson_rf(0.0, 1.0 - m, 1.0)
}

/// E(m), the complete integral of the second kind, for m <= 1
pub fn elle(m: f64) -> f64 {
    if m == 1.0 {
        return 1.0;
    }
    if !(m < 1.0) {
        return f64::NAN;
    }
    carlson_rf(0.0, 1.0 - m, 1.0) - m / 3.0 * carlson_rd(0.0, 1.0 - m, 1.0)
}

/// Pi(n, m), the complete integral of the third kind, for m < 1 and n < 1
pub fn ellpi(n: f64, m: f64) -> f64 {
    ellpi_inc(n, PI / 2.0, m)
}

/// phi = j pi + r with |r| <= pi/2: the integrals over a full half-period
/// repeat, so F(phi) = 2 j K + F(r)
fn reduce(phi: f64) -> (f64, f64) {
    let j = (phi / PI).round();
    (j, phi - j * PI)
}

/// F(phi, m), the incomplete integral of the first kind
pub fn ellf(phi: f64, m: f64) -> f64 {
    let (j, r) = reduce(phi);
    let (s, c) = r.sin_cos();
    if m * s * s > 1.0 || (j != 0.0 && !(m < 1.0)) {
        return f64::NAN;
    }
    let part = s * carlson_rf(c * c, 1.0 - m * s * s, 1.0);
    if j == 0.0 {
        part
    } else {
        2.0 * j * ellk(m) + part
    }
}

/// E(phi, m), the incomplete integral of the second kind
pub fn elle_inc(phi: f64, m: f64) -> f64 {
    let (j, r) = reduce(phi);
    let (s, c) = r.sin_cos();
    if m * s * s > 1.0 || (j != 0.0 && m > 1.0) {
        return f64::NAN;
    }
    let d = 1.0 - m * s * s;
    let part = if s == 0.0 {
        0.0
    } else {
        s * carlson_rf(c * c, d, 1.0) - m * s * s * s / 3.0 * carlson_rd(c * c, d, 1.0)
    };
    if j == 0.0 {
        part
    } else {
        2.0 * j * elle(m) + part
    }
}

/// Pi(n, phi, m) = integral from 0 to phi of 1/((1 - n sin^2 t) sqrt(1 - m sin^2 t)),
/// for n sin^2 phi < 1 (n < 1 past a half period)
pub fn ellpi_inc(n: f64, phi: f64, m: f64) -> f64 {
    let (j, r) = reduce(phi);
    let (s, c) = r.sin_cos();
    if m * s * s > 1.0 || n * s * s >= 1.0 || (j != 0.0 && (!(m < 1.0) || n >= 1.0)) {
        return f64::NAN;
    }
    let d = 1.0 - m * s * s;
    let part = if s == 0.0 {
        0.0
    } else {
        s * carlson_rf(c * c, d, 1.0)
            + n * s * s * s / 3.0 * carlson_rj(c * c, d, 1.0, 1.0 - n * s * s)
    };
    if j == 0.0 {
        part
    } else {
        2.0 * j * (carlson_rf(0.0, 1.0 - m, 1.0) + n / 3.0 * carlson_rj(0.0, 1.0 - m, 1.0, 1.0 - n))
            + part
    }
}

// ---------- Jacobi elliptic functions ----------

/// [sn, cn, dn](u | m) for real u and m
pub fn jacobi(u: f64, m: f64) -> [f64; 3] {
    if u.is_nan() || m.is_nan() || u.is_infinite() {
        return [f64::NAN; 3];
    }
    if m == 0.0 {
        return [u.sin(), u.cos(), 1.0];
    }
    if m == 1.0 {
        let s = 1.0 / u.cosh();
        return [u.tanh(), s, s];
    }
    if m < 0.0 {
        // sn(u|m) = sd(v|mu)/sqrt(1-m), cn = cd(v|mu), dn = nd(v|mu)
        // with mu = -m/(1-m), v = u sqrt(1-m)
        let r = (1.0 - m).sqrt();
        let [s, c, d] = jacobi(u * r, -m / (1.0 - m));
        return [s / (d * r), c / d, 1.0 / d];
    }
    if m > 1.0 {
        // sn(u|m) = sn(u sqrt(m) | 1/m)/sqrt(m), cn = dn(..), dn = cn(..)
        let r = m.sqrt();
        let [s, c, d] = jacobi(u * r, 1.0 / m);
        return [s / r, d, c];
    }
    // descending Landen transformation (arithmetic-geometric mean)
    let mut a = vec![1.0];
    let mut c = vec![m.sqrt()];
    let mut b = (1.0 - m).sqrt();
    for _ in 0..40 {
        let an = *a.last().unwrap();
        let cn = (an - b) / 2.0;
        let bn = (an * b).sqrt();
        a.push((an + b) / 2.0);
        c.push(cn);
        b = bn;
        if cn.abs() < 1e-16 * an {
            break;
        }
    }
    let nn = a.len() - 1;
    let mut phi = 2f64.powi(nn as i32) * a[nn] * u;
    let mut prev = phi;
    for k in (1..=nn).rev() {
        prev = phi;
        phi = (phi + (c[k] / a[k] * phi.sin()).asin()) / 2.0;
    }
    let (s, cc) = phi.sin_cos();
    [s, cc, cc / (prev - phi).cos()]
}

// ---------- hypergeometric functions ----------

/// 1/gamma(x), 0 at the poles of gamma
fn rgamma(x: f64) -> f64 {
    if x <= 0.0 && x.fract() == 0.0 {
        0.0
    } else {
        1.0 / gamma(x)
    }
}

fn nonpos_int(x: f64) -> bool {
    x <= 0.0 && x.fract() == 0.0
}

/// The sum of the terms t_0 = 1, t_(k+1) = t_k ratio(k), to full precision
fn series(ratio: impl Fn(f64) -> f64, max: usize) -> f64 {
    let (mut t, mut s) = (1.0f64, 1.0f64);
    let mut small = 0;
    for k in 0..max {
        t *= ratio(k as f64);
        s += t;
        if t == 0.0 {
            return s;
        }
        if t.abs() <= 1e-17 * s.abs() {
            small += 1;
            if small > 2 {
                return s;
            }
        } else {
            small = 0;
        }
    }
    if t.abs() <= 1e-12 * s.abs() {
        s
    } else {
        f64::NAN
    }
}

/// 2F1(a, b; c; z) for real arguments and z <= 1
pub fn hyp2f1(a: f64, b: f64, c: f64, z: f64) -> f64 {
    let term = |a: f64, b: f64, c: f64, z: f64| {
        move |k: f64| (a + k) * (b + k) / ((c + k) * (k + 1.0)) * z
    };
    if nonpos_int(a) || nonpos_int(b) {
        // a polynomial: (c)_k must not vanish before the series ends
        let n = match (nonpos_int(a), nonpos_int(b)) {
            (true, true) => (-a).min(-b),
            (true, false) => -a,
            _ => -b,
        } as usize;
        if nonpos_int(c) && -c < n as f64 {
            return f64::NAN;
        }
        let (mut t, mut s) = (1.0, 1.0);
        for k in 0..n {
            t *= term(a, b, c, z)(k as f64);
            s += t;
        }
        return s;
    }
    if nonpos_int(c) || z > 1.0 || z.is_nan() {
        return f64::NAN;
    }
    if z == 1.0 {
        return if c - a - b > 0.0 {
            gamma(c) * gamma(c - a - b) * rgamma(c - a) * rgamma(c - b)
        } else {
            f64::NAN
        };
    }
    if z < 0.0 {
        // Pfaff: (1 - z)^(-a) 2F1(a, c - b; c; z/(z - 1)), with z/(z - 1) in (0, 1)
        let w = z / (z - 1.0);
        return (1.0 - z).powf(-a) * hyp2f1(a, c - b, c, w);
    }
    if z <= 0.75 {
        return series(term(a, b, c, z), 100_000);
    }
    let d = c - a - b;
    if d.fract() != 0.0 && (d.fract().abs() > 1e-3) {
        // the connection formula to 1 - z
        let w = 1.0 - z;
        let t1 = gamma(c) * gamma(d) * rgamma(c - a) * rgamma(c - b) * hyp2f1(a, b, 1.0 - d, w);
        let t2 = w.powf(d)
            * gamma(c)
            * gamma(-d)
            * rgamma(a)
            * rgamma(b)
            * hyp2f1(c - a, c - b, 1.0 + d, w);
        return t1 + t2;
    }
    series(term(a, b, c, z), 5_000_000)
}

/// 1F1(a; b; z), Kummer's confluent function
pub fn hyp1f1(a: f64, b: f64, z: f64) -> f64 {
    if z.is_nan() {
        return f64::NAN;
    }
    if nonpos_int(a) && !(nonpos_int(b) && b > a) {
        let n = (-a) as usize;
        let (mut t, mut s) = (1.0, 1.0);
        for k in 0..n {
            let k = k as f64;
            t *= (a + k) / ((b + k) * (k + 1.0)) * z;
            s += t;
        }
        return s;
    }
    if nonpos_int(b) {
        return f64::NAN;
    }
    if z < 0.0 {
        // Kummer's transformation: e^z 1F1(b - a; b; -z), whose terms don't cancel
        return z.exp() * hyp1f1(b - a, b, -z);
    }
    series(|k| (a + k) / ((b + k) * (k + 1.0)) * z, 1_000_000)
}

/// 0F1(; b; z)
pub fn hyp0f1(b: f64, z: f64) -> f64 {
    if nonpos_int(b) || z.is_nan() {
        return f64::NAN;
    }
    if z >= 0.0 {
        return series(|k| z / ((b + k) * (k + 1.0)), 1_000_000);
    }
    let x = (-4.0 * z).sqrt();
    let nu = b - 1.0;
    if x > 40.0 && x > 2.0 * nu * nu {
        // 0F1(; b; -x^2/4) = gamma(b) (x/2)^(1-b) J_(b-1)(x), with Hankel's expansion of J
        return gamma(b) * (x / 2.0).powf(-nu) * bessel_j_large(nu, x);
    }
    // the terms alternate and grow to about e^x before they shrink: add them
    // in double-double arithmetic (about 32 digits), which keeps 16 of them
    let mut t = Dd(1.0, 0.0);
    let mut s = Dd(1.0, 0.0);
    for k in 0..100_000 {
        let k = k as f64;
        let den = Dd::sum(b, k).mul(Dd(k + 1.0, 0.0));
        t = t.mul(Dd(z, 0.0)).div(den);
        s = s.add(t);
        if t.0.abs() < 1e-34 * s.0.abs() && k > x {
            break;
        }
    }
    s.0 + s.1
}

/// J_nu(x) for x much larger than nu^2, from Hankel's asymptotic expansion
fn bessel_j_large(nu: f64, x: f64) -> f64 {
    let mu = 4.0 * nu * nu;
    let (mut p, mut q) = (0.0, 0.0);
    let mut a = 1.0; // a_k(nu) / x^k
    let mut last = f64::INFINITY;
    for k in 0..60usize {
        if k > 0 {
            let odd = (2 * k - 1) as f64;
            a *= (mu - odd * odd) / (k as f64 * 8.0 * x);
        }
        if a.abs() > last {
            break;
        }
        last = a.abs();
        let sign = if (k / 2) % 2 == 0 { 1.0 } else { -1.0 };
        if k % 2 == 0 {
            p += sign * a
        } else {
            q += sign * a
        }
        if a.abs() < 1e-18 {
            break;
        }
    }
    let w = x - nu * PI / 2.0 - PI / 4.0;
    (2.0 / (PI * x)).sqrt() * (p * w.cos() - q * w.sin())
}

/// A double-double number hi + lo, for sums whose terms cancel
#[derive(Clone, Copy)]
struct Dd(f64, f64);

impl Dd {
    /// a + b exactly
    fn sum(a: f64, b: f64) -> Dd {
        let s = a + b;
        let bb = s - a;
        Dd(s, (a - (s - bb)) + (b - bb))
    }
    fn norm(hi: f64, lo: f64) -> Dd {
        let s = hi + lo;
        Dd(s, lo - (s - hi))
    }
    fn add(self, o: Dd) -> Dd {
        let Dd(s, e) = Dd::sum(self.0, o.0);
        Dd::norm(s, e + self.1 + o.1)
    }
    fn mul(self, o: Dd) -> Dd {
        let p = self.0 * o.0;
        let e = self.0.mul_add(o.0, -p);
        Dd::norm(p, e + self.0 * o.1 + self.1 * o.0)
    }
    fn div(self, o: Dd) -> Dd {
        let q1 = self.0 / o.0;
        let r = self.add(o.mul(Dd(-q1, 0.0)));
        let q2 = r.0 / o.0;
        let r2 = r.add(o.mul(Dd(-q2, 0.0)));
        let q3 = r2.0 / o.0;
        Dd::norm(q1, q2).add(Dd(q3, 0.0))
    }
}

// ---------- Lambert W ----------

/// W_k(x) for branch k = 0 (x >= -1/e) or k = -1 (-1/e <= x < 0): the
/// solution w of w e^w = x
pub fn lambertw(k: i32, x: f64) -> f64 {
    let e1 = (-1.0f64).exp();
    if x.is_nan() || x < -e1 - 1e-17 || (k == -1 && x >= 0.0) || (k != 0 && k != -1) {
        return if k == -1 && x == 0.0 {
            f64::NEG_INFINITY
        } else {
            f64::NAN
        };
    }
    if x == 0.0 {
        return 0.0;
    }
    if x == f64::INFINITY {
        return f64::INFINITY;
    }
    let p2 = 2.0 * (std::f64::consts::E * x + 1.0);
    if p2 <= 0.0 {
        return -1.0;
    }
    let p = p2.sqrt();
    let mut w = if k == 0 {
        if x < 0.25 {
            if p < 0.5 {
                -1.0 + p - p * p / 3.0 + 11.0 / 72.0 * p * p * p
            } else {
                x * (1.0 - x)
            }
        } else if x < 3.0 {
            x.ln_1p() * 0.8
        } else {
            let l = x.ln();
            l - l.ln()
        }
    } else if p < 0.5 {
        -1.0 - p - p * p / 3.0 - 11.0 / 72.0 * p * p * p
    } else {
        let l1 = (-x).ln();
        let l2 = (-l1).ln();
        l1 - l2 + l2 / l1
    };
    // Halley's iteration on w e^w - x
    for _ in 0..100 {
        let ew = w.exp();
        let f = w * ew - x;
        let wp = w + 1.0;
        if wp == 0.0 {
            break;
        }
        let dw = f / (ew * wp - (w + 2.0) * f / (2.0 * wp));
        w -= dw;
        if dw.abs() <= 1e-16 * w.abs().max(1e-300) {
            break;
        }
    }
    w
}

#[cfg(test)]
mod tests {
    use super::*;

    fn close(a: f64, b: f64, tol: f64) {
        assert!((a - b).abs() <= tol * b.abs().max(1e-300), "{} vs {}", a, b);
    }

    #[test]
    fn airy_values() {
        let [ai, aip, bi, bip] = airy(1.0);
        close(ai, 0.135_292_416_312_881_4, 1e-14);
        close(aip, -0.159_147_441_296_793_2, 1e-14);
        close(bi, 1.207_423_594_952_871, 1e-14);
        close(bip, 0.932_435_933_392_775_7, 1e-14);
        close(airy(5.0)[0], 1.083_444_281_360_744e-4, 1e-13);
        close(airy(-10.0)[0], 0.040_241_238_486_443_19, 1e-12);
        close(airy(-10.0)[2], -0.314_679_829_643_838_6, 1e-12);
        // both sides of the switch to the asymptotic series
        for x in [-7.99, -8.01] {
            let [a, ap, b, bp] = airy(x);
            // the Wronskian Ai Bi' - Ai' Bi = 1/pi
            close(a * bp - ap * b, 1.0 / PI, 1e-12);
        }
        close(airy(-5.0)[0], 0.350_761_009_024_114_1, 1e-12);
    }

    #[test]
    fn elliptic_values() {
        close(ellk(0.5), 1.854_074_677_301_372, 1e-14);
        close(elle(0.5), 1.350_643_881_047_675_5, 1e-14);
        close(ellf(1.0, 0.5), 1.083_216_772_845_168_8, 1e-14);
        close(elle_inc(1.0, 0.5), 0.927_329_883_624_440_1, 1e-13);
        close(ellpi(0.3, 0.5), 2.250_376_821_943_946_7, 1e-13);
        close(ellf(4.0, 0.3), 4.315_943_388_399_585, 1e-13);
        let [s, c, d] = jacobi(0.7, 0.4);
        close(s * s + c * c, 1.0, 1e-15);
        close(d * d + 0.4 * s * s, 1.0, 1e-15);
        // sn is the inverse of F: sn(F(phi, m), m) = sin(phi)
        close(jacobi(ellf(1.1, 0.6), 0.6)[0], 1.1f64.sin(), 1e-14);
        close(jacobi(ellf(0.9, -2.0), -2.0)[0], 0.9f64.sin(), 1e-13);
        close(jacobi(ellf(0.3, 3.0), 3.0)[0], 0.3f64.sin(), 1e-13);
    }

    #[test]
    fn hypergeometric_values() {
        // 2F1(1, 1; 2; z) = -log(1 - z)/z
        for z in [0.3, 0.9, -0.5, -4.0] {
            close(hyp2f1(1.0, 1.0, 2.0, z), -(1.0 - z).ln() / z, 1e-13);
        }
        // 2F1(1/2, 1/2; 3/2; z^2) = asin(z)/z
        close(hyp2f1(0.5, 0.5, 1.5, 0.81), 0.9f64.asin() / 0.9, 1e-13);
        close(
            hyp1f1(1.0, 2.0, -30.0),
            (1.0 - (-30f64).exp()) / 30.0,
            1e-13,
        );
        close(
            hyp1f1(0.5, 1.5, 2.0),
            1.0 / 2.0 * (PI / 2.0).sqrt() * crate::special::erfi(2f64.sqrt()),
            1e-13,
        );
        // 0F1(; 1; -x^2/4) = J_0(x)
        close(
            hyp0f1(1.0, -100.0 / 4.0),
            crate::special::bessel_j(0, 10.0),
            1e-12,
        );
        close(
            hyp0f1(1.0, -900.0 / 4.0),
            crate::special::bessel_j(0, 30.0),
            1e-11,
        );
        // 0F1(; 1/2; -x^2/4) = cos(x), through the cancelling series and the expansion
        close(hyp0f1(0.5, -100.0 / 4.0), 10f64.cos(), 1e-13);
        close(hyp0f1(0.5, -900.0 / 4.0), 30f64.cos(), 1e-12);
        close(hyp0f1(0.5, -10000.0 / 4.0), 100f64.cos(), 1e-12);
        close(hyp0f1(1.5, -1e4 / 4.0), 100f64.sin() / 100.0, 1e-12);
    }

    #[test]
    fn lambertw_values() {
        close(lambertw(0, 1.0), 0.567_143_290_409_783_8, 1e-15);
        close(lambertw(0, 10.0), 1.745_528_002_740_699, 1e-15);
        close(lambertw(-1, -0.1), -3.577_152_063_957_297, 1e-14);
        close(lambertw(0, -0.3), -0.489_402_227_180_214_1, 1e-14);
        close(lambertw(0, -0.367_879), -0.998_452_103_780_727, 1e-6);
    }
}

// ---------- exponential, sine, cosine and logarithmic integrals, Fresnel ----------

const EG: f64 = crate::expr::EULER_GAMMA;

/// E1(t) = integral from t to inf of e^(-s)/s, for t > 0
pub fn e1(t: f64) -> f64 {
    if t <= 0.0 {
        return f64::NAN;
    }
    if t <= 1.0 {
        // -gamma - ln t + sum (-1)^(k+1) t^k/(k k!)
        let (mut s, mut term) = (0.0, 1.0);
        for k in 1..60 {
            term *= -t / k as f64;
            let add = -term / k as f64;
            s += add;
            if add.abs() < 1e-17 * s.abs() {
                break;
            }
        }
        return -EG - t.ln() + s;
    }
    // continued fraction (modified Lentz)
    let tiny = 1e-300;
    let mut b = t + 1.0;
    let mut c = 1.0 / tiny;
    let mut d = 1.0 / b;
    let mut h = d;
    for i in 1..300 {
        let a = -((i * i) as f64);
        b += 2.0;
        d = 1.0 / (a * d + b);
        c = b + a / c;
        let del = c * d;
        h *= del;
        if (del - 1.0).abs() < 1e-16 {
            break;
        }
    }
    h * (-t).exp()
}

/// Ei(x) = principal value of the integral of e^t/t from -inf to x
pub fn ei(x: f64) -> f64 {
    if x == 0.0 {
        return f64::NEG_INFINITY;
    }
    if x < 0.0 {
        return -e1(-x);
    }
    if x < 40.0 {
        let (mut s, mut term) = (0.0, 1.0);
        for k in 1..200 {
            term *= x / k as f64;
            let add = term / k as f64;
            s += add;
            if add < 1e-17 * s {
                break;
            }
        }
        return EG + x.ln() + s;
    }
    // asymptotic e^x/x sum k!/x^k
    let (mut s, mut term) = (1.0, 1.0);
    for k in 1..40 {
        let next = term * k as f64 / x;
        if next > term {
            break;
        }
        term = next;
        s += term;
        if term < 1e-17 {
            break;
        }
    }
    x.exp() / x * s
}

/// [Si(x), Ci(x)] (Ci needs x > 0)
pub fn sici(x: f64) -> [f64; 2] {
    let t = x.abs();
    if t == 0.0 {
        return [0.0, f64::NEG_INFINITY];
    }
    let (si, ci);
    if t <= 4.0 {
        let (mut s, mut c) = (0.0, 0.0);
        let mut term = 1.0; // t^k / k!
        let mut k = 1usize;
        loop {
            term *= t / k as f64;
            let sign = if (k / 2) % 2 == 0 { 1.0 } else { -1.0 };
            if k % 2 == 1 {
                s += sign * term / k as f64;
            } else {
                c += sign * term / k as f64;
            }
            if term < 1e-18 && k > 4 {
                break;
            }
            k += 1;
            if k > 200 {
                break;
            }
        }
        // the even terms come with (-1)^(k/2): k = 2 gives -t^2/(2*2!)
        si = s;
        ci = EG + t.ln() + c;
    } else {
        // continued fraction for E1(i t) (Lentz), as in the classic cisi algorithm
        let (mut br, bi) = (1.0, t);
        let (mut cr, mut ci_) = (1.0 / 1e-300, 0.0);
        let den = br * br + bi * bi;
        let (mut dr, mut di) = (br / den, -bi / den);
        let (mut hr, mut hi) = (dr, di);
        for i in 2..1000 {
            let a = -(((i - 1) * (i - 1)) as f64);
            br += 2.0;
            // d = 1/(a d + b)
            let (xr, xi) = (a * dr + br, a * di + bi);
            let dd = xr * xr + xi * xi;
            dr = xr / dd;
            di = -xi / dd;
            // c = b + a/c
            let cc = cr * cr + ci_ * ci_;
            let (yr, yi) = (br + a * cr / cc, bi - a * ci_ / cc);
            cr = yr;
            ci_ = yi;
            let (delr, deli) = (cr * dr - ci_ * di, cr * di + ci_ * dr);
            let (nhr, nhi) = (hr * delr - hi * deli, hr * deli + hi * delr);
            hr = nhr;
            hi = nhi;
            if (delr - 1.0).abs() + deli.abs() < 1e-16 {
                break;
            }
        }
        // h = h * (cos t - i sin t)
        let (c0, s0) = (t.cos(), t.sin());
        let (fr, fi) = (hr * c0 + hi * s0, hi * c0 - hr * s0);
        ci = -fr;
        si = std::f64::consts::FRAC_PI_2 + fi;
    }
    [
        if x < 0.0 { -si } else { si },
        if x < 0.0 { f64::NAN } else { ci },
    ]
}

/// [S(x), C(x)], the Fresnel integrals of sin(pi t^2/2) and cos(pi t^2/2) from 0 to x
pub fn fresnel(x: f64) -> [f64; 2] {
    use std::f64::consts::PI;
    let t = x.abs();
    let (s, c);
    if t < 2.5 {
        let (mut ss, mut cs) = (0.0, 0.0);
        let z = PI * t * t / 2.0;
        // C = sum (-1)^n z^(2n) t/((2n)! (4n+1)), S = sum (-1)^n z^(2n+1) t/((2n+1)! (4n+3))
        let mut term = t; // t z^m / m!
        for m in 0..200 {
            if m > 0 {
                term *= z / m as f64;
            }
            let sign = if (m / 2) % 2 == 0 { 1.0 } else { -1.0 };
            if m % 2 == 0 {
                cs += sign * term / (2 * m + 1) as f64;
            } else {
                ss += sign * term / (2 * m + 1) as f64;
            }
            if term < 1e-18 && m > 4 {
                break;
            }
        }
        s = ss;
        c = cs;
    } else {
        // continued fraction for the complementary error function (Lentz)
        let pix2 = PI * t * t;
        let (mut br, bi) = (1.0, -pix2);
        let (mut cr, mut ci) = (1.0 / 1e-300, 0.0);
        let den = br * br + bi * bi;
        let (mut dr, mut di) = (br / den, -bi / den);
        let (mut hr, mut hi) = (dr, di);
        let mut n = -1.0;
        for _ in 2..1000 {
            n += 2.0;
            let a = -n * (n + 1.0);
            br += 4.0;
            let (xr, xi) = (a * dr + br, a * di + bi);
            let dd = xr * xr + xi * xi;
            dr = xr / dd;
            di = -xi / dd;
            let cc = cr * cr + ci * ci;
            let (yr, yi) = (br + a * cr / cc, bi - a * ci / cc);
            cr = yr;
            ci = yi;
            let (delr, deli) = (cr * dr - ci * di, cr * di + ci * dr);
            let (nhr, nhi) = (hr * delr - hi * deli, hr * deli + hi * delr);
            hr = nhr;
            hi = nhi;
            if (delr - 1.0).abs() + deli.abs() < 1e-16 {
                break;
            }
        }
        // h = h * (t - i t)
        let (h2r, h2i) = (hr * t + hi * t, hi * t - hr * t);
        let z = PI * t * t / 2.0;
        let (cz, sz) = (z.cos(), z.sin());
        // cs = (1+i)/2 * (1 - (cos z + i sin z) * h2)
        let (pr, pi_) = (cz * h2r - sz * h2i, cz * h2i + sz * h2r);
        let (qr, qi) = (1.0 - pr, -pi_);
        c = 0.5 * (qr - qi);
        s = 0.5 * (qr + qi);
    }
    if x < 0.0 { [-s, -c] } else { [s, c] }
}
