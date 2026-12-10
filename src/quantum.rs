//! Quantum mechanics as exact linear algebra: kets are column vectors,
//! operators are matrices, and ' (the conjugate transpose) makes bras.
//! Here are the ready-made pieces: basis kets, spin matrices for any spin,
//! Pauli matrices, gates, ladder operators, partial traces, Clebsch-Gordan
//! coefficients and Wigner 3j and 6j symbols (exact, as square roots of
//! fractions), associated Legendre and Laguerre polynomials, spherical
//! harmonics and hydrogen wave functions.

use crate::build::*;
use crate::calc::{deriv, expand, simplify, subst};
use crate::expr::{Const, Expr, Func};
use crate::linalg::Mat;
use crate::num::Number;

type R<T> = Result<T, String>;

fn int(n: i128) -> Expr {
    Expr::int(n)
}

fn i_unit() -> Expr {
    Expr::Const(Const::I)
}

fn zeros(r: usize, c: usize) -> Mat {
    vec![vec![Expr::zero(); c]; r]
}

/// Twice a whole or half-whole number (spins and their projections)
pub fn twice(e: &Expr, what: &str) -> R<i128> {
    let n = e.num().filter(|n| n.is_exact()).and_then(|n| {
        n.mul(Number::int(2))
            .as_int()
            .filter(|_| n.mul(Number::int(2)).is_integer())
    });
    n.ok_or_else(|| {
        format!(
            "{} must be a whole or half-whole number, such as 1 or 1/2",
            what
        )
    })
}

// ---------- kets and operators ----------

/// The basis ket |k> in d dimensions (k from 0 to d - 1)
pub fn basis(k: usize, d: usize) -> Mat {
    let mut m = zeros(d, 1);
    m[k][0] = Expr::one();
    m
}

/// kets from a string of 0, 1, + and -: ket("01") = kron(|0>, |1>)
pub fn ket_string(s: &str) -> R<Mat> {
    if s.is_empty() {
        return Err("ket(\"...\"): give one of 0, 1, + or - per qubit, such as ket(\"01\")".into());
    }
    let mut out: Mat = vec![vec![Expr::one()]];
    let h = || root(&Number::rat(1, 2).unwrap());
    for c in s.chars() {
        let q = match c {
            '0' => basis(0, 2),
            '1' => basis(1, 2),
            '+' => vec![vec![h()], vec![h()]],
            '-' => vec![vec![h()], vec![neg(h())]],
            _ => {
                return Err(format!(
                    "ket(\"{}\"): each qubit is 0, 1, + or - (for other levels write ket(k, d))",
                    s
                ));
            }
        };
        out = crate::decomp::kron(&out, &q);
    }
    Ok(out)
}

/// Complex conjugate transpose
pub fn dagger(m: &Mat) -> Mat {
    let (r, c) = crate::linalg::dims(m);
    (0..c)
        .map(|j| (0..r).map(|i| crate::eval::conj_expr(&m[i][j])).collect())
        .collect()
}

pub fn mat_simplify(m: Mat) -> Mat {
    m.into_iter()
        .map(|r| r.iter().map(simplify).collect())
        .collect()
}

/// A B - B A (sign = -1) or A B + B A (sign = 1)
pub fn commutator(a: &Mat, b: &Mat, sign: i128) -> R<Mat> {
    let ab = crate::linalg::matmul(a, b)?;
    let ba = crate::linalg::matmul(b, a)?;
    Ok(mat_simplify(
        ab.iter()
            .zip(&ba)
            .map(|(x, y)| {
                x.iter()
                    .zip(y)
                    .map(|(p, q)| add2(p.clone(), mul2(int(sign), q.clone())))
                    .collect()
            })
            .collect(),
    ))
}

/// The Pauli matrix sigma_k (k = 0 is the identity)
pub fn pauli(k: usize) -> Mat {
    let (o, z, i) = (Expr::one(), Expr::zero(), i_unit());
    match k {
        0 => vec![vec![o.clone(), z.clone()], vec![z, o]],
        1 => vec![vec![z.clone(), o.clone()], vec![o, z]],
        2 => vec![vec![z.clone(), neg(i.clone())], vec![i, z]],
        _ => vec![vec![o, z.clone()], vec![z, int(-1)]],
    }
}

/// Spin matrices for spin s = n2/2, in units of hbar, on the basis
/// m = s, s - 1, ..., -s: (Sx, Sy, Sz, S+, S-)
pub fn spin(n2: i128) -> (Mat, Mat, Mat, Mat, Mat) {
    let d = (n2 + 1) as usize;
    let s = Number::rat(n2, 2).unwrap();
    let m_of = |a: usize| Number::rat(n2 - 2 * a as i128, 2).unwrap();
    let mut sz = zeros(d, d);
    let mut sp = zeros(d, d);
    let ss1 = s.mul(s.add(Number::one()));
    for a in 0..d {
        sz[a][a] = Expr::Num(m_of(a));
        if a > 0 {
            // S+ |m> = sqrt(s(s+1) - m(m+1)) |m+1>, and |m+1> is row a - 1
            let m = m_of(a);
            let c = ss1.add(m.mul(m.add(Number::one())).neg());
            sp[a - 1][a] = simplify(&sqrt(Expr::Num(c)));
        }
    }
    let sm = crate::linalg::transpose(&sp);
    let half = rat(1, 2);
    let sx: Mat = (0..d)
        .map(|i| {
            (0..d)
                .map(|j| {
                    simplify(&mul2(
                        half.clone(),
                        add2(sp[i][j].clone(), sm[i][j].clone()),
                    ))
                })
                .collect()
        })
        .collect();
    let sy: Mat = (0..d)
        .map(|i| {
            (0..d)
                .map(|j| {
                    simplify(&mul(vec![
                        neg(half.clone()),
                        i_unit(),
                        sub(sp[i][j].clone(), sm[i][j].clone()),
                    ]))
                })
                .collect()
        })
        .collect();
    (sx, sy, sz, sp, sm)
}

/// The lowering operator a of the harmonic oscillator, cut off at n levels:
/// a |k> = sqrt(k) |k - 1>
pub fn destroy(n: usize) -> Mat {
    let mut m = zeros(n, n);
    for k in 1..n {
        m[k - 1][k] = simplify(&sqrt(int(k as i128)));
    }
    m
}

/// Quantum gates by name: one-qubit h, x, y, z, s, t; two-qubit cnot, cz,
/// swap; rotations rx, ry, rz and phase take an angle
pub fn gate(name: &str, angle: Option<Expr>) -> R<Mat> {
    let (o, z) = (Expr::one(), Expr::zero());
    let e = |x: Expr| exp(mul2(i_unit(), x));
    let perm4 = |p: [usize; 4]| -> Mat {
        let mut m = zeros(4, 4);
        for (r, c) in p.iter().enumerate() {
            m[r][*c] = Expr::one();
        }
        m
    };
    let needs = |g: &str| format!("gate(\"{}\", theta) needs an angle", g);
    let no_angle = |g: &str| -> R<()> {
        if angle.is_some() {
            Err(format!("gate(\"{}\") takes no angle", g))
        } else {
            Ok(())
        }
    };
    let m = match name {
        "h" => {
            no_angle(name)?;
            let h = root(&Number::rat(1, 2).unwrap());
            vec![vec![h.clone(), h.clone()], vec![h.clone(), neg(h)]]
        }
        "x" | "y" | "z" => {
            no_angle(name)?;
            pauli(match name {
                "x" => 1,
                "y" => 2,
                _ => 3,
            })
        }
        "s" => {
            no_angle(name)?;
            vec![vec![o.clone(), z.clone()], vec![z, i_unit()]]
        }
        "t" => {
            no_angle(name)?;
            vec![
                vec![o.clone(), z.clone()],
                vec![z, e(div(Expr::Const(Const::Pi), int(4)))],
            ]
        }
        "cnot" | "cx" => {
            no_angle(name)?;
            perm4([0, 1, 3, 2])
        }
        "swap" => {
            no_angle(name)?;
            perm4([0, 2, 1, 3])
        }
        "cz" => {
            no_angle(name)?;
            let mut m = perm4([0, 1, 2, 3]);
            m[3][3] = int(-1);
            m
        }
        "rx" | "ry" | "rz" | "phase" => {
            let th = angle.ok_or_else(|| needs(name))?;
            let h = div(th.clone(), int(2));
            let c = func(Func::Cos, h.clone());
            let s = func(Func::Sin, h.clone());
            let mis = neg(mul2(i_unit(), s.clone()));
            match name {
                "rx" => vec![vec![c.clone(), mis.clone()], vec![mis, c]],
                "ry" => vec![vec![c.clone(), neg(s.clone())], vec![s, c]],
                "rz" => vec![vec![e(neg(h.clone())), z.clone()], vec![z, e(h)]],
                _ => vec![vec![o, z.clone()], vec![z, e(th)]],
            }
        }
        _ => {
            return Err(format!(
                "gate: unknown gate \"{}\"; known: h, x, y, z, s, t, cnot, cz, swap, rx, ry, rz, phase",
                name
            ));
        }
    };
    Ok(mat_simplify(m))
}

/// Partial trace of rho over the subsystems `out` (counted from 0) of a
/// product space with the given dimensions
pub fn ptrace(rho: &Mat, dims: &[usize], out: &[usize]) -> R<Mat> {
    let n: usize = dims.iter().product();
    let (r, c) = crate::linalg::dims(rho);
    if r != n || c != n {
        return Err(format!(
            "ptrace: the matrix is {}x{}, but subsystems of sizes {} make {}x{}",
            r,
            c,
            dims.iter()
                .map(|d| d.to_string())
                .collect::<Vec<_>>()
                .join(" x "),
            n,
            n
        ));
    }
    let keep: Vec<usize> = (0..dims.len()).filter(|k| !out.contains(k)).collect();
    let kd: Vec<usize> = keep.iter().map(|k| dims[*k]).collect();
    let od: Vec<usize> = out.iter().map(|k| dims[*k]).collect();
    let nk: usize = kd.iter().product();
    let no: usize = od.iter().product();
    // digits of a flat index in mixed radix (first subsystem most significant)
    let digits = |mut x: usize, ds: &[usize]| -> Vec<usize> {
        let mut v = vec![0; ds.len()];
        for k in (0..ds.len()).rev() {
            v[k] = x % ds[k];
            x /= ds[k];
        }
        v
    };
    let flat = |kept: &[usize], traced: &[usize]| -> usize {
        let mut full = vec![0; dims.len()];
        for (j, k) in keep.iter().enumerate() {
            full[*k] = kept[j];
        }
        for (j, k) in out.iter().enumerate() {
            full[*k] = traced[j];
        }
        full.iter().zip(dims).fold(0, |acc, (x, d)| acc * d + x)
    };
    let mut res = zeros(nk, nk);
    for a in 0..nk {
        let da = digits(a, &kd);
        for b in 0..nk {
            let db = digits(b, &kd);
            let terms: Vec<Expr> = (0..no)
                .map(|t| {
                    let dt = digits(t, &od);
                    rho[flat(&da, &dt)][flat(&db, &dt)].clone()
                })
                .collect();
            res[a][b] = simplify(&add(terms));
        }
    }
    Ok(res)
}

// ---------- angular momentum coupling ----------

fn fact(n: i128) -> Number {
    let mut f = Number::one();
    for k in 2..=n {
        f = f.mul(Number::int(k));
    }
    f
}

/// sqrt(q) for a fraction q = a/b, written sqrt(a b)/b so no fraction is left under the root
pub fn root(q: &Number) -> Expr {
    match (q.numer(), q.denom()) {
        (Some(a), Some(b)) if b != 1 && a.checked_mul(b).is_some() => {
            simplify(&div(sqrt(int(a * b)), int(b)))
        }
        _ => simplify(&sqrt(Expr::Num(q.clone()))),
    }
}

/// sqrt(q) times s, as an exact expression
fn root_times(s: Number, q: Number) -> Expr {
    simplify(&mul2(Expr::Num(s), root(&q)))
}

/// The Clebsch-Gordan coefficient <j1 m1 j2 m2 | J M>, all arguments doubled
pub fn clebsch(j1: i128, m1: i128, j2: i128, m2: i128, j: i128, m: i128) -> Expr {
    // every j - m and j1 + j2 - J must be whole and in range
    let ok = |jj: i128, mm: i128| mm.abs() <= jj && (jj - mm) % 2 == 0;
    if m1 + m2 != m || !ok(j1, m1) || !ok(j2, m2) || !ok(j, m) {
        return Expr::zero();
    }
    if (j1 + j2 - j) % 2 != 0 || j < (j1 - j2).abs() || j > j1 + j2 {
        return Expr::zero();
    }
    let h = |x: i128| x / 2; // the doubled sums below are all even
    let pre = Number::int(j + 1)
        .mul(fact(h(j + j1 - j2)))
        .mul(fact(h(j - j1 + j2)))
        .mul(fact(h(j1 + j2 - j)))
        .div(fact(h(j1 + j2 + j) + 1))
        .unwrap()
        .mul(fact(h(j + m)))
        .mul(fact(h(j - m)))
        .mul(fact(h(j1 - m1)))
        .mul(fact(h(j1 + m1)))
        .mul(fact(h(j2 - m2)))
        .mul(fact(h(j2 + m2)));
    let mut sum = Number::zero();
    for k in 0..=h(j1 + j2 - j) {
        let ds = [
            h(j1 + j2 - j) - k,
            h(j1 - m1) - k,
            h(j2 + m2) - k,
            h(j - j2 + m1) + k,
            h(j - j1 - m2) + k,
        ];
        if ds.iter().any(|d| *d < 0) {
            continue;
        }
        let mut den = fact(k);
        for d in ds {
            den = den.mul(fact(d));
        }
        let t = Number::one().div(den).unwrap();
        sum = sum.add(if k % 2 == 0 { t } else { t.neg() });
    }
    root_times(sum, pre)
}

/// The Wigner 3j symbol (j1 j2 j3; m1 m2 m3), all arguments doubled
pub fn threej(j1: i128, j2: i128, j3: i128, m1: i128, m2: i128, m3: i128) -> Expr {
    let cg = clebsch(j1, m1, j2, m2, j3, -m3);
    // (-1)^(j1 - j2 - m3) / sqrt(2 j3 + 1)
    let p = (j1 - j2 - m3) / 2;
    let sign = if p.rem_euclid(2) == 0 { 1 } else { -1 };
    simplify(&div(mul2(int(sign), cg), sqrt(int(j3 + 1))))
}

/// Triangle coefficient Delta(a b c) squared, doubled arguments; None when
/// a, b, c don't form a triangle with a whole perimeter
fn delta2(a: i128, b: i128, c: i128) -> Option<Number> {
    if (a + b + c) % 2 != 0 || c < (a - b).abs() || c > a + b {
        return None;
    }
    let h = |x: i128| x / 2;
    fact(h(a + b - c))
        .mul(fact(h(a - b + c)))
        .mul(fact(h(b + c - a)))
        .div(fact(h(a + b + c) + 1))
}

/// The Wigner 6j symbol {j1 j2 j3; j4 j5 j6}, all arguments doubled
pub fn sixj(j: [i128; 6]) -> Expr {
    let [j1, j2, j3, j4, j5, j6] = j;
    let tri = [(j1, j2, j3), (j1, j5, j6), (j4, j2, j6), (j4, j5, j3)];
    let mut pre = Number::one();
    for (a, b, c) in tri {
        match delta2(a, b, c) {
            Some(d) => pre = pre.mul(d),
            None => return Expr::zero(),
        }
    }
    let h = |x: i128| x / 2;
    let a = [
        h(j1 + j2 + j3),
        h(j1 + j5 + j6),
        h(j4 + j2 + j6),
        h(j4 + j5 + j3),
    ];
    let b = [
        h(j1 + j2 + j4 + j5),
        h(j2 + j3 + j5 + j6),
        h(j3 + j1 + j6 + j4),
    ];
    let lo = *a.iter().max().unwrap();
    let hi = *b.iter().min().unwrap();
    let mut sum = Number::zero();
    for t in lo..=hi {
        let mut den = Number::one();
        for x in a {
            den = den.mul(fact(t - x));
        }
        for x in b {
            den = den.mul(fact(x - t));
        }
        let v = fact(t + 1).div(den).unwrap();
        sum = sum.add(if t % 2 == 0 { v } else { v.neg() });
    }
    root_times(sum, pre)
}

// ---------- polynomials and wave functions ----------

/// The associated Legendre function P_l^m(x) = (-1)^m (1 - x^2)^(m/2) d^m/dx^m P_l(x),
/// with P_l^(-m) = (-1)^m (l - m)!/(l + m)! P_l^m
pub fn assoc_legendre(l: usize, m: i128, x: &Expr) -> Expr {
    let ma = m.unsigned_abs() as usize;
    if ma > l {
        return Expr::zero();
    }
    let w = "x__";
    let mut p = crate::special::orthopoly("legendre", l, &Expr::sym(w)).unwrap();
    for _ in 0..ma {
        p = expand(&deriv(&p, w));
    }
    let sign = if ma % 2 == 0 { 1 } else { -1 };
    let mut r = mul(vec![
        int(sign),
        pow(
            sub(Expr::one(), pow(Expr::sym(w), int(2))),
            rat(ma as i128, 2),
        ),
        p,
    ]);
    if m < 0 {
        let c = fact((l - ma) as i128).div(fact((l + ma) as i128)).unwrap();
        r = mul(vec![int(sign), Expr::Num(c), r]);
    }
    simplify(&subst(&expand(&r), w, x))
}

/// The generalized Laguerre polynomial L_n^(a)(x)
pub fn gen_laguerre(n: usize, a: &Expr, x: &Expr) -> Expr {
    let mut prev = Expr::one();
    if n == 0 {
        return prev;
    }
    let mut cur = sub(add2(Expr::one(), a.clone()), x.clone());
    for k in 1..n {
        let kk = k as i128;
        // (k+1) L_(k+1) = (2k + 1 + a - x) L_k - (k + a) L_(k-1)
        let next = div(
            sub(
                mul2(
                    sub(add2(int(2 * kk + 1), a.clone()), x.clone()),
                    cur.clone(),
                ),
                mul2(add2(int(kk), a.clone()), prev.clone()),
            ),
            int(kk + 1),
        );
        prev = cur;
        cur = expand(&next);
    }
    simplify(&expand(&cur))
}

/// Y_l^m = sqrt(c/pi) * rest: (c, rest)
fn ylm_parts(l: usize, m: i128, theta: &Expr, phi: &Expr) -> (Number, Expr) {
    let ma = m.unsigned_abs() as usize;
    // (2l + 1)/4 (l - m)!/(l + m)!, under the root with 1/pi
    let c = Number::int(2 * l as i128 + 1)
        .mul(fact((l - ma) as i128))
        .div(fact((l + ma) as i128).mul(Number::int(4)))
        .unwrap();
    // d^m P_l / dx^m at x = cos(theta), times sin(theta)^m = (1 - x^2)^(m/2)
    let w = "x__";
    let mut p = crate::special::orthopoly("legendre", l, &Expr::sym(w)).unwrap();
    for _ in 0..ma {
        p = expand(&deriv(&p, w));
    }
    let ang = subst(&p, w, &func(Func::Cos, theta.clone()));
    // Y_l^m = (-1)^m N sin^m P^(m) e^(i m phi); Y_l^(-m) = (-1)^m conj(Y_l^m)
    let sign = if m > 0 && ma % 2 == 1 { -1 } else { 1 };
    let mut f = vec![
        int(sign),
        pow(func(Func::Sin, theta.clone()), int(ma as i128)),
        ang,
    ];
    if m != 0 {
        f.push(exp(mul(vec![int(m), i_unit(), phi.clone()])));
    }
    (c, mul(f))
}

fn over_root_pi(c: &Number, rest: Expr) -> Expr {
    simplify(&mul(vec![
        root(c),
        pow(Expr::Const(Const::Pi), rat(-1, 2)),
        rest,
    ]))
}

/// The spherical harmonic Y_l^m(theta, phi), with the Condon-Shortley phase
pub fn ylm(l: usize, m: i128, theta: &Expr, phi: &Expr) -> Expr {
    if m.unsigned_abs() as usize > l {
        return Expr::zero();
    }
    let (c, rest) = ylm_parts(l, m, theta, phi);
    over_root_pi(&c, rest)
}

/// The hydrogen wave function psi_nlm(r, theta, phi) in units of the Bohr radius
pub fn hydrogen(n: usize, l: usize, m: i128, r: &Expr, theta: &Expr, phi: &Expr) -> Expr {
    let nn = n as i128;
    // R_nl = sqrt((2/n)^3 (n-l-1)!/(2n (n+l)!)) e^(-r/n) (2r/n)^l L_(n-l-1)^(2l+1)(2r/n)
    let c = Number::rat(8, nn * nn * nn)
        .unwrap()
        .mul(fact(nn - l as i128 - 1))
        .div(Number::int(2 * nn).mul(fact(nn + l as i128)))
        .unwrap();
    let rho = div(mul2(int(2), r.clone()), int(nn));
    let radial = mul(vec![
        exp(neg(div(r.clone(), int(nn)))),
        pow(rho.clone(), int(l as i128)),
        gen_laguerre(n - l - 1, &int(2 * l as i128 + 1), &rho),
    ]);
    let (cy, rest) = ylm_parts(l, m, theta, phi);
    over_root_pi(&c.mul(cy), mul2(radial, rest))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::print::show;

    #[test]
    fn coupling() {
        // <1/2 1/2 1/2 -1/2 | 1 0> = 1/sqrt(2)
        assert_eq!(show(&clebsch(1, 1, 1, -1, 2, 0)), "sqrt(2)/2");
        assert_eq!(show(&clebsch(1, 1, 1, -1, 0, 0)), "sqrt(2)/2");
        assert_eq!(show(&clebsch(1, -1, 1, 1, 0, 0)), "-sqrt(2)/2");
        // <1 1 1 -1 | 2 0> = 1/sqrt(6)
        assert_eq!(show(&clebsch(2, 2, 2, -2, 4, 0)), "sqrt(6)/6");
        // (1 1 2; 0 0 0) = sqrt(2/15); (1 1 1; 0 0 0) = 0 (odd sum)
        assert_eq!(show(&threej(2, 2, 4, 0, 0, 0)), "sqrt(30)/15");
        assert_eq!(show(&threej(2, 2, 2, 0, 0, 0)), "0");
        // {1 1 1; 1 1 1} = 1/6
        assert_eq!(show(&sixj([2, 2, 2, 2, 2, 2])), "1/6");
    }
}
