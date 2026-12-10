//! Fields on a curved space: Lie derivatives and symmetries, stress-energy tensors and
//! the field equations, surfaces in space, differential forms, frames and invariants.
//!
//! Everything here works on the tensor values of [`crate::tensor`].

use crate::build::*;
use crate::calc::deriv;
use crate::commands::names;
use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::geometry::{Components, Metric, curvature};
use crate::linalg::{self, Mat};
use crate::parser::Node;
use crate::print::show;
use crate::ratfun::tidy;
use crate::tensor::{address, metric_tensor, tuples, wrap};

/// the commands of this file
pub const OWN: &[&str] = &[
    "lie",
    "killingeqs",
    "conserved",
    "fluid",
    "emtensor",
    "fieldeqs",
    "secondform",
    "meancurvature",
    "principal",
    "extrinsic",
    "wedge",
    "ext",
    "hodge",
    "tetrad",
    "spinconnection",
    "invariants",
    "petrov",
];
/// those that give a tensor
pub const GIVES_TENSOR: &[&str] = &[
    "lie",
    "fluid",
    "emtensor",
    "extrinsic",
    "wedge",
    "ext",
    "hodge",
];

fn zero(e: &Expr) -> bool {
    e.is_zero() || crate::ratfun::is_zero(e) || crate::calc::simplify(e).is_zero()
}

fn equation(l: Expr, r: Expr) -> Expr {
    Expr::Apply("==".into(), vec![l, r])
}

/// A number standing in for an expression: coordinates of order one, parameters small
/// and unknown functions positive, which is where a metric has its usual signature
fn sample(e: &Expr, coords: &[String]) -> f64 {
    fn put(e: &Expr, coords: &[String]) -> Expr {
        match e {
            Expr::Sym(s) => {
                let v = match coords.iter().position(|c| c == s) {
                    Some(k) => 1.1 + 0.17 * k as f64,
                    None => 0.02 + 0.01 * (s.bytes().map(|b| b as u32).sum::<u32>() % 7) as f64,
                };
                Expr::float(v)
            }
            Expr::Apply(name, _) if name != "==" => {
                Expr::float(1.2 + 0.03 * (name.bytes().map(|b| b as u32).sum::<u32>() % 5) as f64)
            }
            _ => e.map_children(&mut |c| put(c, coords)),
        }
    }
    crate::numeric::value(&put(e, coords))
}

/// -1 when the expression is negative at the sample point, else 1
fn sign(e: &Expr, coords: &[String]) -> i128 {
    if sample(e, coords) < 0.0 { -1 } else { 1 }
}

/// The square root of an expression known to be positive: sqrt(r^2*sin(theta)^2) is r*sin(theta)
fn proot(e: &Expr) -> Expr {
    // every factor b^k becomes b^(k/2), so that roots meet in one form: sqrt(b) and 1/sqrt(b)
    fn one(f: &Expr) -> Expr {
        let (b, k) = f.base_exp();
        match k.num().and_then(|k| k.as_int()) {
            Some(k) if !f.is_number() => pow(b, rat(k, 2)),
            _ => pow(f.clone(), rat(1, 2)),
        }
    }
    match tidy(e) {
        Expr::Mul(fs) => mul(fs.iter().map(one).collect()),
        other => one(&other),
    }
}

/// every ordering of 0..k with its sign
fn permutations(k: usize) -> Vec<(Vec<usize>, i128)> {
    let mut out = vec![(vec![], 1)];
    for i in 0..k {
        let mut next = vec![];
        for (p, s) in &out {
            for at in 0..=p.len() {
                let mut q: Vec<usize> = p.clone();
                q.insert(at, i);
                next.push((q, if (p.len() - at) % 2 == 0 { *s } else { -*s }));
            }
        }
        out = next;
    }
    out
}

/// the sign of the ordering ix of distinct numbers (0 when two are equal)
fn parity(ix: &[usize]) -> i128 {
    let mut s = 1;
    for i in 0..ix.len() {
        for j in i + 1..ix.len() {
            if ix[i] == ix[j] {
                return 0;
            }
            if ix[i] > ix[j] {
                s = -s;
            }
        }
    }
    s
}

fn factorial(k: usize) -> i128 {
    (1..=k as i128).product()
}

fn same_metric(a: &Metric, b: &Metric, what: &str) -> R<()> {
    if a.coords != b.coords || a.g != b.g {
        return Err(format!("{}: the two belong to different metrics", what));
    }
    Ok(())
}

/// every index down
fn lowered(t: &Components) -> R<Components> {
    let mut t = t.clone();
    for k in 0..t.rank() {
        if t.upper[k] {
            t = t.moved(k, false)?;
        }
    }
    Ok(t)
}

/// every index up
fn raised(t: &Components) -> R<Components> {
    let mut t = t.clone();
    for k in 0..t.rank() {
        if !t.upper[k] {
            t = t.moved(k, true)?;
        }
    }
    Ok(t)
}

/// a vector with its index up
fn vector(v: &Components, what: &str) -> R<Components> {
    if v.rank() != 1 || !v.tensorial {
        return Err(format!(
            "{}: the direction is a vector, such as tensor(g, \"u\", [1 0])",
            what
        ));
    }
    if v.upper[0] {
        Ok(v.clone())
    } else {
        v.moved(0, true)
    }
}

// ---------- symmetries ----------

/// The Lie derivative of a tensor along the vector v: how the tensor changes when
/// dragged along the flow of v. It needs no connection, only partial derivatives.
pub fn lie(v: &Components, t: &Components) -> R<Components> {
    let v = vector(v, "lie")?;
    same_metric(&v.metric, &t.metric, "lie")?;
    if !t.tensorial {
        return Err("lie: Christoffel symbols are not a tensor".into());
    }
    let n = t.coords.len();
    let r = t.rank();
    let values = tuples(r, n)
        .iter()
        .map(|ix| {
            let mut ts = vec![];
            for c in 0..n {
                if !v.values[c].is_zero() {
                    ts.push(mul2(
                        v.values[c].clone(),
                        deriv(&t.values[address(ix, n)], &t.coords[c]),
                    ));
                }
            }
            for k in 0..r {
                for c in 0..n {
                    let mut from = ix.clone();
                    from[k] = c;
                    let tv = &t.values[address(&from, n)];
                    if tv.is_zero() {
                        continue;
                    }
                    if t.upper[k] {
                        ts.push(neg(mul2(tv.clone(), deriv(&v.values[ix[k]], &t.coords[c]))));
                    } else {
                        ts.push(mul2(tv.clone(), deriv(&v.values[c], &t.coords[ix[k]])));
                    }
                }
            }
            add(ts)
        })
        .collect();
    let out = Components::tensor(&t.metric, t.upper.clone(), values);
    Ok(out.map(|v| if zero(v) { Expr::zero() } else { v.clone() }))
}

/// The Killing equations of a metric for a vector field with unknown components
/// v_<coordinate>(coordinates): the Lie derivative of the metric along it is zero
pub fn killing_equations(m: &Metric) -> R<Expr> {
    let n = m.dim();
    let args: Vec<Expr> = m.coords.iter().map(|c| Expr::sym(c)).collect();
    let v: Vec<Expr> = m
        .coords
        .iter()
        .map(|c| Expr::Apply(format!("v_{}", c), args.clone()))
        .collect();
    let field = Components::tensor(m, vec![true], v);
    let l = lie(&field, &metric_tensor(m)?)?;
    let mut eqs: Vec<Expr> = vec![];
    for a in 0..n {
        for b in a..n {
            let e = &l.values[address(&[a, b], n)];
            if !e.is_zero() {
                let eq = equation(e.clone(), Expr::zero());
                if !eqs.contains(&eq) {
                    eqs.push(eq);
                }
            }
        }
    }
    Ok(Expr::Matrix(vec![eqs]))
}

fn speed(x: &str, s: &str) -> Expr {
    Expr::Apply(format!("{}'", x), vec![Expr::sym(s)])
}

/// g_ab v^a dx^b/ds: constant along every geodesic when v is a Killing vector
pub fn conserved(m: &Metric, v: &Components, s: &str) -> R<Expr> {
    let v = vector(v, "conserved")?;
    same_metric(&v.metric, m, "conserved")?;
    let l = lie(&v, &metric_tensor(m)?)?;
    if l.values.iter().any(|x| !zero(x)) {
        return Err("conserved: this vector is not a symmetry of the metric (lie(v, g) is not zero), so it gives no conserved quantity".into());
    }
    let g = m.lower()?;
    let n = m.dim();
    let mut ts = vec![];
    for a in 0..n {
        for b in 0..n {
            ts.push(mul(vec![
                g[a][b].clone(),
                v.values[a].clone(),
                speed(&m.coords[b], s),
            ]));
        }
    }
    Ok(tidy(&add(ts)))
}

/// The coordinates the metric does not depend on, each with its conserved quantity
pub fn cyclic(m: &Metric, s: &str) -> R<Vec<(String, Expr)>> {
    let g = m.lower()?;
    let n = m.dim();
    let mut out = vec![];
    for c in 0..n {
        if g.iter().flatten().all(|x| zero(&deriv(x, &m.coords[c]))) {
            let q = add((0..n)
                .map(|b| mul2(g[c][b].clone(), speed(&m.coords[b], s)))
                .collect());
            out.push((m.coords[c].clone(), tidy(&q)));
        }
    }
    Ok(out)
}

// ---------- matter and the field equations ----------

/// LDL^T of the metric: g_ab = sum_k D_k L_ak L_bk
fn ldl(g: &Mat) -> R<(Mat, Vec<Expr>)> {
    let n = g.len();
    let mut l = linalg::filled(n, n, Expr::zero());
    let mut d = vec![Expr::zero(); n];
    for j in 0..n {
        let mut ts = vec![g[j][j].clone()];
        for k in 0..j {
            ts.push(neg(mul(vec![
                l[j][k].clone(),
                l[j][k].clone(),
                d[k].clone(),
            ])));
        }
        d[j] = tidy(&add(ts));
        if zero(&d[j]) {
            return Err("the frame is built coordinate by coordinate, and this order meets a null direction; list the coordinates in another order (recoord)".into());
        }
        l[j][j] = Expr::one();
        for i in j + 1..n {
            let mut ts = vec![g[i][j].clone()];
            for k in 0..j {
                ts.push(neg(mul(vec![
                    l[i][k].clone(),
                    l[j][k].clone(),
                    d[k].clone(),
                ])));
            }
            l[i][j] = tidy(&div(add(ts), d[j].clone()));
        }
    }
    Ok((l, d))
}

/// An orthonormal frame: the rows are the covectors e^a, with g = e.' * eta * e and
/// eta the diagonal of signs returned with it
pub fn tetrad(m: &Metric) -> R<(Mat, Vec<i128>)> {
    let g = m.lower()?;
    let n = m.dim();
    let (l, d) = ldl(&g)?;
    let eta: Vec<i128> = d.iter().map(|x| sign(x, &m.coords)).collect();
    let mut e = linalg::filled(n, n, Expr::zero());
    for a in 0..n {
        let root = proot(&mul2(Expr::int(eta[a]), d[a].clone()));
        for mu in 0..n {
            e[a][mu] = tidy(&mul2(root.clone(), l[mu][a].clone()));
        }
    }
    Ok((e, eta))
}

/// 1 for a metric with mostly plus signs (-+++ or all plus), -1 for mostly minus (+---)
fn mostly(m: &Metric) -> R<i128> {
    let (_, d) = ldl(&m.lower()?)?;
    let minus = d.iter().filter(|x| sign(x, &m.coords) < 0).count();
    Ok(if 2 * minus > d.len() { -1 } else { 1 })
}

/// The stress-energy tensor of a perfect fluid, T_ab = (rho + p) u_a u_b + p g_ab
/// (with the sign of the last term following the signature)
pub fn fluid(m: &Metric, rho: &Expr, p: &Expr, u: Option<&Components>) -> R<Components> {
    let g = m.lower()?;
    let n = m.dim();
    let u: Vec<Expr> = match u {
        Some(u) => {
            if u.rank() != 1 || !u.tensorial {
                return Err(
                    "fluid: the velocity is a vector, such as tensor(g, \"u\", [1 0 0 0])".into(),
                );
            }
            same_metric(&u.metric, m, "fluid")?;
            lowered(u)?.values
        }
        None => {
            // at rest in these coordinates: u^0 = 1/sqrt(|g_00|)
            let s = sign(&g[0][0], &m.coords);
            let u0 = pow(proot(&mul2(Expr::int(s), g[0][0].clone())), Expr::int(-1));
            (0..n)
                .map(|a| tidy(&mul2(g[a][0].clone(), u0.clone())))
                .collect()
        }
    };
    let gu = m.raised()?;
    let mut ts = vec![];
    for a in 0..n {
        for b in 0..n {
            ts.push(mul(vec![gu[a][b].clone(), u[a].clone(), u[b].clone()]));
        }
    }
    let norm = tidy(&add(ts));
    let s = if zero(&add2(norm.clone(), Expr::one())) {
        -1
    } else if zero(&sub(norm.clone(), Expr::one())) {
        1
    } else {
        return Err(format!(
            "fluid: the velocity must be a unit vector in time, g_ab u^a u^b = -1 (or 1 for a +--- metric), but it is {}",
            show(&norm)
        ));
    };
    let values = tuples(2, n)
        .iter()
        .map(|ix| {
            add2(
                mul(vec![
                    add2(rho.clone(), p.clone()),
                    u[ix[0]].clone(),
                    u[ix[1]].clone(),
                ]),
                mul(vec![Expr::int(-s), p.clone(), g[ix[0]][ix[1]].clone()]),
            )
        })
        .collect();
    Ok(Components::tensor(m, vec![false, false], values))
}

/// The stress-energy tensor of an electromagnetic field F_ab:
/// T_ab = F_ac F_b^c - g_ab F_cd F^cd / 4
pub fn emtensor(f: &Components) -> R<Components> {
    if f.rank() != 2 || !f.tensorial {
        return Err(
            "emtensor: the field is a tensor with two indices, such as ext(A) for a potential A"
                .into(),
        );
    }
    let m = &f.metric;
    let n = m.dim();
    let fl = lowered(f)?;
    let fu = raised(f)?;
    let gu = m.raised()?;
    let g = m.lower()?;
    let at = |t: &Components, a: usize, b: usize| t.values[address(&[a, b], n)].clone();
    let square = tidy(&add(tuples(2, n)
        .iter()
        .map(|ix| mul2(at(&fl, ix[0], ix[1]), at(&fu, ix[0], ix[1])))
        .collect()));
    // F_b^c
    let mixed: Mat = (0..n)
        .map(|b| {
            (0..n)
                .map(|c| {
                    add((0..n)
                        .map(|d| mul2(at(&fl, b, d), gu[d][c].clone()))
                        .collect())
                })
                .collect()
        })
        .collect();
    let s = mostly(m)?;
    let values = tuples(2, n)
        .iter()
        .map(|ix| {
            let (a, b) = (ix[0], ix[1]);
            let mut ts: Vec<Expr> = (0..n)
                .map(|c| mul2(at(&fl, a, c), mixed[b][c].clone()))
                .collect();
            ts.push(mul(vec![rat(-1, 4), g[a][b].clone(), square.clone()]));
            mul2(Expr::int(s), add(ts))
        })
        .collect();
    Ok(Components::tensor(m, vec![false, false], values))
}

/// Einstein's equations G^a_b + Lambda delta^a_b == 8 pi T^a_b (G = c = 1), one equation
/// per component that is not already satisfied and does not repeat an earlier one.
/// With one index up the equations of a symmetric space come out the same, not as
/// multiples of each other.
pub fn field_equations(m: &Metric, t: Option<&Components>, lambda: &Expr) -> R<Expr> {
    let n = m.dim();
    let cv = curvature(m)?;
    let gu = m.raised()?;
    let mixed = |low: &[Expr], a: usize, b: usize| {
        add((0..n)
            .map(|c| mul2(gu[a][c].clone(), low[address(&[c, b], n)].clone()))
            .collect())
    };
    let ein = cv.einstein();
    let t = match t {
        Some(t) => {
            if t.rank() != 2 || !t.tensorial {
                return Err(
                    "fieldeqs: the source is a tensor with two indices, such as fluid(g, rho, p)"
                        .into(),
                );
            }
            same_metric(&t.metric, m, "fieldeqs")?;
            Some(lowered(t)?)
        }
        None => None,
    };
    let mut eqs: Vec<Expr> = vec![];
    let mut gaps: Vec<Expr> = vec![];
    for a in 0..n {
        for b in 0..n {
            let delta = if a == b { lambda.clone() } else { Expr::zero() };
            let l = tidy(&add2(mixed(&ein, a, b), delta));
            let r = match &t {
                Some(t) => tidy(&mul(vec![Expr::int(8), pi(), mixed(&t.values, a, b)])),
                None => Expr::zero(),
            };
            let gap = tidy(&sub(l.clone(), r.clone()));
            if zero(&gap) {
                continue;
            }
            // the same equation again, or a multiple of it by a function of the coordinates alone;
            // a factor holding a parameter (rho, Lambda, p1) can vanish, so it makes a new equation
            let repeat = gaps.iter().any(|g| {
                let ratio = tidy(&div(gap.clone(), g.clone()));
                !has_unknown(&ratio) && ratio.symbols().iter().all(|v| m.coords.contains(v))
            });
            if !repeat {
                gaps.push(gap);
                eqs.push(equation(l, r));
            }
        }
    }
    Ok(Expr::Matrix(vec![eqs]))
}

/// whether an expression holds an unknown function such as a(t) or one of its derivatives
fn has_unknown(e: &Expr) -> bool {
    let mut found = matches!(e, Expr::Apply(..));
    e.map_children(&mut |c| {
        found = found || has_unknown(c);
        c.clone()
    });
    found
}

// ---------- surfaces ----------

/// The first and second fundamental forms of the surface X(u, v) in space, with the
/// unit normal along X_u x X_v
fn surface(x: &[Expr], uv: &[String]) -> R<(Mat, Mat)> {
    if x.len() != 3 || uv.len() != 2 {
        return Err(
            "give the surface as [x y z] in two parameters, as in ([u*cos(v) u*sin(v) v], [u v])"
                .into(),
        );
    }
    let d = |e: &[Expr], u: &str| -> Vec<Expr> { e.iter().map(|c| deriv(c, u)).collect() };
    let dot = |a: &[Expr], b: &[Expr]| {
        tidy(&add(a
            .iter()
            .zip(b)
            .map(|(p, q)| mul2(p.clone(), q.clone()))
            .collect()))
    };
    let t = [d(x, &uv[0]), d(x, &uv[1])];
    let normal = vec![
        sub(
            mul2(t[0][1].clone(), t[1][2].clone()),
            mul2(t[0][2].clone(), t[1][1].clone()),
        ),
        sub(
            mul2(t[0][2].clone(), t[1][0].clone()),
            mul2(t[0][0].clone(), t[1][2].clone()),
        ),
        sub(
            mul2(t[0][0].clone(), t[1][1].clone()),
            mul2(t[0][1].clone(), t[1][0].clone()),
        ),
    ];
    let g: Mat = (0..2)
        .map(|i| (0..2).map(|j| dot(&t[i], &t[j])).collect())
        .collect();
    let area = tidy(&crate::calc::simplify(&sub(
        mul2(g[0][0].clone(), g[1][1].clone()),
        mul2(g[0][1].clone(), g[0][1].clone()),
    )));
    if zero(&area) {
        return Err("this is not a surface: the two parameter directions are parallel".into());
    }
    let len = proot(&area);
    let h: Mat = (0..2)
        .map(|i| {
            (0..2)
                .map(|j| {
                    let second = d(&t[i], &uv[j]);
                    tidy(&crate::calc::simplify(&div(
                        dot(&normal, &second),
                        len.clone(),
                    )))
                })
                .collect()
        })
        .collect();
    Ok((g, h))
}

/// mean curvature H and Gaussian curvature K from the two fundamental forms
fn mean_and_gauss(g: &Mat, h: &Mat) -> (Expr, Expr) {
    let det = |m: &Mat| {
        sub(
            mul2(m[0][0].clone(), m[1][1].clone()),
            mul2(m[0][1].clone(), m[1][0].clone()),
        )
    };
    let w = det(g);
    let mean = div(
        add(vec![
            mul2(g[0][0].clone(), h[1][1].clone()),
            mul(vec![Expr::int(-2), g[0][1].clone(), h[0][1].clone()]),
            mul2(g[1][1].clone(), h[0][0].clone()),
        ]),
        mul2(Expr::int(2), w.clone()),
    );
    (
        tidy(&crate::calc::simplify(&mean)),
        tidy(&crate::calc::simplify(&div(det(h), w))),
    )
}

/// The extrinsic curvature of the hypersurface f = constant: K_ab = h_a^c h_b^d nabla_c n_d,
/// with n the unit normal along the gradient of f and h the projection onto the surface
pub fn extrinsic(m: &Metric, f: &Expr, eps: Option<i128>) -> R<Components> {
    let n = m.dim();
    let gu = m.raised()?;
    let df: Vec<Expr> = m.coords.iter().map(|x| deriv(f, x)).collect();
    let mut ts = vec![];
    for a in 0..n {
        for b in 0..n {
            ts.push(mul(vec![gu[a][b].clone(), df[a].clone(), df[b].clone()]));
        }
    }
    let norm2 = tidy(&add(ts));
    if zero(&norm2) {
        return Err("extrinsic: the gradient of f is zero or null here, so the surface f = constant has no unit normal".into());
    }
    let eps = eps.unwrap_or_else(|| sign(&norm2, &m.coords));
    let len = proot(&mul2(Expr::int(eps), norm2));
    let normal: Vec<Expr> = df
        .iter()
        .map(|x| tidy(&div(x.clone(), len.clone())))
        .collect();
    let nt = Components::tensor(m, vec![false], normal.clone());
    let cov = nt.covd()?;
    // nabla_c n_d sits at [d, c]
    let dn = |c: usize, d: usize| cov.values[address(&[d, c], n)].clone();
    let up: Vec<Expr> = (0..n)
        .map(|c| {
            add((0..n)
                .map(|d| mul2(gu[c][d].clone(), normal[d].clone()))
                .collect())
        })
        .collect();
    let project = |a: usize, c: usize| {
        let delta = if a == c { Expr::one() } else { Expr::zero() };
        sub(
            delta,
            mul(vec![Expr::int(eps), normal[a].clone(), up[c].clone()]),
        )
    };
    let values = tuples(2, n)
        .iter()
        .map(|ix| {
            let mut ts = vec![];
            for c in 0..n {
                for d in 0..n {
                    let v = dn(c, d);
                    if !v.is_zero() {
                        ts.push(mul(vec![project(ix[0], c), project(ix[1], d), v]));
                    }
                }
            }
            crate::calc::simplify(&add(ts))
        })
        .collect();
    Ok(Components::tensor(m, vec![false, false], values))
}

// ---------- differential forms ----------

/// a form: every index down, and antisymmetric in every pair
fn form(t: &Components, what: &str) -> R<Components> {
    if !t.tensorial {
        return Err(format!("{}: Christoffel symbols are not a tensor", what));
    }
    let t = lowered(t)?;
    let n = t.coords.len();
    for ix in tuples(t.rank(), n) {
        for k in 1..t.rank() {
            let mut sw = ix.clone();
            sw.swap(k - 1, k);
            if !zero(&add2(
                t.values[address(&ix, n)].clone(),
                t.values[address(&sw, n)].clone(),
            )) {
                return Err(format!(
                    "{}: a form changes sign when two of its indices are swapped; antisymmetrize(t, {}, {}) makes one",
                    what,
                    k - 1,
                    k
                ));
            }
        }
    }
    Ok(t)
}

/// The wedge product of a p-form and a q-form
pub fn wedge(a: &Components, b: &Components) -> R<Components> {
    same_metric(&a.metric, &b.metric, "wedge")?;
    let (a, b) = (form(a, "wedge")?, form(b, "wedge")?);
    let (p, q) = (a.rank(), b.rank());
    let n = a.coords.len();
    let perms = permutations(p + q);
    let scale = rat(1, factorial(p) * factorial(q));
    let values = tuples(p + q, n)
        .iter()
        .map(|ix| {
            if parity(ix) == 0 {
                return Expr::zero();
            }
            let ts = perms
                .iter()
                .map(|(s, sg)| {
                    let at: Vec<usize> = s.iter().map(|k| ix[*k]).collect();
                    mul(vec![
                        Expr::int(*sg),
                        a.values[address(&at[..p], n)].clone(),
                        b.values[address(&at[p..], n)].clone(),
                    ])
                })
                .collect();
            mul2(scale.clone(), add(ts))
        })
        .collect();
    Ok(Components::tensor(&a.metric, vec![false; p + q], values))
}

/// The exterior derivative of a p-form, a (p+1)-form with the new index first
pub fn ext(a: &Components) -> R<Components> {
    let a = form(a, "ext")?;
    let p = a.rank();
    let n = a.coords.len();
    let values = tuples(p + 1, n)
        .iter()
        .map(|ix| {
            if parity(ix) == 0 {
                return Expr::zero();
            }
            add((0..=p)
                .map(|k| {
                    let mut rest = ix.clone();
                    rest.remove(k);
                    let d = deriv(&a.values[address(&rest, n)], &a.coords[ix[k]]);
                    if k % 2 == 0 { d } else { neg(d) }
                })
                .collect())
        })
        .collect();
    Ok(Components::tensor(&a.metric, vec![false; p + 1], values))
}

/// sqrt(|det g|), the density of the volume form
fn volume(m: &Metric) -> R<Expr> {
    let det = tidy(&linalg::det(&m.lower()?).map_err(|e| e.to_string())?);
    Ok(proot(&mul2(Expr::int(sign(&det, &m.coords)), det)))
}

/// The Hodge dual of the p-form with the given components (rank 0: a function): an
/// (n-p)-form, or a function when p = n
pub fn hodge(m: &Metric, p: usize, lower: &[Expr]) -> R<Expr> {
    let n = m.dim();
    if p > n {
        return Err(format!(
            "hodge: a form on this space has at most {} indices",
            n
        ));
    }
    let up = if p == 0 {
        lower.to_vec()
    } else {
        raised(&Components::tensor(m, vec![false; p], lower.to_vec()))?.values
    };
    let vol = volume(m)?;
    let scale = div(vol, Expr::int(factorial(p)));
    let front = tuples(p, n);
    let values: Vec<Expr> = tuples(n - p, n)
        .iter()
        .map(|back| {
            if parity(back) == 0 {
                return Expr::zero();
            }
            let ts = front
                .iter()
                .filter_map(|f| {
                    let mut all = f.clone();
                    all.extend(back);
                    let s = parity(&all);
                    let v = &up[address(f, n)];
                    (s != 0 && !v.is_zero()).then(|| mul2(Expr::int(s), v.clone()))
                })
                .collect();
            mul2(scale.clone(), add(ts))
        })
        .collect();
    if p == n {
        return Ok(tidy(&values[0]));
    }
    Ok(wrap(Components::tensor(m, vec![false; n - p], values)))
}

// ---------- frames and invariants ----------

/// The spin connection of the frame of [`tetrad`]: item mu is the matrix
/// omega_mu^a_b = e^a_nu (d_mu E^nu_b + Gamma^nu_mu,lambda E^lambda_b)
pub fn spin_connection(m: &Metric) -> R<Expr> {
    let n = m.dim();
    let (e, _) = tetrad(m)?;
    let big = linalg::inverse(&e).map_err(|x| x.to_string())?;
    let big: Mat = big.iter().map(|r| r.iter().map(tidy).collect()).collect();
    let cv = curvature(m)?;
    let items = (0..n)
        .map(|mu| {
            let rows = (0..n)
                .map(|a| {
                    (0..n)
                        .map(|b| {
                            let mut ts = vec![];
                            for nu in 0..n {
                                if e[a][nu].is_zero() {
                                    continue;
                                }
                                let mut inner = vec![deriv(&big[nu][b], &m.coords[mu])];
                                for la in 0..n {
                                    inner.push(mul2(
                                        cv.gamma(nu, mu, la).clone(),
                                        big[la][b].clone(),
                                    ));
                                }
                                ts.push(mul2(e[a][nu].clone(), add(inner)));
                            }
                            tidy(&crate::calc::simplify(&add(ts)))
                        })
                        .collect()
                })
                .collect();
            Expr::Matrix(rows)
        })
        .collect();
    Ok(crate::lang::list(items))
}

/// t_abcd t^abcd for components with every index down
fn squared(lower: &[Expr], rank: usize, gu: &Mat) -> Expr {
    let n = gu.len();
    let mut up = lower.to_vec();
    for k in 0..rank {
        let prev = up.clone();
        for ix in tuples(rank, n) {
            let mut ts = vec![];
            for b in 0..n {
                if gu[ix[k]][b].is_zero() {
                    continue;
                }
                let mut from = ix.clone();
                from[k] = b;
                ts.push(mul2(gu[ix[k]][b].clone(), prev[address(&from, n)].clone()));
            }
            up[address(&ix, n)] = tidy(&add(ts));
        }
    }
    tidy(&add(lower
        .iter()
        .zip(&up)
        .map(|(a, b)| mul2(a.clone(), b.clone()))
        .collect()))
}

/// The scalars built from the curvature, which do not depend on the coordinates
pub fn invariants(m: &Metric) -> R<Expr> {
    let cv = curvature(m)?;
    let gu = m.raised()?;
    let mut out = vec![
        ("ricciscalar".to_string(), cv.ricci_scalar().clone()),
        ("ricci2".to_string(), squared(cv.ricci(), 2, &gu)),
        ("kretschmann".to_string(), cv.kretschmann().clone()),
    ];
    if m.dim() >= 3 {
        out.push(("weyl2".to_string(), squared(&cv.weyl()?, 4, &gu)));
    }
    Ok(crate::lang::record(out))
}

/// a + j b, where j = i sqrt(|det g|) is never written out: j^2 = det g for a spacetime,
/// so sums and products stay free of roots and of i
type Pair = (Expr, Expr);

/// The Petrov type of a four-dimensional spacetime. The Weyl tensor and its dual,
/// contracted twice with a vector t that is not null, give a linear map
/// Q^a_b = (C^a_cbd + i *C^a_cbd) t^c t^d / (t.t) whose eigenvalue pattern is the type.
/// With one index up no frame is needed, and the only root, sqrt(|det g|) in the dual,
/// is carried as a symbol with a known square.
pub fn petrov(m: &Metric) -> R<(String, String)> {
    if m.dim() != 4 {
        return Err("petrov: the classification is for four dimensions".into());
    }
    let n = 4;
    let g = m.lower()?;
    let gu = m.raised()?;
    let det = tidy(&linalg::det(&g).map_err(|e| e.to_string())?);
    if sign(&det, &m.coords) > 0 {
        return Err("petrov: the metric needs one time direction and three of space".into());
    }
    let Some(c0) = (0..n).find(|c| !zero(&g[*c][*c])) else {
        return Err(
            "petrov: every coordinate direction is null; change one coordinate with recoord".into(),
        );
    };
    let cv = curvature(m)?;
    let w = cv.weyl()?;
    let at = |a: usize, b: usize, c: usize, d: usize| &w[address(&[a, b, c, d], n)];
    let norm = g[c0][c0].clone();
    // C^{mn}_{b c0}: the first pair of indices up
    let mut up2 = vec![Expr::zero(); n * n * n];
    for mm in 0..n {
        for nn in 0..n {
            for b in 0..n {
                let mut ts = vec![];
                for f in 0..n {
                    for h in 0..n {
                        let v = at(f, h, b, c0);
                        if !v.is_zero() && !gu[mm][f].is_zero() && !gu[nn][h].is_zero() {
                            ts.push(mul(vec![gu[mm][f].clone(), gu[nn][h].clone(), v.clone()]));
                        }
                    }
                }
                up2[address(&[mm, nn, b], n)] = tidy(&add(ts));
            }
        }
    }
    let mut q: Vec<Vec<Pair>> = vec![vec![(Expr::zero(), Expr::zero()); n]; n];
    for a in 0..n {
        for b in 0..n {
            let mut electric = vec![];
            let mut magnetic = vec![];
            for e in 0..n {
                if gu[a][e].is_zero() {
                    continue;
                }
                electric.push(mul2(gu[a][e].clone(), at(e, c0, b, c0).clone()));
                for mm in 0..n {
                    for nn in 0..n {
                        let s = parity(&[e, c0, mm, nn]);
                        let v = &up2[address(&[mm, nn, b], n)];
                        if s != 0 && !v.is_zero() {
                            magnetic.push(mul(vec![rat(s, 2), gu[a][e].clone(), v.clone()]));
                        }
                    }
                }
            }
            q[a][b] = (
                tidy(&div(add(electric), norm.clone())),
                tidy(&div(add(magnetic), norm.clone())),
            );
        }
    }
    let times = |x: &Pair, y: &Pair| -> Pair {
        (
            add2(
                mul2(x.0.clone(), y.0.clone()),
                mul(vec![det.clone(), x.1.clone(), y.1.clone()]),
            ),
            add2(
                mul2(x.0.clone(), y.1.clone()),
                mul2(x.1.clone(), y.0.clone()),
            ),
        )
    };
    let plus = |x: &Pair, y: &Pair| -> Pair {
        (
            add2(x.0.clone(), y.0.clone()),
            add2(x.1.clone(), y.1.clone()),
        )
    };
    let settle = |x: Pair| -> Pair { (tidy(&x.0), tidy(&x.1)) };
    let nil = |x: &Pair| zero(&x.0) && zero(&x.1);
    let product = |x: &Vec<Vec<Pair>>, y: &Vec<Vec<Pair>>| -> Vec<Vec<Pair>> {
        (0..n)
            .map(|a| {
                (0..n)
                    .map(|b| {
                        let mut acc = (Expr::zero(), Expr::zero());
                        for c in 0..n {
                            if nil(&x[a][c]) || nil(&y[c][b]) {
                                continue;
                            }
                            acc = plus(&acc, &times(&x[a][c], &y[c][b]));
                        }
                        settle(acc)
                    })
                    .collect()
            })
            .collect()
    };
    let trace = |x: &Vec<Vec<Pair>>| {
        settle((0..n).fold((Expr::zero(), Expr::zero()), |acc, a| plus(&acc, &x[a][a])))
    };
    let none = |x: &Vec<Vec<Pair>>| x.iter().flatten().all(nil);
    if none(&q) {
        return Ok((
            "O".into(),
            "the Weyl tensor is zero: the spacetime is conformally flat".into(),
        ));
    }
    let q2 = product(&q, &q);
    let q3 = product(&q2, &q);
    let (a, b) = (trace(&q2), trace(&q3));
    if nil(&a) && nil(&b) {
        return Ok(if none(&q2) {
            ("N".into(), "Q is not zero but Q^2 is: four principal null directions coincide (pure radiation)".into())
        } else {
            ("III".into(), "every eigenvalue of Q is zero and Q^2 is not: three principal null directions coincide".into())
        });
    }
    let a2 = settle(times(&a, &a));
    let a3 = settle(times(&a2, &a));
    let b2 = settle(times(&b, &b));
    let special = settle((
        sub(a3.0, mul2(Expr::int(6), b2.0)),
        sub(a3.1, mul2(Expr::int(6), b2.1)),
    ));
    if !nil(&special) {
        return Ok(("I".into(), "Q has three different eigenvalues: the general type, four distinct principal null directions".into()));
    }
    // a double eigenvalue la = -b/a, the third is -2 la. Q can be made diagonal exactly
    // when Q (Q - la) (Q + 2 la) = 0, tested without dividing: Q (a Q + b) (a Q - 2 b) = 0
    let shifted = |k: i128| -> Vec<Vec<Pair>> {
        (0..n)
            .map(|r| {
                (0..n)
                    .map(|c| {
                        let aq = times(&a, &q[r][c]);
                        if r == c {
                            settle(plus(
                                &aq,
                                &(
                                    mul2(Expr::int(k), b.0.clone()),
                                    mul2(Expr::int(k), b.1.clone()),
                                ),
                            ))
                        } else {
                            settle(aq)
                        }
                    })
                    .collect()
            })
            .collect()
    };
    let minimal = product(&product(&q, &shifted(1)), &shifted(-2));
    Ok(if none(&minimal) {
        ("D".into(), "Q has a double eigenvalue and can be made diagonal: two double principal null directions, as for an isolated mass or black hole".into())
    } else {
        ("II".into(), "Q has a double eigenvalue and cannot be made diagonal: one double principal null direction".into())
    })
}

// ---------- commands ----------

fn flat(e: Expr) -> Vec<Expr> {
    match e {
        Expr::Matrix(m) => m.into_iter().flatten().collect(),
        other => vec![other],
    }
}

impl Session {
    /// a tensor, a metric (as its tensor) or, with the metric given, an expression
    fn pform_arg(
        &mut self,
        n: &Node,
        g: Option<&Node>,
        what: &str,
    ) -> R<(Metric, usize, Vec<Expr>)> {
        match g {
            None => {
                let t = self.tensor_arg(n, what)?;
                let t = form(&t, what)?;
                Ok((t.metric.clone(), t.rank(), t.values))
            }
            Some(g) => {
                let m = self.metric_arg(g, what)?;
                let f = self.eval_hidden(n, &m.coords)?;
                if !f.is_scalar() {
                    return Err(format!(
                        "{}: with a metric, the first argument is a function of the coordinates",
                        what
                    ));
                }
                Ok((m, 0, vec![f]))
            }
        }
    }

    fn surface_arg(&mut self, args: &[Node], f: &str) -> R<(Mat, Mat)> {
        let [x, uv] = args else {
            return Err(format!(
                "usage: {}([x y z], [u v]), a surface in space with parameters u and v",
                f
            ));
        };
        let uv = names(uv, "the parameters")?;
        let x = flat(self.eval_hidden(x, &uv)?);
        surface(&x, &uv).map_err(|e| format!("{}: {}", f, e))
    }

    pub(crate) fn spacetime_run(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        match (f, args) {
            ("lie", [v, t]) => {
                let v = self.tensor_arg(v, f)?;
                let what = self.eval_hidden(t, &v.coords)?;
                match &what {
                    Expr::Obj(o) => match o.as_ref() {
                        Obj::Components(t) => Ok(wrap(lie(&v, t)?)),
                        Obj::Metric(m) => Ok(wrap(lie(&v, &metric_tensor(m)?)?)),
                        other => Err(format!("lie: the second argument is a tensor, a metric or a function, got a {}", other.kind())),
                    },
                    e if e.is_scalar() => {
                        let v = vector(&v, f)?;
                        Ok(tidy(&add(v.values.iter().zip(&v.coords).map(|(c, x)| mul2(c.clone(), deriv(e, x))).collect())))
                    }
                    other => Err(format!("lie: the second argument is a tensor, a metric or a function, got {}", show(other))),
                }
            }
            ("lie", _) => Err("usage: lie(v, t), the Lie derivative of the tensor (or metric, or function) t along the vector v".into()),
            ("killingeqs", [g]) => {
                let m = self.metric_arg(g, f)?;
                let names: Vec<String> = m.coords.iter().map(|c| format!("v_{}", c)).collect();
                self.note(format!(
                    "The Killing equations for a vector field with components {}: a solution is a symmetry of the metric, and `conserved(g, v)` gives the quantity it keeps constant along geodesics.",
                    names.join(", ")
                ));
                killing_equations(&m)
            }
            ("killingeqs", _) => Err("usage: killingeqs(g), with g a metric".into()),
            ("conserved", [g, rest @ ..]) if rest.len() <= 2 => {
                let m = self.metric_arg(g, f)?;
                let param = |n: &Node| -> R<String> {
                    match n {
                        Node::Ident(s) => Ok(s.clone()),
                        _ => Err("conserved: the curve parameter is a name, such as s".to_string()),
                    }
                };
                let plain_name = |s: &Session, n: &Node| matches!(n, Node::Ident(x) if !s.vars.contains_key(x.as_str()));
                match rest {
                    [] | [_] if rest.is_empty() || plain_name(self, &rest[0]) => {
                        let s = if rest.is_empty() { "s".to_string() } else { param(&rest[0])? };
                        let found = cyclic(&m, &s)?;
                        if found.is_empty() {
                            self.note("The metric depends on every coordinate, so no conserved quantity can be read off; `conserved(g, v)` tests a vector field v.");
                        } else {
                            self.note(format!(
                                "The metric does not depend on {}, so each of these stays constant along a geodesic (one per such coordinate, in that order).",
                                found.iter().map(|(c, _)| c.clone()).collect::<Vec<_>>().join(", ")
                            ));
                        }
                        Ok(Expr::Matrix(vec![found.into_iter().map(|(_, q)| q).collect()]))
                    }
                    [v] => {
                        let v = self.tensor_arg(v, f)?;
                        conserved(&m, &v, "s")
                    }
                    [v, s] => {
                        let v = self.tensor_arg(v, f)?;
                        conserved(&m, &v, &param(s)?)
                    }
                    _ => unreachable!(),
                }
            }
            ("conserved", _) => Err("usage: conserved(g), conserved(g, v) or conserved(g, v, s), with v a vector field and s the curve parameter".into()),
            ("fluid", [g, rho, p, rest @ ..]) if rest.len() <= 1 => {
                let m = self.metric_arg(g, f)?;
                let rho = self.eval_hidden(rho, &m.coords)?;
                let p = self.eval_hidden(p, &m.coords)?;
                if !rho.is_scalar() || !p.is_scalar() {
                    return Err("fluid: the density and the pressure are expressions".into());
                }
                let u = match rest {
                    [u] => Some(self.tensor_arg(u, f)?),
                    _ => None,
                };
                Ok(wrap(fluid(&m, &rho, &p, u.as_ref())?))
            }
            ("fluid", _) => Err("usage: fluid(g, rho, p) for a fluid at rest in the coordinates, or fluid(g, rho, p, u) with velocity u".into()),
            ("emtensor", [t]) => {
                let t = self.tensor_arg(t, f)?;
                Ok(wrap(emtensor(&t)?))
            }
            ("emtensor", _) => Err("usage: emtensor(F), with F the field tensor (two indices)".into()),
            ("fieldeqs", [g, rest @ ..]) if rest.len() <= 2 => {
                let m = self.metric_arg(g, f)?;
                let t = match rest.first() {
                    // a plain 0 is no matter at all
                    Some(t) if !self.eval(t)?.is_zero() => Some(self.tensor_arg(t, f)?),
                    _ => None,
                };
                let lambda = match rest.get(1) {
                    Some(l) => self.eval_hidden(l, &m.coords)?,
                    None => Expr::zero(),
                };
                if !lambda.is_scalar() {
                    return Err("fieldeqs: the cosmological constant is a number or a name".into());
                }
                let eqs = field_equations(&m, t.as_ref(), &lambda)?;
                self.note(if matches!(&eqs, Expr::Matrix(r) if r.iter().all(|x| x.is_empty())) {
                    "Every component of the field equations holds: this metric solves them."
                } else {
                    "The field equations G^a_b + Lambda delta^a_b = 8 pi T^a_b (one index up, units with G = c = 1), one per component that does not already hold or repeat an earlier one."
                });
                Ok(eqs)
            }
            ("fieldeqs", _) => Err("usage: fieldeqs(g), fieldeqs(g, T) or fieldeqs(g, T, Lambda)".into()),
            ("secondform", _) => {
                let (_, h) = self.surface_arg(args, f)?;
                Ok(Expr::Matrix(h))
            }
            ("meancurvature", _) => {
                let (g, h) = self.surface_arg(args, f)?;
                Ok(mean_and_gauss(&g, &h).0)
            }
            ("principal", _) => {
                let (g, h) = self.surface_arg(args, f)?;
                let (mean, gauss) = mean_and_gauss(&g, &h);
                let root = proot(&crate::calc::simplify(&sub(pow(mean.clone(), Expr::int(2)), gauss)));
                Ok(Expr::Matrix(vec![vec![
                    tidy(&crate::calc::simplify(&sub(mean.clone(), root.clone()))),
                    tidy(&crate::calc::simplify(&add2(mean, root))),
                ]]))
            }
            ("extrinsic", [g, s, rest @ ..]) if rest.len() <= 1 => {
                let m = self.metric_arg(g, f)?;
                let s = self.eval_hidden(s, &m.coords)?;
                if !s.is_scalar() {
                    return Err("extrinsic: the surface is given by a function f of the coordinates, as the set f = constant".into());
                }
                let eps = match rest {
                    [e] => match self.eval(e)?.num().and_then(|k| k.as_int()) {
                        Some(k) if k == 1 || k == -1 => Some(k),
                        _ => return Err("extrinsic: the last argument is 1 (normal along space) or -1 (normal along time)".into()),
                    },
                    _ => None,
                };
                Ok(wrap(extrinsic(&m, &s, eps)?))
            }
            ("extrinsic", _) => Err("usage: extrinsic(g, f), the extrinsic curvature of the surface f = constant".into()),
            ("wedge", [a, b]) => {
                let (a, b) = (self.tensor_arg(a, f)?, self.tensor_arg(b, f)?);
                Ok(wrap(wedge(&a, &b)?))
            }
            ("wedge", _) => Err("usage: wedge(a, b), with a and b forms (tensors with every index down)".into()),
            ("ext", [a]) => {
                let a = self.tensor_arg(a, f)?;
                Ok(wrap(ext(&a)?))
            }
            ("ext", [e, g]) => {
                let (m, _, v) = self.pform_arg(e, Some(g), f)?;
                let d = m.coords.iter().map(|x| deriv(&v[0], x)).collect();
                Ok(wrap(Components::tensor(&m, vec![false], d)))
            }
            ("ext", _) => Err("usage: ext(a) for a form a, or ext(f, g) for a function f on the metric g".into()),
            ("hodge", [a]) => {
                let (m, p, v) = self.pform_arg(a, None, f)?;
                hodge(&m, p, &v)
            }
            ("hodge", [e, g]) => {
                let (m, p, v) = self.pform_arg(e, Some(g), f)?;
                hodge(&m, p, &v)
            }
            ("hodge", _) => Err("usage: hodge(a) for a form a, or hodge(f, g) for a function f on the metric g".into()),
            ("tetrad", [g]) => {
                let m = self.metric_arg(g, f)?;
                let (e, eta) = tetrad(&m)?;
                self.note(format!(
                    "Row a is the frame covector e^a in the coordinates {}. The metric is `e.' * eta * e` with eta = diag({}).",
                    m.coords.join(", "),
                    eta.iter().map(|s| s.to_string()).collect::<Vec<_>>().join(", ")
                ));
                Ok(Expr::Matrix(e))
            }
            ("tetrad", _) => Err("usage: tetrad(g), with g a metric".into()),
            ("spinconnection", [g]) => {
                let m = self.metric_arg(g, f)?;
                self.note(format!(
                    "Item k is the matrix omega^a_b for the coordinate {} (in order), in the frame of `tetrad(g)`.",
                    m.coords.join(", ")
                ));
                spin_connection(&m)
            }
            ("spinconnection", _) => Err("usage: spinconnection(g), with g a metric".into()),
            ("invariants", [g]) => {
                let m = self.metric_arg(g, f)?;
                self.note("ricciscalar is R, ricci2 is R_ab R^ab, kretschmann is R_abcd R^abcd and weyl2 is C_abcd C^abcd. They have the same value in every coordinate system.");
                invariants(&m)
            }
            ("invariants", _) => Err("usage: invariants(g), with g a metric".into()),
            ("petrov", [g]) => {
                let m = self.metric_arg(g, f)?;
                let (kind, why) = petrov(&m)?;
                self.note(format!("Petrov type {}: {}.", kind, why));
                Ok(Expr::Str(kind))
            }
            ("petrov", _) => Err("usage: petrov(g), with g a four-dimensional metric".into()),
            _ => Err(format!("{}: see help({})", f, f)),
        }
    }
}
