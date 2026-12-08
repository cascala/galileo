//! Galileo commands for the ECC lab: ec, econ, ecpoint, ecpoints, ecplot,
//! ecadd, ecneg, ecmul, eccount, ecorder, ecproblem, ecweakproblem, eclabrun,
//! ecscoreboard, ecscoreplot.
//!
//! A curve is the record {a, b, p}, a point the row [x y] and the point at
//! infinity []: plain values, so results read back as input.

use crate::eclab::{self as lab, Curve, Kind, Point, Problem};
use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::extra_cmd::big_of;
use crate::lang::{as_list, as_record, list, record};
use crate::parser::Node;
use crate::plot::{Figure, Series};
use crate::print::show;
use num_bigint::BigInt;
use num_integer::Integer;
use num_traits::ToPrimitive;
use std::rc::Rc;

/// the largest prime, in bits, that ecproblem draws (counting stays instant)
const MAX_BITS: u32 = 48;
/// point additions a method may spend unless told otherwise
const DEFAULT_LIMIT: u64 = 2_000_000;

fn int(n: u64) -> Expr {
    Expr::int(n as i128)
}

fn point_expr(p: Point) -> Expr {
    match p {
        Some((x, y)) => Expr::Matrix(vec![vec![int(x), int(y)]]),
        None => Expr::Matrix(vec![]),
    }
}

fn point_text(p: Point) -> String {
    match p {
        Some((x, y)) => format!("[{}, {}]", x, y),
        None => "[]".into(),
    }
}

fn curve_text(c: &Curve) -> String {
    format!("y^2 = x^3 + {}*x + {} mod {}", c.a, c.b, c.p)
}

fn curve_expr(c: &Curve) -> Expr {
    record(vec![
        ("a".into(), int(c.a)),
        ("b".into(), int(c.b)),
        ("p".into(), int(c.p)),
    ])
}

fn field<'a>(r: &'a [(String, Expr)], name: &str) -> Option<&'a Expr> {
    r.iter().find(|(k, _)| k == name).map(|(_, v)| v)
}

fn whole(e: &Expr, f: &str) -> R<u64> {
    big_of(e, f)?
        .to_u64()
        .ok_or_else(|| format!("{}: {} is outside 0 to 2^64", f, show(e)))
}

/// a whole number reduced mod p
fn residue(e: &Expr, p: u64, f: &str) -> R<u64> {
    Ok(big_of(e, f)?
        .mod_floor(&BigInt::from(p))
        .to_u64()
        .unwrap_or(0))
}

fn curve_of(e: &Expr, f: &str) -> R<Curve> {
    let bad = || {
        format!(
            "{}: expected a curve made by ec(a, b, p), got {}",
            f,
            show(e)
        )
    };
    let r = as_record(e).ok_or_else(bad)?;
    let a = whole(field(r, "a").ok_or_else(bad)?, f)?;
    let b = whole(field(r, "b").ok_or_else(bad)?, f)?;
    let p = whole(field(r, "p").ok_or_else(bad)?, f)?;
    Curve::new(a as i128, b as i128, p).map_err(|m| m.replacen("ec:", &format!("{}:", f), 1))
}

/// the two coordinates of a row [x y] reduced mod p, None for [], an error otherwise
fn coords_of(e: &Expr, c: &Curve, f: &str) -> R<Point> {
    let bad = || {
        format!(
            "{}: a point is a row [x y], or [] for the point at infinity; got {}",
            f,
            show(e)
        )
    };
    let Expr::Matrix(m) = e else {
        return Err(bad());
    };
    let v: Vec<&Expr> = m.iter().flatten().collect();
    match v.as_slice() {
        [] => Ok(None),
        [x, y] => Ok(Some((residue(x, c.p, f)?, residue(y, c.p, f)?))),
        _ => Err(bad()),
    }
}

fn point_of(e: &Expr, c: &Curve, f: &str) -> R<Point> {
    let pt = coords_of(e, c, f)?;
    if !c.on(pt) {
        return Err(format!(
            "{}: {} is not on the curve {}",
            f,
            show(e),
            curve_text(c)
        ));
    }
    Ok(pt)
}

fn problem_expr(pr: &Problem) -> Expr {
    record(vec![
        ("E".into(), curve_expr(&pr.curve)),
        ("G".into(), point_expr(Some(pr.g))),
        ("n".into(), int(pr.n)),
        ("N".into(), int(pr.group)),
        ("bits".into(), int(pr.bits as u64)),
        ("k".into(), int(pr.k)),
        ("Q".into(), point_expr(pr.q)),
    ])
}

fn problem_of(e: &Expr, f: &str) -> R<Problem> {
    let bad = || {
        format!(
            "{}: expected a challenge made by ecproblem(bits, seed), a record with E, G, n and Q; got {}",
            f,
            show(e)
        )
    };
    let r = as_record(e).ok_or_else(bad)?;
    let curve = curve_of(field(r, "E").ok_or_else(bad)?, f)?;
    let g = point_of(field(r, "G").ok_or_else(bad)?, &curve, f)?.ok_or_else(bad)?;
    let q = point_of(field(r, "Q").ok_or_else(bad)?, &curve, f)?;
    let n = whole(field(r, "n").ok_or_else(bad)?, f)?;
    if n == 0 || n >= 1 << 62 || curve.mul(n, Some(g)).is_some() {
        return Err(format!("{}: n must be the order of G, so that n*G = []", f));
    }
    let num = |name: &str| {
        field(r, name)
            .and_then(|v| big_of(v, f).ok())
            .and_then(|v| v.to_u64())
            .unwrap_or(0)
    };
    Ok(Problem {
        curve,
        g,
        n,
        group: num("N"),
        bits: num("bits") as u32,
        k: num("k"),
        q,
    })
}

/// 2^3 * 23^2 * 3413
fn factor_text(n: u64) -> String {
    let f = lab::factor(n);
    if f.is_empty() {
        return n.to_string();
    }
    f.iter()
        .map(|&(q, e)| {
            if e == 1 {
                q.to_string()
            } else {
                format!("{}^{}", q, e)
            }
        })
        .collect::<Vec<_>>()
        .join(" * ")
}

fn sqrt_text(n: u64) -> String {
    format!("{:.0}", (n as f64).sqrt())
}

/// a median: whole when it is
fn work_expr(w: f64) -> Expr {
    if w.fract() == 0.0 {
        Expr::int(w as i128)
    } else {
        Expr::float(w)
    }
}

fn usage(f: &str) -> String {
    match f {
        "ec" => "usage: ec(a, b, p), the curve y^2 = x^3 + a*x + b over the integers mod the prime p",
        "econ" => "usage: econ(E, P), whether the point P = [x y] is on the curve E = ec(a, b, p)",
        "ecneg" => "usage: ecneg(E, P), the point -P on the curve E = ec(a, b, p)",
        "ecpoint" => "usage: ecpoint(E, x), the point of E = ec(a, b, p) with that x, or with the next x that has one",
        "ecpoints" => "usage: ecpoints(E), every point of E = ec(a, b, p) except infinity, one row each",
        "ecplot" => "usage: ecplot(E), the points of E = ec(a, b, p) drawn",
        "eccount" => "usage: eccount(E), the number of points of E = ec(a, b, p), infinity included",
        "ecorder" => "usage: ecorder(E, P), the order of the point P on E = ec(a, b, p)",
        "ecadd" => "usage: ecadd(E, P, Q), the sum of two points of E = ec(a, b, p)",
        "ecmul" => "usage: ecmul(E, k, P), the point k*P on E = ec(a, b, p)",
        "ecproblem" => "usage: ecproblem(bits) or ecproblem(bits, seed), a discrete logarithm challenge on a curve with a prime number of points",
        "ecweakproblem" => "usage: ecweakproblem(bits) or ecweakproblem(bits, seed), a challenge on a curve whose number of points has only small prime factors",
        "eclabrun" => "usage: eclabrun(method, c) or eclabrun(method, c, limit), with c = ecproblem(bits, seed) and a method \"naive\", \"bsgs\", \"rho\" or \"ph\"",
        "ecscoreboard" => "usage: ecscoreboard(methods, bits, trials, limit), e.g. ecscoreboard([\"bsgs\" \"rho\"], 8:4:28)",
        _ => "usage: ecscoreplot(s), with s = ecscoreboard(methods, bits)",
    }
    .to_string()
}

impl Session {
    /// Some(result) if f is a command of the ECC lab
    pub(crate) fn eclab_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        let r = match f {
            "ec" => self.ec_new(args),
            "econ" | "ecneg" | "ecpoint" | "ecpoints" | "ecplot" | "eccount" | "ecorder" => {
                self.ec_basic(f, args)
            }
            "ecadd" => self.ec_add(args),
            "ecmul" => self.ec_mul(args),
            "ecproblem" | "ecweakproblem" => self.ec_problem(f, args),
            "eclabrun" => self.ec_labrun(args),
            "ecscoreboard" => self.ec_scoreboard(args),
            "ecscoreplot" => self.ec_scoreplot(args),
            _ => return None,
        };
        Some(r)
    }

    fn ec_args(&mut self, args: &[Node]) -> R<Vec<Expr>> {
        args.iter().map(|a| self.eval(a)).collect()
    }

    fn ec_num(&mut self, n: &Node, f: &str, lo: f64, hi: f64) -> R<f64> {
        let v = self.eval(n)?;
        let x = v
            .num()
            .map(|n| n.to_f64())
            .ok_or_else(|| format!("{}: expected a number, got {}", f, show(&v)))?;
        if !(lo..=hi).contains(&x) {
            return Err(format!("{}: {} is outside {} to {}", f, x, lo, hi));
        }
        Ok(x)
    }

    fn ec_new(&mut self, args: &[Node]) -> R<Expr> {
        if args.len() != 3 {
            return Err(usage("ec"));
        }
        let v = self.ec_args(args)?;
        let p = whole(&v[2], "ec")?;
        if !(5..1u64 << 62).contains(&p) || !lab::is_prime(p) {
            return Err("ec: p must be a prime above 3 and below 2^62".into());
        }
        let (a, b) = (residue(&v[0], p, "ec")?, residue(&v[1], p, "ec")?);
        let c = Curve::new(a as i128, b as i128, p)?;
        if self.teaching() {
            let mm = |x: u64, y: u64| ((x as u128 * y as u128) % p as u128) as u64;
            let disc = (4 * mm(mm(a, a), a) as u128 + 27 * mm(b, b) as u128) % p as u128;
            let w = (4.0 * p as f64).sqrt();
            self.note(format!(
                "The curve {}: the pairs (x, y) of numbers mod {} that satisfy the equation, plus one extra point at infinity, written []. \
                 It is not singular, since 4a^3 + 27b^2 = {} mod {} is not 0, so every point has one tangent line and any two points can be added (ecadd): the points form a group with [] as its zero. \
                 By Hasse's theorem the number of points is within 2 sqrt(p) of p + 1, here between {:.0} and {:.0} (eccount gives it). \
                 Multiplying a point by k (ecmul) is quick; finding k back from the result is the discrete logarithm problem that elliptic curve cryptography rests on (ecproblem, eclabrun).",
                curve_text(&c),
                p,
                disc,
                p,
                (p as f64 + 1.0 - w).ceil(),
                (p as f64 + 1.0 + w).floor()
            ));
        } else {
            self.note(format!(
                "The curve {}. Its points [x y], with the point at infinity [], form a group under ecadd.",
                curve_text(&c)
            ));
        }
        Ok(curve_expr(&c))
    }

    fn ec_basic(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        let want = match f {
            "econ" | "ecneg" | "ecpoint" | "ecorder" => 2,
            _ => 1,
        };
        if args.len() != want {
            return Err(usage(f));
        }
        let v = self.ec_args(args)?;
        let c = curve_of(&v[0], f)?;
        match f {
            "econ" => Ok(Expr::Bool(c.on(coords_of(&v[1], &c, f)?))),
            "ecneg" => Ok(point_expr(c.neg(point_of(&v[1], &c, f)?))),
            "ecpoint" => {
                let x = residue(&v[1], c.p, f)?;
                Ok(point_expr(Some(c.point_at(x))))
            }
            "ecpoints" | "ecplot" => {
                if c.p > 5000 {
                    return Err(format!(
                        "{}: p is too large to list every point (5000 at most); eccount(E) counts them",
                        f
                    ));
                }
                let pts = c.points();
                if f == "ecpoints" {
                    return Ok(Expr::Matrix(
                        pts.iter().map(|&(x, y)| vec![int(x), int(y)]).collect(),
                    ));
                }
                self.note(format!(
                    "The {} points of {} (and the point at infinity, which has no place in the picture). Mod p nothing is left of the smooth curve over the real numbers, only the symmetry: with [x, y] comes [x, p - y].",
                    pts.len(),
                    curve_text(&c)
                ));
                let s = Series {
                    label: "points".into(),
                    points: pts.iter().map(|&(x, y)| (x as f64, y as f64)).collect(),
                    markers: true,
                    ..Default::default()
                };
                let mut fig = Figure::new(vec![s], "x", "y", false);
                fig.title = curve_text(&c);
                Ok(Expr::Obj(Rc::new(Obj::Figure(fig))))
            }
            "eccount" => {
                let n = c.count();
                let p = c.p;
                let t = p as i128 + 1 - n as i128;
                let w = (4.0 * p as f64).sqrt();
                if self.teaching() {
                    let how = if p < 500 {
                        format!(
                            "Counted one x at a time: x^3 + a*x + b is a nonzero square mod {} for some x (two points each, [x, y] and [x, p - y]), zero for others (one point, y = 0), and a non-square for the rest (no point); the point at infinity is one more.",
                            p
                        )
                    } else {
                        format!(
                            "Counting one x at a time would take {} steps. Instead: the order of any point P divides the number of points N, so N*P = []. Baby steps and giant steps find every N in the Hasse interval with N*P = [] in about {:.0} point additions; a few points, on the curve and on its twist (which has 2p + 2 - N points), leave a single candidate (Shanks, Mestre).",
                            p,
                            2.0 * (2.0 * w).sqrt()
                        )
                    };
                    self.note(format!(
                        "{} has {} points, infinity included. Hasse's theorem: N = p + 1 - t with |t| <= 2 sqrt(p) = {:.1}; here t = {}. {}",
                        curve_text(&c),
                        n,
                        w,
                        t,
                        how
                    ));
                } else {
                    self.note(format!(
                        "{} points, infinity included: p + 1 - t with t = {}, inside Hasse's bound |t| <= 2 sqrt(p) = {:.1}.",
                        n, t, w
                    ));
                }
                Ok(int(n))
            }
            _ => {
                let pt = point_of(&v[1], &c, f)?;
                let group = c.count();
                let n = c.order(pt, group);
                if self.teaching() {
                    self.note(format!(
                        "The order of P is the smallest n > 0 with n*P = []. It divides the number of points N = {} = {} (Lagrange), so start from N and divide out each prime factor for as long as the result still sends P to []: that leaves {}. A point of order N would generate the whole group.",
                        group,
                        factor_text(group),
                        n
                    ));
                } else {
                    self.note(format!(
                        "{}*P = [] and no smaller positive multiple is; the order divides the number of points, {}.",
                        n, group
                    ));
                }
                Ok(int(n))
            }
        }
    }

    fn ec_add(&mut self, args: &[Node]) -> R<Expr> {
        if args.len() != 3 {
            return Err(usage("ecadd"));
        }
        let v = self.ec_args(args)?;
        let c = curve_of(&v[0], "ecadd")?;
        let pt = point_of(&v[1], &c, "ecadd")?;
        let qt = point_of(&v[2], &c, "ecadd")?;
        let r = c.add(pt, qt);
        if !self.teaching() {
            self.note("P + Q: the line through P and Q (the tangent when P = Q) meets the curve in one more point; its mirror image in the x-axis is the sum. A vertical line gives the point at infinity [].");
            return Ok(point_expr(r));
        }
        let p = c.p;
        let mm = |x: u64, y: u64| ((x as u128 * y as u128) % p as u128) as u64;
        match (pt, qt) {
            (None, _) | (_, None) => self.note(
                "The point at infinity [] is the zero of the group: adding it changes nothing.",
            ),
            (Some((x1, y1)), Some((x2, y2))) if x1 == x2 && (y1 + y2) % p == 0 => {
                self.note(format!(
                    "Q = [{}, {}] is the mirror image of P = [{}, {}]: the same x, and the two y add up to 0 mod {}. The line through them is vertical and meets the curve nowhere else, so the sum is the point at infinity: P + (-P) = [].",
                    x2, y2, x1, y1, p
                ));
            }
            (Some((x1, y1)), Some((x2, y2))) => {
                let (what, num, den) = if x1 == x2 {
                    (
                        format!(
                            "P = Q, so the line is the tangent at P, with slope s = (3*x1^2 + a)/(2*y1) = (3*{}^2 + {})/(2*{})",
                            x1, c.a, y1
                        ),
                        (mm(3, mm(x1, x1)) + c.a) % p,
                        (2 * y1) % p,
                    )
                } else {
                    (
                        format!(
                            "The line through P and Q has slope s = (y2 - y1)/(x2 - x1) = ({} - {})/({} - {})",
                            y2, y1, x2, x1
                        ),
                        (y2 + p - y1) % p,
                        (x2 + p - x1) % p,
                    )
                };
                let inv = lab::invmod(den, p).unwrap_or(0);
                let s = mm(num, inv);
                self.note(format!(
                    "{} = {}/{} mod {}. Dividing mod p is multiplying by the inverse: {}*{} = 1 mod {}, so s = {}*{} = {} mod {}. \
                     The line meets the curve in a third point with x3 = s^2 - x1 - x2 = {}^2 - {} - {} = {} mod {}; mirroring it in the x-axis gives y3 = s*(x1 - x3) - y1 = {} mod {}. So P + Q = {}.",
                    what,
                    num,
                    den,
                    p,
                    den,
                    inv,
                    p,
                    num,
                    inv,
                    s,
                    p,
                    s,
                    x1,
                    x2,
                    r.map_or(0, |r| r.0),
                    p,
                    r.map_or(0, |r| r.1),
                    p,
                    point_text(r)
                ));
            }
        }
        Ok(point_expr(r))
    }

    fn ec_mul(&mut self, args: &[Node]) -> R<Expr> {
        if args.len() != 3 {
            return Err(usage("ecmul"));
        }
        let v = self.ec_args(args)?;
        let c = curve_of(&v[0], "ecmul")?;
        let kb = big_of(&v[1], "ecmul")?;
        let mut pt = point_of(&v[2], &c, "ecmul")?;
        let negative = kb < BigInt::from(0);
        let mag = if negative { -kb } else { kb };
        let k = mag
            .to_u64()
            .ok_or_else(|| "ecmul: k must be below 2^64 in size".to_string())?;
        if negative {
            pt = c.neg(pt);
        }
        lab::reset_work();
        let r = c.mul(k, pt);
        let w = lab::work();
        if self.teaching() && k > 1 {
            self.note(format!(
                "k = {} is {:b} in binary. Reading its digits from the right: add the running point to the result where the digit is 1, and double the running point to move to the next digit. That takes {} point additions instead of the {} of adding P to itself one at a time. \
                 This is the easy direction of elliptic curve cryptography: a 256-bit k costs about 380 additions. Going back, from P and k*P to k, is the discrete logarithm problem (see ecproblem and eclabrun).",
                k,
                k,
                w,
                k - 1
            ));
        } else {
            self.note(format!(
                "k*P by doubling and adding: {} point additions, about 1.5 log2(k), instead of k - 1.",
                w
            ));
        }
        Ok(point_expr(r))
    }

    fn ec_problem(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        if args.is_empty() || args.len() > 2 {
            return Err(usage(f));
        }
        let bits = self.ec_num(&args[0], f, lab::MIN_BITS as f64, MAX_BITS as f64)? as u32;
        let seed = if args.len() == 2 {
            self.ec_num(&args[1], f, 0.0, 1e15)? as u64
        } else {
            0
        };
        let kind = if f == "ecproblem" {
            Kind::Prime
        } else {
            Kind::Smooth
        };
        let pr = lab::problem(bits, seed, kind)?;
        let order = if kind == Kind::Prime {
            format!("G has the prime order n = {}", pr.n)
        } else {
            format!(
                "The curve has N = {} = {} points, all prime factors below sqrt(p), and G has order n = {} = {}",
                pr.group,
                factor_text(pr.group),
                pr.n,
                factor_text(pr.n)
            )
        };
        if self.teaching() {
            let tail = if kind == Kind::Prime {
                "Real curves use a prime n near 2^256, where sqrt(n) = 2^128 additions are out of reach.".to_string()
            } else {
                format!(
                    "Here n is a product of small primes, so the method \"ph\" splits the problem into one small problem per prime factor: about {} additions for the largest, {}. That is why real curves have a prime number of points.",
                    sqrt_text(lab::factor(pr.n).last().map_or(1, |q| q.0)),
                    lab::factor(pr.n).last().map_or(1, |q| q.0)
                )
            };
            self.note(format!(
                "A discrete logarithm challenge on the curve {}: find k with Q = k*G, where G = {} and Q = {}. {}. \
                 Going forward is cheap: Q = k*G takes about {} point additions by doubling and adding. Going back by trying k = 1, 2, 3, ... takes about n/2 = {} additions (\"naive\"); the best methods that work on any curve take about sqrt(n) = {} (\"bsgs\", \"rho\"). {} \
                 The record keeps the secret k, so that eclabrun can check an answer.",
                curve_text(&pr.curve),
                point_text(Some(pr.g)),
                point_text(pr.q),
                order,
                3 * bits / 2,
                pr.n / 2,
                sqrt_text(pr.n),
                tail
            ));
        } else {
            self.note(format!(
                "Find k with Q = k*G on {}. {}. The record keeps the secret k, so that eclabrun can check an answer.",
                curve_text(&pr.curve),
                order
            ));
        }
        Ok(problem_expr(&pr))
    }

    fn ec_labrun(&mut self, args: &[Node]) -> R<Expr> {
        if args.len() < 2 || args.len() > 3 {
            return Err(usage("eclabrun"));
        }
        let mv = self.eval(&args[0])?;
        let Expr::Str(m) = &mv else {
            return Err(format!(
                "eclabrun: a method is a name in quotes, one of {}; got {}",
                lab::METHODS.join(", "),
                show(&mv)
            ));
        };
        let m = m.trim().to_string();
        let pv = self.eval(&args[1])?;
        let pr = problem_of(&pv, "eclabrun")?;
        let limit = if args.len() == 3 {
            self.ec_num(&args[2], "eclabrun", 1.0, 1e9)? as u64
        } else {
            DEFAULT_LIMIT
        };
        let run = lab::run(&m, &pr, limit)?;
        let n = pr.n;
        let outcome = match run.k {
            Some(k) if run.solved => format!(
                "{} found k = {} in {} point additions (n = {}, sqrt(n) is about {}).",
                m,
                k,
                run.work,
                n,
                sqrt_text(n)
            ),
            _ => format!(
                "{} gave up: it would need more than {} point additions for n = {} (sqrt(n) is about {}).",
                m,
                limit,
                n,
                sqrt_text(n)
            ),
        };
        if self.teaching() {
            let root = (n as f64).sqrt();
            let how = match m.as_str() {
                "naive" => format!(
                    "Stepping adds G until Q appears: G, 2*G, 3*G, ... It needs k additions, n/2 = {} on average, so every extra bit of n doubles the work.",
                    n / 2
                ),
                "bsgs" => format!(
                    "Baby-step giant-step: write k = i*m + j with m = {:.0}, just above sqrt(n). A table holds the m baby steps j*G; then Q, Q - m*G, Q - 2*m*G, ... (giant steps) are looked up in it, and a hit gives i and j. At most 2*m = {:.0} additions, but the table takes m points of memory, which is what limits it in practice.",
                    root.floor() + 1.0,
                    2.0 * (root.floor() + 1.0)
                ),
                "rho" => format!(
                    "Pollard's rho: a walk over points a*G + b*Q in which the next step (add G, double, or add Q) is chosen by the x-coordinate, so it looks random but must repeat once it comes back to a point it has visited. Two walkers, one at twice the speed, meet after about sqrt(pi*n/2) = {:.0} steps of 3 additions; the two ways of writing the meeting point, a1*G + b1*Q = a2*G + b2*Q, give k = (a1 - a2)/(b2 - b1) mod n. No table is needed, which is why this is the method used on large curves.",
                    (std::f64::consts::PI * n as f64 / 2.0).sqrt()
                ),
                _ => format!(
                    "Pohlig-Hellman: n = {}. Multiplying G and Q by n/q^e moves the problem into the subgroup of order q^e, where k mod q^e is found one base-q digit at a time by baby-step giant-step on q points; the Chinese remainder theorem then combines the parts into k mod n. The cost follows the largest prime factor of n, {}, not n itself: about {} additions. For a prime n nothing is gained, which is why real curves have a prime number of points.",
                    factor_text(n),
                    lab::factor(n).last().map_or(n, |q| q.0),
                    sqrt_text(lab::factor(n).last().map_or(n, |q| q.0))
                ),
            };
            self.note(format!("{} {}", outcome, how));
        } else {
            self.note(outcome);
        }
        Ok(record(vec![
            (
                "k".into(),
                match run.k {
                    Some(k) => int(k),
                    None => Expr::int(-1),
                },
            ),
            ("work".into(), int(run.work)),
            ("method".into(), Expr::Str(m)),
            ("bits".into(), int(pr.bits as u64)),
            ("solved".into(), Expr::Bool(run.solved)),
        ]))
    }

    fn ec_scoreboard(&mut self, args: &[Node]) -> R<Expr> {
        if args.is_empty() || args.len() > 4 {
            return Err(usage("ecscoreboard"));
        }
        let mv = self.eval(&args[0])?;
        let items: Vec<Expr> = match (&mv, as_list(&mv)) {
            (_, Some(l)) => l.clone(),
            (Expr::Matrix(m), _) => m.iter().flatten().cloned().collect(),
            _ => vec![mv.clone()],
        };
        let mut methods: Vec<String> = vec![];
        for it in &items {
            match it {
                Expr::Str(s) if lab::METHODS.contains(&s.trim()) => {
                    methods.push(s.trim().to_string())
                }
                other => {
                    return Err(format!(
                        "ecscoreboard: a method is one of {} in quotes; got {}",
                        lab::METHODS.join(", "),
                        show(other)
                    ));
                }
            }
        }
        if methods.is_empty() {
            return Err(usage("ecscoreboard"));
        }
        let sizes: Vec<u32> = if args.len() >= 2 {
            let v = self.eval(&args[1])?;
            let xs: Vec<Expr> = match v {
                Expr::Matrix(m) => m.into_iter().flatten().collect(),
                o => vec![o],
            };
            xs.iter()
                .map(|x| {
                    x.num()
                        .and_then(|n| n.as_int())
                        .filter(|d| (lab::MIN_BITS as i128..=MAX_BITS as i128).contains(d))
                        .map(|d| d as u32)
                        .ok_or_else(|| {
                            format!(
                                "ecscoreboard: sizes are whole numbers of bits from {} to {}",
                                lab::MIN_BITS,
                                MAX_BITS
                            )
                        })
                })
                .collect::<R<_>>()?
        } else {
            (8..=28).step_by(4).collect()
        };
        let trials = if args.len() >= 3 {
            self.ec_num(&args[2], "ecscoreboard", 1.0, 100.0)? as u64
        } else {
            3
        };
        let limit = if args.len() >= 4 {
            self.ec_num(&args[3], "ecscoreboard", 1.0, 1e9)? as u64
        } else {
            DEFAULT_LIMIT
        };
        let names: Vec<&str> = methods.iter().map(|s| s.as_str()).collect();
        let sc = lab::scoreboard(&names, &sizes, trials, limit)?;
        let mut lines = vec![];
        for row in &sc.rows {
            let cells: Vec<String> = methods
                .iter()
                .zip(&row.work)
                .map(|(m, w)| match w {
                    Some(w) => format!("{} {}", m, w),
                    None => format!("{} gave up", m),
                })
                .collect();
            lines.push(format!("{} bits: {}", row.bits, cells.join(", ")));
        }
        let fits: Vec<String> = methods
            .iter()
            .zip(&sc.exponent)
            .filter_map(|(m, e)| e.map(|e| format!("{} n^{:.2}", m, e)))
            .collect();
        let mut text = format!(
            "Median point additions over {} prime-order challenges per size. {}.",
            trials,
            lines.join("; ")
        );
        if !fits.is_empty() {
            text += &format!(" Fitted growth of the work: {}.", fits.join(", "));
        }
        if self.teaching() {
            text += " Theory: stepping (\"naive\") costs about n/2, exponent 1, so one more bit doubles the work. The square-root methods (\"bsgs\", \"rho\") have exponent 1/2: it takes two more bits to double the work, which is why a 256-bit curve gives 128 bits of security. \"ph\" on a prime n is baby-step giant-step. No method known for a well-chosen curve does better than sqrt(n), and none of this scales: at 256 bits sqrt(n) is 2^128 additions.";
        }
        self.note(text);
        let work: Vec<Vec<Expr>> = sc
            .rows
            .iter()
            .map(|row| {
                let mut r = vec![int(row.bits as u64)];
                r.extend(row.work.iter().map(|w| match w {
                    Some(w) => work_expr(*w),
                    None => Expr::int(-1),
                }));
                r
            })
            .collect();
        let exponent: Vec<Expr> = sc
            .exponent
            .iter()
            .map(|e| match e {
                Some(e) => Expr::float((e * 100.0).round() / 100.0),
                None => Expr::int(-1),
            })
            .collect();
        Ok(record(vec![
            (
                "methods".into(),
                list(methods.into_iter().map(Expr::Str).collect()),
            ),
            ("work".into(), Expr::Matrix(work)),
            ("exponent".into(), Expr::Matrix(vec![exponent])),
        ]))
    }

    fn ec_scoreplot(&mut self, args: &[Node]) -> R<Expr> {
        if args.len() != 1 {
            return Err(usage("ecscoreplot"));
        }
        let v = self.eval(&args[0])?;
        let bad = || {
            format!(
                "ecscoreplot: expected the result of ecscoreboard, got {}",
                show(&v)
            )
        };
        let r = as_record(&v).ok_or_else(bad)?;
        let names = field(r, "methods").and_then(as_list).ok_or_else(bad)?;
        let Some(Expr::Matrix(rows)) = field(r, "work") else {
            return Err(bad());
        };
        let mut series = vec![];
        for (j, name) in names.iter().enumerate() {
            let mut points = vec![];
            for row in rows {
                let (Some(bits), Some(w)) = (
                    row.first().and_then(|b| b.num()),
                    row.get(j + 1).and_then(|w| w.num()),
                ) else {
                    return Err(bad());
                };
                if w.to_f64() > 0.0 {
                    points.push((bits.to_f64(), w.to_f64().log2()));
                }
            }
            series.push(Series {
                label: match name {
                    Expr::Str(s) => s.clone(),
                    other => show(other),
                },
                points,
                markers: true,
                ..Default::default()
            });
        }
        self.note("log2 of the median work against the size of the curve in bits. A method whose work grows like n^e lies on a line of slope e: 1 for stepping, 1/2 for the square-root methods.");
        let mut fig = Figure::new(series, "bits of p", "log2(point additions)", false);
        fig.title = "ECC lab: work of the discrete logarithm methods".into();
        Ok(Expr::Obj(Rc::new(Obj::Figure(fig))))
    }
}

#[cfg(test)]
mod tests {
    use crate::Session;

    #[test]
    fn eclab_commands() {
        let mut s = Session::tidy();
        s.run_to_string("explain = \"off\"");
        let mut last = |code: &str| s.run_to_string(code).trim().to_string();
        assert!(last("E = ec(2, 3, 97)").ends_with("{a: 2, b: 3, p: 97}"));
        assert!(last("P = ecpoint(E, 3)").ends_with("[3, 91]"));
        assert!(last("ecmul(E, 5, P)").ends_with("[]"));
        assert!(last("eccount(E)").ends_with("100"));
        assert!(last("ecorder(E, P)").ends_with('5'));
        let out = last("c = ecproblem(16, 1); r = eclabrun(\"rho\", c); r.solved && r.k == c.k");
        assert!(out.ends_with("true"), "{}", out);
        let out = last("ecscoreplot(ecscoreboard([\"bsgs\" \"rho\"], [8 12], 2))");
        assert!(!out.contains("rror:"), "{}", out);
        let out = last("ecplot(E)");
        assert!(!out.contains("rror:"), "{}", out);
    }
}
