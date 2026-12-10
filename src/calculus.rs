//! Calculus for a first course: step-by-step notes for d, integrate and limit
//! (explain = "teach"), series convergence tests, Riemann sums and their
//! pictures, and inequalities.

use crate::build::*;
use crate::calc;
use crate::cas::{self, Point, Side};
use crate::expr::{Const, Expr, Func};
use crate::numeric;
use crate::print::show;
use std::rc::Rc;

type R<T> = Result<T, String>;

fn code(e: &Expr) -> String {
    format!("`{}`", show(e))
}

/// e as a factor: sums get parentheses
fn par(e: &Expr) -> String {
    match e {
        Expr::Add(_) => format!("({})", show(e)),
        _ => show(e),
    }
}

fn d_of(e: &Expr, x: &str) -> Expr {
    calc::simplify(&calc::deriv(e, x))
}

fn dd(e: &Expr, x: &str) -> String {
    format!("`d({}, {})`", show(e), x)
}

fn is_num(e: &Expr, v: i128) -> bool {
    e.num()
        .is_some_and(|n| n.is_exact() && n.as_int() == Some(v) && n.is_integer())
}

fn is_e(e: &Expr) -> bool {
    matches!(e, Expr::Const(Const::E))
}

/// The derivative rule for f(u), written for u
fn table_rule(f: Func) -> &'static str {
    match f {
        Func::Sin => "sin(u) becomes cos(u)",
        Func::Cos => "cos(u) becomes -sin(u)",
        Func::Tan => "tan(u) becomes 1/cos(u)^2",
        Func::Asin => "asin(u) becomes 1/sqrt(1 - u^2)",
        Func::Acos => "acos(u) becomes -1/sqrt(1 - u^2)",
        Func::Atan => "atan(u) becomes 1/(1 + u^2)",
        Func::Log => "log(u) becomes 1/u",
        Func::Abs => "abs(u) becomes u/abs(u)",
        Func::Sinh => "sinh(u) becomes cosh(u)",
        Func::Cosh => "cosh(u) becomes sinh(u)",
        Func::Tanh => "tanh(u) becomes 1/cosh(u)^2",
        Func::Asinh => "asinh(u) becomes 1/sqrt(u^2 + 1)",
        Func::Acosh => "acosh(u) becomes 1/sqrt(u^2 - 1)",
        Func::Atanh => "atanh(u) becomes 1/(1 - u^2)",
    }
}

/// Split a product into (constant factors, factors with x)
fn split_const(f: &[Expr], x: &str) -> (Vec<Expr>, Vec<Expr>) {
    f.iter().cloned().partition(|g| !g.contains_sym(x))
}

/// The numerator and denominator factors of a product (negative numeric powers
/// go to the denominator)
fn quotient_parts(f: &[Expr]) -> (Vec<Expr>, Vec<Expr>) {
    let mut n = vec![];
    let mut d = vec![];
    for g in f {
        match g {
            Expr::Pow(b, p) if p.num().is_some_and(|k| k.is_negative()) => {
                d.push(pow((**b).clone(), neg((**p).clone())));
            }
            _ => n.push(g.clone()),
        }
    }
    (n, d)
}

struct Steps {
    lines: Vec<String>,
    seen: Vec<Expr>,
}

impl Steps {
    fn push(&mut self, s: String) {
        if self.lines.len() < 16 {
            self.lines.push(s);
        }
    }
}

fn walk(e: &Expr, x: &str, st: &mut Steps) {
    if !e.contains_sym(x)
        || matches!(e, Expr::Sym(_))
        || st.seen.contains(e)
        || st.lines.len() >= 16
    {
        return;
    }
    st.seen.push(e.clone());
    let de = d_of(e, x);
    match e {
        Expr::Add(terms) if terms.iter().filter(|t| t.contains_sym(x)).count() == 1 => {
            let t = terms.iter().find(|t| t.contains_sym(x)).unwrap();
            if !matches!(t, Expr::Sym(_)) {
                walk(t, x, st);
            }
        }
        Expr::Add(terms) => {
            let parts: Vec<String> = terms
                .iter()
                .filter(|t| t.contains_sym(x))
                .map(|t| dd(t, x))
                .collect();
            st.push(format!(
                "**Sum rule.** {} is a sum, so differentiate term by term: {} = {}{}.",
                code(e),
                dd(e, x),
                parts.join(" + "),
                if terms.iter().any(|t| !t.contains_sym(x)) {
                    " (a constant term has derivative 0)"
                } else {
                    ""
                }
            ));
            for t in terms {
                walk(t, x, st);
            }
        }
        Expr::Mul(f) => {
            let (c, r) = split_const(f, x);
            if !c.is_empty() {
                let c = mul(c);
                let r = mul(r);
                st.push(format!(
                    "**Constant factor.** {} is the constant {} times {}; the constant stays in front: {} = {}·{} = {}.",
                    code(e),
                    code(&c),
                    code(&r),
                    dd(e, x),
                    show(&c),
                    dd(&r, x),
                    code(&de)
                ));
                walk(&r, x, st);
                return;
            }
            let (n, d) = quotient_parts(f);
            if !n.is_empty() && !d.is_empty() {
                let (u, v) = (mul(n), mul(d));
                let (du, dv) = (d_of(&u, x), d_of(&v, x));
                st.push(format!(
                    "**Quotient rule.** {} is u/v with u = {} and v = {}. The rule is (u/v)' = (u'·v − u·v')/v^2. Here u' = {} and v' = {}, so the derivative is ({}·{} − {}·{})/({})^2, which simplifies to {}.",
                    code(e), code(&u), code(&v), code(&du), code(&dv),
                    par(&du), par(&v), par(&u), par(&dv), show(&v), code(&de)
                ));
                walk(&u, x, st);
                walk(&v, x, st);
                return;
            }
            let u = r[0].clone();
            let v = mul(r[1..].to_vec());
            let (du, dv) = (d_of(&u, x), d_of(&v, x));
            st.push(format!(
                "**Product rule.** {} is u·v with u = {} and v = {}. The rule is (u·v)' = u'·v + u·v'. Here u' = {} and v' = {}, so the derivative is {}·{} + {}·{}, which simplifies to {}.",
                code(e), code(&u), code(&v), code(&du), code(&dv),
                par(&du), par(&v), par(&u), par(&dv), code(&de)
            ));
            walk(&u, x, st);
            walk(&v, x, st);
        }
        Expr::Pow(b, p) if !p.contains_sym(x) => {
            let n1 = calc::simplify(&sub((**p).clone(), Expr::one()));
            if matches!(&**b, Expr::Sym(s) if s == x) {
                let extra = if p.num().is_some_and(|k| k.is_negative()) {
                    format!(" (a negative power: 1/{x}^k is {x}^(−k))")
                } else if p.num().is_some_and(|k| !k.is_integer()) {
                    format!(" (a root is a fractional power: sqrt({x}) = {x}^(1/2))")
                } else {
                    String::new()
                };
                st.push(format!(
                    "**Power rule.** d({x}^n, {x}) = n·{x}^(n−1){extra}. With n = {}: {} = {}.",
                    show(p),
                    dd(e, x),
                    code(&de)
                ));
            } else {
                let db = d_of(b, x);
                st.push(format!(
                    "**Chain rule with the power rule.** {} is u^n with the inner function u = {} and n = {}. Differentiate the outside as if u were the variable, then multiply by u': {} = n·u^(n−1)·u' = {}·({})^({})·{}, which simplifies to {}.",
                    code(e), code(b), show(p), dd(e, x), show(p), show(b), show(&n1), par(&db), code(&de)
                ));
                walk(b, x, st);
            }
        }
        Expr::Pow(b, p) if !b.contains_sym(x) => {
            let dp = d_of(p, x);
            let base = if is_e(b) { "e".to_string() } else { show(b) };
            let rule = if is_e(b) {
                "e^u is its own derivative".to_string()
            } else {
                format!("a^u becomes a^u·log(a) (here a = {})", base)
            };
            if matches!(&**p, Expr::Sym(s) if s == x) {
                st.push(format!(
                    "**Exponential.** {}: {} = {}.",
                    rule,
                    dd(e, x),
                    code(&de)
                ));
            } else {
                st.push(format!(
                    "**Chain rule with an exponential.** {} is {}^u with u = {}; {}, times u' = {}: {} = {}.",
                    code(e), base, code(p), rule, code(&dp), dd(e, x), code(&de)
                ));
                walk(p, x, st);
            }
        }
        Expr::Pow(b, p) => {
            st.push(format!(
                "**Variable base and exponent.** In {} both the base and the exponent change with {x}, so neither the power rule nor the exponential rule applies. Write it as e^({}·log({})) and use the chain rule: the derivative is {}·(d({}, {x})·log({}) + {}·d({}, {x})/{}), which simplifies to {}.",
                code(e), show(p), show(b), show(e), show(p), show(b), show(p), show(b), show(b), code(&de)
            ));
            walk(b, x, st);
            walk(p, x, st);
        }
        Expr::Func(f, a) => {
            if matches!(&**a, Expr::Sym(s) if s == x) {
                st.push(format!(
                    "**Table derivative.** {} (with u = {x}): {} = {}.",
                    table_rule(*f),
                    dd(e, x),
                    code(&de)
                ));
            } else {
                let da = d_of(a, x);
                let outer = calc::simplify(&calc::subst(
                    &calc::deriv(&func(*f, Expr::sym("u__")), "u__"),
                    "u__",
                    a,
                ));
                st.push(format!(
                    "**Chain rule.** {} is an outer function of an inner one, u = {}. The outer rule: {}; then multiply by u' = {}: {} = {}·{}, which simplifies to {}.",
                    code(e), code(a), table_rule(*f), code(&da), dd(e, x), par(&outer), par(&da), code(&de)
                ));
                walk(a, x, st);
            }
        }
        Expr::Apply(name, args) if args.len() == 1 => {
            st.push(format!(
                "**Chain rule for an unknown function.** {} = {}'({})·d({}, {x}) = {}.",
                dd(e, x),
                name,
                show(&args[0]),
                show(&args[0]),
                code(&de)
            ));
            walk(&args[0], x, st);
        }
        _ => {}
    }
}

/// explain = "teach" for d(f, x): the rules, outside in, with this f
pub fn diff_teach(e: &Expr, x: &str, result: &Expr) -> String {
    let mut st = Steps {
        lines: vec![],
        seen: vec![],
    };
    walk(e, x, &mut st);
    let mut md = vec![format!(
        "**The derivative of {} with respect to {x}, rule by rule.** Work from the outside in: name the last operation you would do to compute the value (a sum, a product, a quotient, a power, a function of something), use its rule, then differentiate the pieces it leaves. Other letters count as constants.",
        code(e)
    )];
    if st.lines.is_empty() {
        md.push(format!(
            "{} does not change with {x}, so its derivative is 0.",
            code(e)
        ));
    }
    for (k, l) in st.lines.iter().enumerate() {
        md.push(format!("{}. {}", k + 1, l));
    }
    md.push(format!("**Result.** {} = {}.", dd(e, x), code(result)));
    md.join("\n\n")
}

// ---------- integrals ----------

fn poly_degree(e: &Expr, x: &str) -> Option<usize> {
    cas::poly_coeffs(e, x).map(|c| c.len().saturating_sub(1))
}

fn is_x(e: &Expr, x: &str) -> bool {
    matches!(e, Expr::Sym(s) if s == x)
}

/// One term's method, in words; None when no standard method fits
fn method(t: &Expr, x: &str) -> Option<String> {
    let big = cas::antiderivative(t, x)?;
    let r = code(&big);
    if !t.contains_sym(x) {
        return Some(format!(
            "{} is a constant: its integral is {} times {x}, {}.",
            code(t),
            show(t),
            r
        ));
    }
    if let Some((u, g, gg)) = cas::find_substitution(t, x) {
        return Some(format!(
            "substitution. Let u = {}; then du = {} d{x}, and the integrand is exactly {} du. Integrate in u: ∫{} du = {}. Put u = {} back: {}.",
            code(&u),
            show(&d_of(&u, x)),
            par(&g),
            par(&g),
            show(&gg),
            show(&u),
            r
        ));
    }
    if is_x(t, x) {
        return Some(format!("power rule with n = 1: ∫{x} d{x} = {x}^2/2."));
    }
    if let Expr::Mul(f) = t {
        let (c, rest) = split_const(f, x);
        if !c.is_empty() && !rest.is_empty() {
            let c = mul(c);
            let rest = mul(rest);
            let inner = method(&rest, x).unwrap_or_else(|| {
                format!(
                    "∫{} d{x} = {}.",
                    show(&rest),
                    code(&cas::antiderivative(&rest, x).unwrap_or(rest.clone()))
                )
            });
            return Some(format!(
                "the constant {} comes out front, and {}",
                code(&c),
                inner
            ));
        }
    }
    match t {
        Expr::Pow(b, p) if is_x(b, x) && !p.contains_sym(x) => {
            if is_num(p, -1) {
                return Some(format!(
                    "∫1/{x} d{x} = log|{x}| (Galileo writes log({x})); this is the one power the power rule can't do."
                ));
            }
            return Some(format!(
                "power rule: ∫{x}^n d{x} = {x}^(n+1)/(n+1) with n = {}, giving {}.",
                show(p),
                r
            ));
        }
        Expr::Pow(b, p) if !p.contains_sym(x) && cas::is_linear(b, x) => {
            return Some(format!(
                "the base {} is linear in {x}: integrate u^n by the power rule with u = {}, and divide by the slope d({}, {x}) = {}, giving {}.",
                code(b),
                show(b),
                show(b),
                show(&d_of(b, x)),
                r
            ));
        }
        Expr::Pow(b, p) if is_e(b) && is_x(p, x) => {
            return Some(format!("e^{x} is its own antiderivative: {}.", r));
        }
        Expr::Pow(b, p) if !b.contains_sym(x) && cas::is_linear(p, x) => {
            return Some(format!(
                "an exponential of a linear function: ∫e^(k·{x}) d{x} = e^(k·{x})/k (and a^u = e^(u·log(a))), giving {}.",
                r
            ));
        }
        Expr::Func(f, a) if is_x(a, x) || cas::is_linear(a, x) => {
            let table = match f {
                Func::Sin => "∫sin(u) du = −cos(u)",
                Func::Cos => "∫cos(u) du = sin(u)",
                Func::Tan => "∫tan(u) du = −log|cos(u)|",
                Func::Log => "∫log(u) du = u·log(u) − u (by parts)",
                Func::Sinh => "∫sinh(u) du = cosh(u)",
                Func::Cosh => "∫cosh(u) du = sinh(u)",
                Func::Atan => "∫atan(u) du = u·atan(u) − log(1 + u^2)/2 (by parts)",
                _ => "a standard form from the table",
            };
            let lin = if is_x(a, x) {
                String::new()
            } else {
                format!(
                    " with u = {}, divided by its slope {}",
                    show(a),
                    show(&d_of(a, x))
                )
            };
            return Some(format!("table integral: {}{}, giving {}.", table, lin, r));
        }
        _ => {}
    }
    // integration by parts: a polynomial times e^, sin, cos; or log/atan times a polynomial
    if let Expr::Mul(f) = t {
        if f.len() == 2 {
            let powlike = |g: &Expr| {
                poly_degree(g, x).is_some()
                    || matches!(g, Expr::Pow(b, c) if is_x(b, x) && c.num().is_some_and(|k| !k.is_minus_one()))
            };
            let (p, q) = if powlike(&f[0]) {
                (&f[0], &f[1])
            } else {
                (&f[1], &f[0])
            };
            let deg = poly_degree(p, x).unwrap_or(1);
            if powlike(p) && (deg >= 1 || poly_degree(p, x).is_none()) {
                let q_easy = poly_degree(p, x).is_some()
                    && matches!(q, Expr::Func(Func::Sin | Func::Cos | Func::Sinh | Func::Cosh, a) if cas::is_linear(a, x))
                    || matches!(q, Expr::Pow(b, e) if !b.contains_sym(x) && cas::is_linear(e, x));
                let q_log = matches!(q, Expr::Func(Func::Log | Func::Atan | Func::Asin | Func::Acos, a) if cas::is_linear(a, x));
                if q_easy || q_log {
                    let (u, dv) = if q_easy {
                        (p.clone(), q.clone())
                    } else {
                        (q.clone(), p.clone())
                    };
                    let v = cas::antiderivative(&dv, x)?;
                    let du = d_of(&u, x);
                    let rest = calc::simplify(&mul2(v.clone(), du.clone()));
                    return Some(format!(
                        "integration by parts, ∫u dv = u·v − ∫v du. Choose u = {} (it gets simpler when differentiated) and dv = {} d{x}. Then du = {} d{x} and v = {}, so the integral is ({})·({}) − ∫{} d{x}{}. The result is {}.",
                        code(&u),
                        show(&dv),
                        show(&du),
                        code(&v),
                        show(&u),
                        show(&v),
                        show(&rest),
                        if q_easy && deg > 1 {
                            format!(
                                "; the polynomial has degree {}, so use parts {} times, lowering the degree each time",
                                deg, deg
                            )
                        } else {
                            String::new()
                        },
                        r
                    ));
                }
            }
        }
    }
    let (n, d) = calc::num_den(t);
    if let Some(Expr::Apply(_, a)) = find_rootsum(&big) {
        let deg = poly_degree(&a[0], &show(&a[1])).unwrap_or(0);
        return Some(format!(
            "partial fractions over the roots. If the denominator has roots a_1, ..., a_n (each once), then {t} = sum of c_j/({x} − a_j), and each piece integrates to c_j·log({x} − a_j). The coefficient c_j is the residue at a_j: the numerator divided by the derivative of the denominator, both taken at a_j. Here the roots are those of {p}, a polynomial of degree {deg} with no formula for its roots in square, cube or higher roots, so they cannot be written out. The sum over them can still be written exactly: rootsum(p, {v}, f) means f added up over the {deg} roots {v} of p. The residue at a root {v} is a polynomial in {v}, found by dividing numerator by derivative modulo p; it is the factor in front of log({x} − {v}). The result is {r}. It differentiates term by term, and eval(...) gives its value once {x} is a number.",
            t = show(t),
            x = x,
            p = code(&a[0]),
            v = show(&a[1]),
            deg = deg,
            r = r
        ));
    }
    if d.contains_sym(x) && poly_degree(&n, x).is_some() && poly_degree(&d, x).is_some() {
        let pf = crate::laplace::partfrac_expr(t, x).ok();
        return Some(match pf {
            Some(pf) if pf != *t => format!(
                "partial fractions. Split the rational function into simple pieces: {} = {}. Each piece is a power of a linear factor (giving a log or a power) or has an irreducible quadratic below (giving a log and an atan). Adding the pieces gives {}.",
                show(t),
                code(&pf),
                r
            ),
            _ => format!(
                "a rational function: complete the square in the denominator or split it into partial fractions; the pieces give logs and arctangents, here {}.",
                r
            ),
        });
    }
    let reduced = crate::extra_cmd::trig_reduce(t);
    if reduced != *t {
        return Some(format!(
            "rewrite the products and powers of sines and cosines as a sum with identities such as sin(a)^2 = (1 − cos(2a))/2: {} = {}. Then integrate term by term, giving {}.",
            show(t),
            code(&calc::simplify(&reduced)),
            r
        ));
    }
    // a power of a logarithm (times a power of x): parts, once per power
    let logpow = |g: &Expr| matches!(g, Expr::Pow(b, n) if matches!(&**b, Expr::Func(Func::Log | Func::Atan | Func::Asin, _)) && n.num().is_some_and(|k| k.is_integer() && !k.is_negative()));
    let has_logpow = logpow(t) || matches!(t, Expr::Mul(f) if f.iter().any(|g| logpow(g)));
    if has_logpow {
        return Some(format!(
            "integration by parts with u = the power of the logarithm and dv = the rest: du lowers the power by one, so parts is used once per power until no logarithm is left. The result is {}.",
            r
        ));
    }
    if let Some(m) = crate::intsub::explain(t, x) {
        return Some(format!("{} The result is {}.", m, r));
    }
    None
}

/// explain = "teach" for integrate(f, x) and integrate(f, x, a, b)
pub fn integrate_teach(
    f: &Expr,
    x: &str,
    big: &Expr,
    limits: Option<(&Expr, &Expr, &Expr)>,
) -> String {
    let mut md = vec![format!(
        "**Finding an antiderivative of {} with respect to {x}.** An antiderivative F is a function whose derivative is the integrand. Look at the shape of the integrand to pick a method: a sum (term by term), a power or a standard function (the table), a function of an inner function next to its derivative (substitution), a product of a polynomial with something easy to integrate (by parts), a quotient of polynomials (partial fractions).",
        code(f)
    )];
    match f {
        Expr::Add(terms) if terms.len() > 1 => {
            md.push(format!("**Term by term.** The integral of a sum is the sum of the integrals, so take the {} terms one at a time:", terms.len()));
            for (k, t) in terms.iter().take(10).enumerate() {
                md.push(match method(t, x) {
                    Some(m) => format!("{}. {}: {}", k + 1, code(t), m),
                    None => format!("{}. {}", k + 1, code(t)),
                });
            }
        }
        _ => {
            if let Some(m) = method(f, x) {
                let mut c = m.chars();
                let m = match c.next() {
                    Some(h) => h.to_uppercase().collect::<String>() + c.as_str(),
                    None => m,
                };
                md.push(format!("**Method.** {}", m));
            }
        }
    }
    md.push(format!(
        "**Check by differentiating.** d({}, {x}) simplifies back to {}, so F = {} is right. Any antiderivative is F + C for a constant C; integrate leaves out the C.",
        show(big), code(f), code(big)
    ));
    if let Some((a, b, v)) = limits {
        let fa = calc::simplify(&calc::subst(big, x, a));
        let fb = calc::simplify(&calc::subst(big, x, b));
        md.push(format!(
            "**The definite integral.** By the fundamental theorem of calculus, the integral from {} to {} is F({}) − F({}) = {} − ({}) = {}.",
            show(a), show(b), show(b), show(a), show(&fb), show(&fa), code(v)
        ));
    }
    md.join("\n\n")
}

// ---------- limits ----------

fn finite_number(e: &Expr) -> bool {
    e.symbols().is_empty() && numeric::value(e).is_finite()
}

fn inf_sign(e: &Expr) -> i32 {
    if *e == cas::infinity(1) {
        1
    } else if *e == cas::infinity(-1) {
        -1
    } else {
        0
    }
}

/// explain = "teach" for limit(f, x, a)
pub fn limit_teach(f: &Expr, x: &str, a: &Expr, p: &Point, result: &Expr) -> String {
    let at = match p {
        Point::PosInf => "inf".to_string(),
        Point::NegInf => "-inf".to_string(),
        Point::At(a, Side::Both) => show(a),
        Point::At(a, Side::Left) => format!("{} from the left", show(a)),
        Point::At(a, Side::Right) => format!("{} from the right", show(a)),
    };
    let mut md = vec![format!(
        "**The limit of {} as {x} goes to {}.**",
        code(f),
        at
    )];
    let lim = |e: &Expr| cas::limit(e, x, p).ok();
    if let Point::At(..) = p {
        let direct = calc::simplify(&calc::subst(f, x, a));
        if finite_number(&direct)
            || (direct.symbols().iter().all(|s| s != x)
                && !direct.symbols().is_empty()
                && numeric::free(&direct, &[]).iter().all(|s| s != "inf"))
        {
            if direct == *result {
                md.push(format!(
                    "**Plug in.** Nothing goes wrong at {x} = {} (no division by 0, no root of a negative number), so the function is continuous there and the limit is its value: {} at {x} = {} is {}.",
                    show(a), code(f), show(a), code(&direct)
                ));
                return md.join("\n\n");
            }
        }
    }
    let (n, d) = calc::num_den(f);
    let (ln, ld) = (lim(&n), lim(&d));
    let zero = |e: &Option<Expr>| e.as_ref().is_some_and(|v| v.is_zero());
    let inf = |e: &Option<Expr>| e.as_ref().is_some_and(|v| inf_sign(v) != 0);
    if d.contains_sym(x) && ((zero(&ln) && zero(&ld)) || (inf(&ln) && inf(&ld))) {
        let form = if zero(&ln) { "0/0" } else { "∞/∞" };
        md.push(format!(
            "**An indeterminate form.** The numerator {} and the denominator {} both go to {}, so {} says nothing yet: the answer depends on how fast each goes.",
            code(&n), code(&d), if zero(&ln) { "0" } else { "±∞" }, form
        ));
        let polys = poly_degree(&n, x).is_some() && poly_degree(&d, x).is_some();
        if polys && matches!(p, Point::PosInf | Point::NegInf) {
            let (dn, ddg) = (poly_degree(&n, x).unwrap(), poly_degree(&d, x).unwrap());
            md.push(format!(
                "**Compare the highest powers.** For large {x} a polynomial behaves like its leading term. The numerator has degree {dn} and the denominator degree {ddg}: {}.",
                if dn < ddg { "the denominator wins and the quotient goes to 0".to_string() }
                else if dn == ddg { "equal degrees, so the limit is the ratio of the leading coefficients".to_string() }
                else { "the numerator wins and the quotient grows without bound".to_string() }
            ));
        } else if polys && zero(&ln) {
            let fac = |e: &Expr| {
                crate::factor_cmd::factor_poly(e)
                    .or_else(|| cas::factor_poly(e))
                    .unwrap_or_else(|| calc::factor(e))
            };
            let (g, h) = (fac(&n), fac(&d));
            let left = calc::simplify(&calc::together(f));
            md.push(format!(
                "**Factor and cancel.** Both polynomials are 0 at {x} = {}, so both have the factor ({x} − {}): {} = {} and {} = {}. Cancel the common factor (allowed, since {x} ≠ {} on the way to the limit). What is left is {}; plug in {x} = {}.",
                show(a), show(a), show(&n), code(&g), show(&d), code(&h), show(a), code(&left), show(a)
            ));
        } else {
            let (dn, ddn) = (d_of(&n, x), d_of(&d, x));
            let q = calc::simplify(&div(dn.clone(), ddn.clone()));
            md.push(format!(
                "**L'Hôpital's rule.** For {} the limit of n/d equals the limit of n'/d', the quotient of the derivatives: n' = {} and d' = {}, so look at {} instead{}.",
                form, code(&dn), code(&ddn), code(&q),
                match lim(&q) { Some(v) if v == *result => format!(", whose limit is {}", show(&v)), _ => ", and repeat while the form stays indeterminate".to_string() }
            ));
        }
    } else if d.contains_sym(x)
        && zero(&ld)
        && ln
            .as_ref()
            .is_some_and(|v| !v.is_zero() && finite_number(v))
    {
        md.push(format!(
            "**Division by something tiny.** The denominator {} goes to 0 while the numerator goes to {}, so the quotient grows without bound. Its sign depends on the side you come from: check the sign of the denominator just left and just right of {x} = {}.",
            code(&d), show(ln.as_ref().unwrap()), show(a)
        ));
    } else if matches!(p, Point::PosInf | Point::NegInf) {
        md.push(format!(
            "**For large {x}.** Keep the part of {} that grows fastest (exponentials beat powers, powers beat logarithms) and see what it does.",
            code(f)
        ));
    }
    md.push(format!("**Result.** The limit is {}.", code(result)));
    md.join("\n\n")
}

// ---------- series convergence ----------

/// Splits a = (-1)^n · b; Some(b) when a alternates
fn alternating(a: &Expr, n: &str) -> Option<Expr> {
    let is_alt = |g: &Expr| matches!(g, Expr::Pow(b, p) if is_num(b, -1) && p.contains_sym(n));
    match a {
        g if is_alt(g) => Some(Expr::one()),
        Expr::Mul(f) if f.iter().any(is_alt) => {
            let rest: Vec<Expr> = f.iter().filter(|g| !is_alt(g)).cloned().collect();
            Some(mul(rest))
        }
        _ => None,
    }
}

/// An exponent as it reads after ^
fn pw(e: &Expr) -> String {
    match e {
        Expr::Num(q) if q.is_integer() => show(e),
        Expr::Sym(_) => show(e),
        _ => format!("({})", show(e)),
    }
}

/// A float to 6 significant digits
fn short(v: f64) -> String {
    if v == 0.0 || !v.is_finite() {
        return crate::num::fmt_float(v);
    }
    let d = 5 - v.abs().log10().floor() as i32;
    let r = if d >= 0 {
        let m = 10f64.powi(d);
        (v * m).round() / m
    } else {
        v
    };
    crate::num::fmt_float(r)
}

fn num_value(e: &Expr) -> Option<f64> {
    if inf_sign(e) != 0 {
        return Some(inf_sign(e) as f64 * f64::INFINITY);
    }
    let v = numeric::value(e);
    (e.symbols().is_empty() && !v.is_nan()).then_some(v)
}

fn lim_inf_expr(e: &Expr, n: &str) -> Option<(Expr, f64)> {
    let v = cas::limit(e, n, &Point::PosInf).ok()?;
    let f = num_value(&v)?;
    Some((v, f))
}

/// The test that decides whether the sum of b (positive terms) converges
fn positive_test(b: &Expr, n: &str) -> Option<(bool, String)> {
    // ratio test
    let next = calc::simplify(&calc::subst(b, n, &add2(Expr::sym(n), Expr::one())));
    let ratio = calc::simplify(&div(next, b.clone()));
    if let Some((re, r)) = lim_inf_expr(&ratio, n).map(|(e, v)| (e, v.abs())) {
        if (r - 1.0).abs() > 1e-12 {
            return Some((
                r < 1.0,
                format!(
                    "**Ratio test.** The ratio of consecutive terms, a({n}+1)/a({n}), {} {}. {} 1, so the terms shrink {} and the series {}.",
                    if ratio.contains_sym(n) {
                        format!("is {} and goes to", code(&ratio))
                    } else {
                        "is always".to_string()
                    },
                    if r.is_finite() {
                        show(&re)
                    } else {
                        "∞".to_string()
                    },
                    if r < 1.0 {
                        "That is below"
                    } else {
                        "That is above"
                    },
                    if r < 1.0 {
                        "at least as fast as a geometric series"
                    } else {
                        "too slowly (they even grow)"
                    },
                    if r < 1.0 { "converges" } else { "diverges" }
                ),
            ));
        }
    }
    // comparison with 1/n^p
    for k in 1..=24 {
        let p = k as f64 / 2.0;
        let pe = if k % 2 == 0 {
            Expr::int(k / 2)
        } else {
            rat(k, 2)
        };
        let scaled = calc::simplify(&mul2(pow(Expr::sym(n), pe.clone()), b.clone()));
        if let Some((ce, c)) = lim_inf_expr(&scaled, n) {
            if c.is_finite() && c > 0.0 {
                let np = if k == 2 {
                    n.to_string()
                } else {
                    format!("{n}^{}", pw(&pe))
                };
                let verdict = if p > 1.0 { "converges" } else { "diverges" };
                let pseries =
                    calc::simplify(&sub(b.clone(), pow(Expr::sym(n), neg(pe.clone())))).is_zero();
                return Some((
                    p > 1.0,
                    if pseries {
                        format!(
                            "**p-series.** The terms are 1/{np}. The series of 1/{n}^p converges exactly when p > 1 (compare it with the integral of 1/x^p), and here p = {}, so it {}.",
                            show(&pe),
                            verdict
                        )
                    } else {
                        format!(
                            "**Comparison with 1/{n}^p.** For large {n} the terms behave like c/{np}: {np}·a goes to {} (not 0 and not ∞). The series of 1/{n}^p converges exactly when p > 1, and here p = {}, so this series {} too (limit comparison test).",
                            show(&ce),
                            show(&pe),
                            verdict
                        )
                    },
                ));
            }
        }
    }
    // direct comparison: eventually below 1/n^q with q > 1, or above 1/n
    for k in 3..=24 {
        let qe = if k % 2 == 0 {
            Expr::int(k / 2)
        } else {
            rat(k, 2)
        };
        let scaled = calc::simplify(&mul2(pow(Expr::sym(n), qe.clone()), b.clone()));
        if lim_inf_expr(&scaled, n).is_some_and(|(_, v)| v == 0.0) {
            return Some((
                true,
                format!(
                    "**Comparison test.** {n}^{}·a goes to 0, so for large {n} the terms are smaller than 1/{n}^{}. That series converges (p = {} > 1), so this one does too.",
                    pw(&qe),
                    pw(&qe),
                    show(&qe)
                ),
            ));
        }
    }
    let scaled = calc::simplify(&mul2(Expr::sym(n), b.clone()));
    if lim_inf_expr(&scaled, n).is_some_and(|(_, v)| v == f64::INFINITY) {
        return Some((
            false,
            format!(
                "**Comparison test.** {n}·a grows without bound, so for large {n} the terms are bigger than 1/{n}. The harmonic series of 1/{n} diverges, so this one does too."
            ),
        ));
    }
    // the power of n the terms decay like, read off numerically
    let c = numeric::compile(b, &[n]);
    let at = |t: f64| numeric::run(&c, &[t]);
    let est = -(at(2e6) / at(1e6)).log2();
    if est.is_finite() {
        let k = (est * 2.0).round();
        if (est * 2.0 - k).abs() < 1e-3 && k >= 0.0 {
            let p = k / 2.0;
            let ks = [1e4f64, 1e5, 1e6].map(|t| t.powf(p) * at(t));
            if ks.iter().all(|v| *v > 0.0 && v.is_finite())
                && ((ks[2] - ks[1]) / ks[2]).abs() < 1e-3
            {
                let pe = if k as i128 % 2 == 0 {
                    Expr::int(k as i128 / 2)
                } else {
                    rat(k as i128, 2)
                };
                let np = if k == 2.0 {
                    n.to_string()
                } else {
                    format!("{n}^{}", pw(&pe))
                };
                return Some((
                    p > 1.0,
                    format!(
                        "**Comparison with 1/{n}^p.** For large {n} the terms behave like c/{np}: {np}·a settles near {} (checked numerically up to {n} = 10^6). The series of 1/{n}^p converges exactly when p > 1, and here p = {}, so this series {} too (limit comparison test).",
                        short(ks[2]),
                        show(&pe),
                        if p > 1.0 { "converges" } else { "diverges" }
                    ),
                ));
            }
        }
    }
    // integral test
    let big = cas::antiderivative(b, n)?;
    let end = cas::limit(&big, n, &Point::PosInf).ok()?;
    let v = num_value(&end)?;
    Some((
        v.is_finite(),
        format!(
            "**Integral test.** The terms are positive and decreasing, so the series and the integral of {} out to ∞ converge or diverge together. An antiderivative is {}, and it goes to {} as {n} → ∞, so the series {}.",
            code(b),
            code(&big),
            show(&end),
            if v.is_finite() {
                "converges"
            } else {
                "diverges"
            }
        ),
    ))
}

/// Whether the sum of a over n = 1, 2, 3, ... converges, with the reason
pub fn converges(a: &Expr, n: &str) -> R<(bool, String)> {
    let a = calc::simplify(a);
    if !a.contains_sym(n) {
        return Ok((
            a.is_zero(),
            format!(
                "**Constant terms.** Every term is {}, so the partial sums {}.",
                code(&a),
                if a.is_zero() {
                    "stay 0"
                } else {
                    "grow without bound"
                }
            ),
        ));
    }
    let alt = alternating(&a, n);
    let b = alt.clone().unwrap_or_else(|| a.clone());
    // divergence test
    if let Some((le, l)) = lim_inf_expr(&b, n) {
        if l.abs() > 1e-12 {
            return Ok((
                false,
                format!(
                    "**Divergence test.** The terms {} do not go to 0 (their size tends to {}), so the partial sums can't settle down: the series diverges.",
                    code(&a),
                    if l.is_finite() {
                        show(&le)
                    } else {
                        "∞".to_string()
                    }
                ),
            ));
        }
    }
    // sign check: are the terms of b positive for large n?
    let c = numeric::compile(&b, &[n]);
    // values at a few large n (ignoring ones too big for floats)
    let vals: Vec<f64> = [20.0, 50.0, 100.0, 200.0, 1000.0, 5000.0]
        .iter()
        .map(|&k| numeric::run(&c, &[k]))
        .filter(|v| v.is_finite() && *v != 0.0)
        .collect();
    let enough = vals.len() >= 2;
    let positive = enough && vals.iter().all(|v| *v > 0.0);
    let decreasing = enough && vals.windows(2).all(|w| w[1] <= w[0]);
    let test = if positive {
        positive_test(&b, n)
    } else if enough && vals.iter().all(|v| *v < 0.0) {
        positive_test(&calc::simplify(&neg(b.clone())), n)
    } else {
        None
    };
    match (alt, test) {
        (None, Some(t)) => Ok(t),
        (Some(_), Some((true, why))) => Ok((
            true,
            format!(
                "**Absolute convergence.** The signs alternate, but the series of the sizes {} already converges, so the series converges absolutely, whatever the signs.\n\n{}",
                code(&b),
                why
            ),
        )),
        (Some(_), Some((false, why))) if positive && decreasing => Ok((
            true,
            format!(
                "**Alternating series test.** The signs alternate and the sizes {} decrease to 0, so the partial sums swing back and forth by ever smaller steps and settle: the series converges (Leibniz). It converges only conditionally, since the series of the sizes alone diverges.\n\n{}",
                code(&b),
                why
            ),
        )),
        _ => Err(format!(
            "converges: none of the tests (divergence, ratio, comparison with 1/{n}^p, integral, alternating) decides the sum of {}",
            show(&a)
        )),
    }
}

// ---------- Riemann sums ----------

pub const RULES: [&str; 5] = ["left", "right", "mid", "trap", "simpson"];

/// The sample points and weights of a rule (in units of h)
fn nodes(rule: &str, a: f64, h: f64, n: usize) -> Vec<(f64, f64)> {
    match rule {
        "left" => (0..n).map(|k| (a + k as f64 * h, 1.0)).collect(),
        "right" => (1..=n).map(|k| (a + k as f64 * h, 1.0)).collect(),
        "mid" => (0..n).map(|k| (a + (k as f64 + 0.5) * h, 1.0)).collect(),
        "trap" => (0..=n)
            .map(|k| (a + k as f64 * h, if k == 0 || k == n { 0.5 } else { 1.0 }))
            .collect(),
        _ => (0..=n)
            .map(|k| {
                (
                    a + k as f64 * h,
                    if k == 0 || k == n {
                        1.0 / 3.0
                    } else if k % 2 == 1 {
                        4.0 / 3.0
                    } else {
                        2.0 / 3.0
                    },
                )
            })
            .collect(),
    }
}

/// Exact sample points and weights, for exact a and b
fn exact_nodes(rule: &str, a: &Expr, h: &Expr, n: usize) -> Vec<(Expr, Expr)> {
    let at = |k: Expr| calc::simplify(&add2(a.clone(), mul2(k, h.clone())));
    match rule {
        "left" => (0..n)
            .map(|k| (at(Expr::int(k as i128)), Expr::one()))
            .collect(),
        "right" => (1..=n)
            .map(|k| (at(Expr::int(k as i128)), Expr::one()))
            .collect(),
        "mid" => (0..n)
            .map(|k| (at(rat(2 * k as i128 + 1, 2)), Expr::one()))
            .collect(),
        "trap" => (0..=n)
            .map(|k| {
                (
                    at(Expr::int(k as i128)),
                    if k == 0 || k == n {
                        rat(1, 2)
                    } else {
                        Expr::one()
                    },
                )
            })
            .collect(),
        _ => (0..=n)
            .map(|k| {
                (
                    at(Expr::int(k as i128)),
                    if k == 0 || k == n {
                        rat(1, 3)
                    } else if k % 2 == 1 {
                        rat(4, 3)
                    } else {
                        rat(2, 3)
                    },
                )
            })
            .collect(),
    }
}

pub struct Riemann {
    pub value: Expr,
    pub note: String,
}

fn rule_words(rule: &str) -> (&'static str, &'static str, &'static str) {
    match rule {
        "left" => (
            "left Riemann sum",
            "rectangles whose height is f at the left end of each piece",
            "1/n",
        ),
        "right" => (
            "right Riemann sum",
            "rectangles whose height is f at the right end of each piece",
            "1/n",
        ),
        "mid" => (
            "midpoint sum",
            "rectangles whose height is f at the middle of each piece",
            "1/n^2",
        ),
        "trap" => (
            "trapezoid rule",
            "trapezoids joining the values of f at the ends of each piece",
            "1/n^2",
        ),
        _ => (
            "Simpson's rule",
            "parabolas through the values of f at the ends and middle of each pair of pieces",
            "1/n^4",
        ),
    }
}

pub fn riemann(
    f: &Expr,
    x: &str,
    a: &Expr,
    b: &Expr,
    n: usize,
    rule: &str,
    teach: bool,
) -> R<Riemann> {
    let (af, bf) = (numeric::value(a), numeric::value(b));
    if !af.is_finite() || !bf.is_finite() || !a.symbols().is_empty() || !b.symbols().is_empty() {
        return Err("riemannsum: the ends a and b must be numbers".into());
    }
    let free = numeric::free(f, &[x]);
    if !free.is_empty() {
        return Err(format!(
            "riemannsum: give values to {} first",
            free.join(", ")
        ));
    }
    if rule == "simpson" && n % 2 == 1 {
        return Err("riemannsum: Simpson's rule needs an even number of pieces n".into());
    }
    let h = (bf - af) / n as f64;
    // exact when f is a rational function with exact ends and not too many points
    let exact = a.num().is_some_and(|v| v.is_exact())
        && b.num().is_some_and(|v| v.is_exact())
        && n <= 400
        && {
            let (p, q) = calc::num_den(f);
            poly_degree(&p, x).is_some() && poly_degree(&q, x).is_some()
        };
    let value = if exact {
        let he = calc::simplify(&div(sub(b.clone(), a.clone()), Expr::int(n as i128)));
        let mut terms = vec![];
        for (t, w) in exact_nodes(rule, a, &he, n) {
            terms.push(mul2(w, calc::subst(f, x, &t)));
        }
        calc::simplify(&mul2(he, add(terms)))
    } else {
        let c = numeric::compile(f, &[x]);
        let s: f64 = nodes(rule, af, h, n)
            .iter()
            .map(|(t, w)| w * numeric::run(&c, &[*t]))
            .sum();
        Expr::float(s * h)
    };
    let (name, how, order) = rule_words(rule);
    let v = numeric::value(&value);
    let integral = cas::antiderivative(f, x)
        .map(|big| calc::simplify(&sub(calc::subst(&big, x, b), calc::subst(&big, x, a))));
    let iv = match &integral {
        Some(i) => numeric::value(i),
        None => cas::nintegrate(f, x, af, bf).unwrap_or(f64::NAN),
    };
    let hs = if a.num().is_some_and(|v| v.is_exact())
        || !a.symbols().is_empty()
        || matches!(a, Expr::Num(_))
    {
        let he = calc::simplify(&div(sub(b.clone(), a.clone()), Expr::int(n as i128)));
        if matches!(he, Expr::Num(_)) || he.symbols().is_empty() {
            show(&he)
        } else {
            short(h)
        }
    } else {
        short(h)
    };
    let mut name_cap = name.to_string();
    if let Some(c) = name_cap.get_mut(0..1) {
        c.make_ascii_uppercase();
    }
    let mut note = format!(
        "{} for {} from {} to {} with n = {} pieces of width h = {}: {}{}.",
        name_cap,
        code(f),
        show(a),
        show(b),
        n,
        hs,
        show(&value),
        if matches!(value, Expr::Num(ref q) if q.is_exact())
            && !value.num().is_some_and(|q| q.is_integer())
        {
            format!(" = {}", short(v))
        } else {
            String::new()
        }
    );
    if iv.is_finite() {
        note.push_str(&format!(
            " The integral is {}{}; the error is {}.",
            match &integral {
                Some(i) if numeric::value(i).is_finite() => show(i),
                _ => short(iv),
            },
            match &integral {
                Some(i) if !matches!(i, Expr::Num(_)) && numeric::value(i).is_finite() =>
                    format!(" = {}", short(iv)),
                _ => String::new(),
            },
            short(v - iv)
        ));
    }
    if teach {
        let pts = nodes(rule, af, h, n);
        let mut md = vec![format!(
            "**{}.** Cut [{}, {}] into n = {} pieces of width h = (b − a)/n = {}. The area under the curve is approximated by {}.",
            name_cap,
            show(a),
            show(b),
            n,
            hs,
            how
        )];
        let formula = match rule {
            "left" => "h·(f(x0) + f(x1) + … + f(x(n−1)))",
            "right" => "h·(f(x1) + f(x2) + … + f(xn))",
            "mid" => "h·(f(m1) + f(m2) + … + f(mn)), with mk the middle of the k-th piece",
            "trap" => "h·(f(x0)/2 + f(x1) + … + f(x(n−1)) + f(xn)/2)",
            _ => "(h/3)·(f(x0) + 4f(x1) + 2f(x2) + 4f(x3) + … + 4f(x(n−1)) + f(xn))",
        };
        md.push(format!(
            "**The formula.** The sum is {}, where xk = a + k·h.",
            formula
        ));
        if pts.len() <= 9 {
            let c = numeric::compile(f, &[x]);
            let mut t = "| point | f there | weight |\n|---|---|---|".to_string();
            for (p, w) in &pts {
                t.push_str(&format!(
                    "\n| {} | {} | {} |",
                    short(*p),
                    short(numeric::run(&c, &[*p])),
                    short(*w)
                ));
            }
            md.push(t);
        }
        md.push(note.clone());
        md.push(format!(
            "**How fast it gets better.** For a smooth f the error of this rule shrinks like {}: doubling n cuts it by about {}. Try riemannplot with the same arguments to see the shapes.",
            order,
            match order { "1/n" => "half", "1/n^2" => "a factor 4", _ => "a factor 16" }
        ));
        note = md.join("\n\n");
    }
    Ok(Riemann { value, note })
}

/// The curve and the shapes of a Riemann sum
pub fn riemann_figure(
    f: &Expr,
    x: &str,
    a: f64,
    b: f64,
    n: usize,
    rule: &str,
) -> crate::plot::Figure {
    use crate::plot::{Figure, Series};
    let c = numeric::compile(f, &[x]);
    let y = |t: f64| numeric::run(&c, &[t]);
    let h = (b - a) / n as f64;
    let mut pts = vec![];
    let gap = (f64::NAN, f64::NAN);
    for k in 0..n {
        let (l, r) = (a + k as f64 * h, a + (k + 1) as f64 * h);
        match rule {
            "left" | "right" | "mid" => {
                let t = match rule {
                    "left" => l,
                    "right" => r,
                    _ => (l + r) / 2.0,
                };
                let v = y(t);
                pts.extend([(l, 0.0), (l, v), (r, v), (r, 0.0), gap]);
            }
            "trap" => pts.extend([(l, 0.0), (l, y(l)), (r, y(r)), (r, 0.0), gap]),
            _ => {
                if k % 2 == 1 {
                    continue;
                }
                let (l, m, r) = (l, l + h, l + 2.0 * h);
                let (fl, fm, fr) = (y(l), y(m), y(r));
                pts.push((l, 0.0));
                for j in 0..=24 {
                    let t = l + (r - l) * j as f64 / 24.0;
                    // the parabola through the three points (Lagrange form)
                    let p = fl * (t - m) * (t - r) / ((l - m) * (l - r))
                        + fm * (t - l) * (t - r) / ((m - l) * (m - r))
                        + fr * (t - l) * (t - m) / ((r - l) * (r - m));
                    pts.push((t, p));
                }
                pts.extend([(r, 0.0), gap]);
            }
        }
    }
    let shapes = Series {
        label: rule_words(rule).0.to_string(),
        points: pts,
        fill: true,
        ..Default::default()
    };
    let (lo, hi) = (a - 0.04 * (b - a), b + 0.04 * (b - a));
    let curve = Series {
        label: show(f),
        points: crate::plot::steps(lo, hi, crate::plot::SAMPLES)
            .iter()
            .map(|&t| (t, y(t)))
            .collect(),
        ..Default::default()
    };
    let mut fig = Figure::new(vec![shapes, curve], x, "", false);
    fig.title = format!("{}, n = {}", rule_words(rule).0, n);
    fig
}

pub fn figure_expr(fig: crate::plot::Figure) -> Expr {
    Expr::Obj(Rc::new(crate::expr::Obj::Figure(fig)))
}

// ---------- inequalities ----------

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Rel {
    Lt,
    Le,
    Gt,
    Ge,
}

impl Rel {
    fn holds(self, v: f64) -> bool {
        match self {
            Rel::Lt => v < 0.0,
            Rel::Le => v <= 0.0,
            Rel::Gt => v > 0.0,
            Rel::Ge => v >= 0.0,
        }
    }
    fn strict(self) -> bool {
        matches!(self, Rel::Lt | Rel::Gt)
    }
    fn text(self) -> &'static str {
        match self {
            Rel::Lt => "<",
            Rel::Le => "<=",
            Rel::Gt => ">",
            Rel::Ge => ">=",
        }
    }
}

/// Real roots of a polynomial in x, exact where solve finds them
fn real_roots(p: &Expr, x: &str) -> R<Vec<(Expr, f64)>> {
    if !p.contains_sym(x) {
        return Ok(vec![]);
    }
    let roots = cas::solve(p, x)?;
    let mut out: Vec<(Expr, f64)> = vec![];
    for r in roots {
        let (re, im) = match crate::extra_cmd::parts(&r) {
            Ok((re, im)) => (numeric::value(&re), numeric::value(&im)),
            Err(_) => (numeric::value(&r), 0.0),
        };
        if re.is_finite()
            && im.abs() < 1e-12 * (1.0 + re.abs())
            && !out
                .iter()
                .any(|(_, v)| (v - re).abs() < 1e-12 * (1.0 + re.abs()))
        {
            out.push((r, re));
        }
    }
    Ok(out)
}

/// The set where f rel 0 holds: rows [lo, hi], and the same set in words
pub fn inequality(f: &Expr, x: &str, rel: Rel, teach: bool, typed: &str) -> R<(Expr, String)> {
    let f = calc::simplify(&calc::together(f));
    let (n, d) = calc::num_den(&f);
    let n = calc::expand(&n);
    let d = calc::expand(&d);
    if poly_degree(&n, x).is_none() || poly_degree(&d, x).is_none() {
        return Err(
            "solve: inequalities work for polynomials and quotients of polynomials in one unknown"
                .into(),
        );
    }
    if !numeric::free(&f, &[x]).is_empty() {
        return Err(format!(
            "solve: give values to {} first",
            numeric::free(&f, &[x]).join(", ")
        ));
    }
    let zeros = real_roots(&n, x)?;
    let poles = real_roots(&d, x)?;
    let mut crit: Vec<(Expr, f64, bool)> =
        zeros.iter().map(|(e, v)| (e.clone(), *v, false)).collect();
    for (e, v) in &poles {
        if let Some(c) = crit
            .iter_mut()
            .find(|c| (c.1 - v).abs() < 1e-12 * (1.0 + v.abs()))
        {
            c.2 = true;
        } else {
            crit.push((e.clone(), *v, true));
        }
    }
    crit.sort_by(|a, b| a.1.partial_cmp(&b.1).unwrap());
    let c = numeric::compile(&f, &[x]);
    let val = |t: f64| numeric::run(&c, &[t]);
    // sample points: one inside each open interval
    let m = crit.len();
    let sample = |k: usize| -> f64 {
        if m == 0 {
            0.0
        } else if k == 0 {
            crit[0].1 - 1.0 - crit[0].1.abs()
        } else if k == m {
            crit[m - 1].1 + 1.0 + crit[m - 1].1.abs()
        } else {
            (crit[k - 1].1 + crit[k].1) / 2.0
        }
    };
    let inside: Vec<bool> = (0..=m).map(|k| rel.holds(val(sample(k)))).collect();
    // endpoints: a zero (not a pole) belongs when the relation allows equality
    let at: Vec<bool> = crit.iter().map(|c| !c.2 && !rel.strict()).collect();
    let ninf = cas::infinity(-1);
    let pinf = cas::infinity(1);
    let mut rows: Vec<Vec<Expr>> = vec![];
    let mut words: Vec<String> = vec![];
    let mut k = 0;
    while k <= m {
        if !inside[k] {
            // an isolated point: f = 0 allowed but neither side holds
            if k < m && at[k] && !inside[k + 1] {
                rows.push(vec![crit[k].0.clone(), crit[k].0.clone()]);
                words.push(format!("{x} = {}", show(&crit[k].0)));
            }
            k += 1;
            continue;
        }
        let start = k;
        while k < m && at[k] && inside[k + 1] {
            k += 1;
        }
        let lo = if start == 0 {
            ninf.clone()
        } else {
            crit[start - 1].0.clone()
        };
        let hi = if k == m {
            pinf.clone()
        } else {
            crit[k].0.clone()
        };
        let lo_in = start > 0 && at[start - 1];
        let hi_in = k < m && at[k];
        words.push(match (start == 0, k == m) {
            (true, true) => format!("every {x}"),
            (true, false) => format!("{x} {} {}", if hi_in { "<=" } else { "<" }, show(&hi)),
            (false, true) => format!("{x} {} {}", if lo_in { ">=" } else { ">" }, show(&lo)),
            (false, false) => format!(
                "{} {} {x} {} {}",
                show(&lo),
                if lo_in { "<=" } else { "<" },
                if hi_in { "<=" } else { "<" },
                show(&hi)
            ),
        });
        rows.push(vec![lo, hi]);
        if k < m && at[k] && !inside[k + 1] {
            // the closing end point is already in the row
        }
        k += 1;
    }
    let set = if words.is_empty() {
        "no real number".to_string()
    } else {
        words.join(" or ")
    };
    let mut md = format!(
        "{} holds for {}. Each row of the result is an interval [from, to]{}.",
        typed,
        set,
        if rel.strict() {
            "; the ends are not included"
        } else {
            "; ends where the expression is 0 are included, ends where it is undefined are not"
        }
    );
    if teach {
        let mut t = vec![format!(
            "**Solving {} by a sign table.** Bring everything to one side: {} {} 0. A polynomial or a quotient of polynomials can only change sign where it is 0 or undefined, so find those points first.",
            typed,
            code(&f),
            rel.text()
        )];
        if crit.is_empty() {
            t.push(format!("{} is never 0 and never undefined, so it has one sign everywhere: at {x} = 0 it is {}.", code(&f), crate::num::fmt_float(val(0.0))));
        } else {
            let list: Vec<String> = crit
                .iter()
                .map(|c| {
                    format!(
                        "{} ({})",
                        show(&c.0),
                        if c.2 { "undefined" } else { "zero" }
                    )
                })
                .collect();
            t.push(format!("**The points.** {}.", list.join(", ")));
            let mut tab = "| interval | test point | sign |\n|---|---|---|".to_string();
            for k in 0..=m {
                let lo = if k == 0 {
                    "-inf".to_string()
                } else {
                    show(&crit[k - 1].0)
                };
                let hi = if k == m {
                    "inf".to_string()
                } else {
                    show(&crit[k].0)
                };
                let s = val(sample(k));
                tab.push_str(&format!(
                    "\n| ({}, {}) | {} | {} |",
                    lo,
                    hi,
                    crate::num::fmt_float(sample(k)),
                    if s > 0.0 {
                        "+"
                    } else if s < 0.0 {
                        "−"
                    } else {
                        "0"
                    }
                ));
            }
            t.push(format!("**Test one point in each interval.** The sign there is the sign on the whole interval.\n\n{}", tab));
        }
        t.push(format!("**Result.** {}", md));
        md = t.join("\n\n");
    }
    Ok((Expr::Matrix(rows), md))
}

/// the first rootsum(...) inside e
pub fn find_rootsum(e: &Expr) -> Option<Expr> {
    if let Expr::Apply(f, a) = e {
        if f == "rootsum" && a.len() == 3 {
            return Some(e.clone());
        }
    }
    let mut found = None;
    e.map_children(&mut |c| {
        if found.is_none() {
            found = find_rootsum(c);
        }
        c.clone()
    });
    found
}
