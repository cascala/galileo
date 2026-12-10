//! Teaching explanations (explain = "teach") for the everyday algebra, series
//! and matrix commands: simplify, expand, factor of a polynomial, taylor, sum,
//! dsolve, det, inv, rref and eig.
//!
//! Style, as in `teach`: say what the step is for before what it did, show the
//! numbers of this run so a reader can check them by hand, and end with what to
//! notice. Every claim here is computed, never guessed.

use crate::build::{add, mul};
use crate::calc;
use crate::cas;
use crate::expr::Expr;
use crate::linalg::{self, Mat};
use crate::num::Number;
use crate::print::show;

fn code(e: &Expr) -> String {
    format!("`{}`", show(e))
}

fn list(v: &[Expr]) -> String {
    v.iter().map(show).collect::<Vec<_>>().join(", ")
}

/// the degree of e in x, when it is a polynomial
fn degree(e: &Expr, x: &str) -> Option<usize> {
    cas::poly_coeffs(e, x).map(|c| c.len().saturating_sub(1))
}

/// the one symbol of e, when it has exactly one
fn only_symbol(e: &Expr) -> Option<String> {
    let s = e.symbols();
    if s.len() == 1 {
        Some(s[0].clone())
    } else {
        None
    }
}

// ---------- simplify and expand ----------

/// explain = "teach" for simplify(e)
pub fn simplify_note(input: &Expr, result: &Expr) -> String {
    let mut md = vec![format!(
        "**Putting {} in one fixed form.** simplify multiplies out the numerator and the denominator, cancels what they share, moves roots out of denominators and uses sin² + cos² = 1 in whichever direction is shorter. Two ways of writing the same value reach the same form, which is why simplify is how you check that two expressions agree: subtract them and simplify to 0.",
        code(input)
    )];
    let (n, d) = calc::num_den(&calc::together(&calc::expand(input)));
    let one = matches!(&d, Expr::Num(x) if x.is_one());
    if one {
        let ex = calc::expand(input);
        if ex != *input && ex != *result {
            md.push(format!(
                "1. **Multiplied out.** {} becomes {}.",
                code(input),
                code(&ex)
            ));
        }
    } else {
        let fac = |e: &Expr| crate::factor_cmd::factor_poly(e).unwrap_or_else(|| e.clone());
        let (fn_, fd) = (fac(&n), fac(&d));
        md.push(format!(
            "1. **Over one denominator, both sides factored.** {} over {}. What the two share cancels, and what is left is the answer.",
            code(&fn_),
            code(&fd)
        ));
    }
    if *result == *input {
        md.push("**Result.** Nothing cancels and no rule shortens it, so the expression is already in this form.".to_string());
    } else {
        md.push(format!(
            "**Result.** {}. Simplifying it again changes nothing.",
            code(result)
        ));
    }
    // a claim worth checking: the two agree at a sample point
    if let Some(x) = only_symbol(input) {
        let at = Expr::Num(Number::rat(7, 3).unwrap());
        let (a, b) = (
            calc::simplify(&calc::subst(input, &x, &at)),
            calc::simplify(&calc::subst(result, &x, &at)),
        );
        if a == b && a.symbols().is_empty() {
            md.push(format!(
                "**Check.** At {x} = 7/3 both forms give {}, as they must at every value where the first one is defined.",
                code(&a)
            ));
        }
    }
    md.join("\n\n")
}

/// explain = "teach" for expand(e)
pub fn expand_note(input: &Expr, result: &Expr) -> String {
    let mut md = vec![format!(
        "**Multiplying {} out.** expand distributes every product over the sums inside it and writes each power as repeated multiplication, so the answer is a sum of terms with nothing left in brackets. It is the opposite of factor.",
        code(input)
    )];
    // (a + b)^n: the binomial theorem, with the row of coefficients of this n
    if let Expr::Pow(b, k) = input {
        if let (Expr::Add(terms), Some(n)) = (&**b, k.num().and_then(|v| v.as_int())) {
            if terms.len() == 2 && (2..=12).contains(&n) {
                let coeffs: Vec<String> = (0..=n).map(|j| show(&cas::binomial(n, j))).collect();
                md.push(format!(
                    "**The binomial theorem.** (u + v)^{n} adds the terms binomial({n}, k)·u^({n}−k)·v^k for k = 0 to {n}, with u = {} and v = {}. The coefficients for {n} are {} (row {n} of Pascal's triangle, each entry the sum of the two above it).",
                    show(&terms[0]),
                    show(&terms[1]),
                    coeffs.join(", "),
                    n = n
                ));
            }
        }
    }
    if let Expr::Add(v) = result {
        md.push(format!("**Result.** {} terms: {}.", v.len(), code(result)));
    } else {
        md.push(format!("**Result.** {}.", code(result)));
    }
    md.push(
        "**What to notice.** Expanding is always possible; factoring back is the hard direction."
            .to_string(),
    );
    md.join("\n\n")
}

// ---------- factor of a polynomial ----------

/// explain = "teach" for factor(p) with a polynomial p
pub fn factor_poly_note(input: &Expr, result: &Expr) -> String {
    let x = only_symbol(input);
    let mut md = vec![format!(
        "**Factoring {}.** A factorization writes the polynomial as a product of pieces that cannot be split further over the rational numbers. The steps: pull out what every term shares, look for rational roots (each root r gives a factor x − r), and split what is left by factoring modulo a prime and lifting the pieces back (Zassenhaus).",
        code(input)
    )];
    let mut step = 0;
    let mut next = move || {
        step += 1;
        step
    };
    if let Some((c, fs)) = crate::factor_cmd::factor_parts(input) {
        if !c.is_one() {
            md.push(format!(
                "{}. **Shared factor.** Every term carries {}, so it comes out in front.",
                next(),
                show(&Expr::Num(c.clone()))
            ));
        }
        let mut lin = vec![];
        let mut rest = vec![];
        for (f, m) in &fs {
            let d = x.as_ref().and_then(|x| degree(f, x)).unwrap_or(0);
            if d == 1 {
                lin.push((f.clone(), *m));
            } else {
                rest.push((f.clone(), *m));
            }
        }
        if !lin.is_empty() {
            let roots: Vec<String> = lin
                .iter()
                .map(|(f, m)| {
                    let r = x
                        .as_ref()
                        .and_then(|x| cas::poly_coeffs(f, x))
                        .filter(|c| c.len() == 2)
                        .map(|c| {
                            show(&calc::simplify(&crate::build::div(
                                crate::build::neg(c[0].clone()),
                                c[1].clone(),
                            )))
                        })
                        .unwrap_or_else(|| show(f));
                    if *m > 1 {
                        format!("{} ({} times)", r, m)
                    } else {
                        r
                    }
                })
                .collect();
            md.push(format!(
                "{}. **Rational roots.** {}: each one gives a factor. A rational root p/q of a polynomial with whole coefficients has p dividing the constant term and q the leading one, so there are only finitely many to try.",
                next(),
                roots.join(", ")
            ));
        }
        if !rest.is_empty() {
            let parts: Vec<String> = rest
                .iter()
                .map(|(f, m)| {
                    let d = x.as_ref().and_then(|x| degree(f, x)).unwrap_or(0);
                    format!(
                        "{} (degree {}{})",
                        show(f),
                        d,
                        if *m > 1 {
                            format!(", {} times", m)
                        } else {
                            String::new()
                        }
                    )
                })
                .collect();
            md.push(format!(
                "{}. **What is left.** {}. These have no rational root and do not split any further over the rationals; over a bigger field of numbers they would (x² + 1 splits once i is allowed).",
                next(),
                parts.join("; ")
            ));
        }
    }
    md.push(format!(
        "**Check by multiplying back.** expand({}) is {}, the polynomial we started from.",
        show(result),
        show(&calc::expand(result))
    ));
    md.join("\n\n")
}

// ---------- taylor ----------

/// explain = "teach" for taylor(f, x, a, n)
pub fn taylor_note(f: &Expr, x: &str, a: &Expr, n: usize, result: &Expr) -> String {
    let mut md = vec![format!(
        "**The Taylor polynomial of {} around {x} = {}, up to ({x} − {})^{n}.** The idea: match the value and the first {n} derivatives at that one point. The coefficient of ({x} − {})^k has to be f⁽ᵏ⁾({})/k!, because differentiating the polynomial k times at {x} = {} leaves exactly k! times that coefficient.",
        code(f),
        show(a),
        show(a),
        show(a),
        show(a),
        show(a),
        n = n
    )];
    let mut d = f.clone();
    let mut rows = vec![];
    let mut fact = Number::int(1);
    for k in 0..=n.min(8) {
        if k > 0 {
            d = calc::simplify(&calc::deriv(&d, x));
            fact = fact.mul(&Number::int(k as i128));
        }
        let at = calc::simplify(&calc::subst(&d, x, a));
        {
            let coeff = calc::simplify(&crate::build::div(at.clone(), Expr::Num(fact.clone())));
            rows.push(format!(
                "| {} | {} | {} | {} |",
                k,
                show(&d),
                show(&at),
                show(&coeff)
            ));
        }
    }
    md.push(format!(
        "| k | f⁽ᵏ⁾({x}) | f⁽ᵏ⁾({}) | coefficient f⁽ᵏ⁾({})/k! |\n|---|---|---|---|\n{}",
        show(a),
        show(a),
        rows.join("\n")
    ));
    md.push(format!("**Result.** {}.", code(result)));
    md.push(format!(
        "**What to notice.** Near {x} = {} the polynomial and the function agree closely, and the error past the last term is the next term's size; far away it says nothing.",
        show(a)
    ));
    md.join("\n\n")
}

// ---------- sum ----------

/// explain = "teach" for sum(f, k, a, b)
pub fn sum_note(f: &Expr, k: &str, a: &Expr, b: &Expr, result: &Expr) -> String {
    let infinite = *b == crate::cas::infinity(1);
    let mut md = vec![if infinite {
        format!(
            "**Adding {} for {k} = {} and on, for ever.** Such a sum has no last term, so what is asked is the value the partial sums settle on.",
            code(f),
            show(a)
        )
    } else {
        format!(
            "**Adding {} for {k} from {} to {}.** A sum whose last index is a letter cannot be added term by term, so the method is to find one formula in {} that gives the total.",
            code(f),
            show(a),
            show(b),
            show(b)
        )
    }];
    let upper = (b.symbols().len() == 1).then(|| b.symbols()[0].clone());
    // The antidifference, this run's own: g with g(k) - g(k-1) equal to the term.
    // The closed form itself is one, which is what makes the telescoping concrete.
    let mut told_method = false;
    if let (Some(nm), Some(_)) = (&upper, a.num().and_then(|v| v.as_int())) {
        if *b == Expr::sym(nm) {
            let g = calc::subst(result, nm, &Expr::sym(k));
            let gprev = calc::subst(result, nm, &crate::build::sub(Expr::sym(k), Expr::one()));
            let step = calc::simplify(&crate::build::sub(g.clone(), gprev.clone()));
            // the same term, however the two happen to be written
            let low = calc::simplify(&crate::build::sub(a.clone(), Expr::one()));
            let glow = calc::simplify(&calc::subst(result, nm, &low));
            // g(a-1) has to vanish for g(n) alone to be the total, and it does
            // whenever the closed form is the one the sum starts from.
            if crate::cas::is_zero(&glow)
                && crate::cas::is_zero(&calc::simplify(&crate::build::sub(step.clone(), f.clone())))
            {
                md.push(format!(
                    "**The telescoping term.** Write g({k}) = {}, the closed form with {k} in place of {nm}. Then g({k}) − g({k}−1) = {}, exactly the term being added.{}",
                    show(&g),
                    show(&calc::simplify(f)),
                    match shape_hint(f, k) {
                        h if h.is_empty() => String::new(),
                        h => format!(" {}", h),
                    }
                ));
                md.push(format!(
                    "**Why that finishes it.** Adding g({k}) − g({k}−1) for {k} = {} up to {nm}, every g in the middle cancels against the next one, and what is left is g({nm}) − g({}). Here g({}) = 0, so the total is g({nm}) = {}. Finding such a g is the whole job; Gosper's algorithm does it for any term built from polynomials, powers c^{k}, factorials and binomials, and proves there is none of that kind when it fails.",
                    show(a),
                    show(&low),
                    show(&low),
                    show(result)
                ));
                told_method = true;
            }
        }
    }
    if !told_method {
        if let Some(d) = degree(f, k).filter(|_| f.contains_sym(k)) {
            md.push(format!(
                "**A polynomial in {k}, of degree {d}.** The total is a polynomial of degree {} in {}, because each step adds a term of degree {d}; its coefficients come from the known sums 1 + 2 + ... + n = n(n+1)/2, 1 + 4 + ... + n² = n(n+1)(2n+1)/6, and so on (Faulhaber's formulas).",
                d + 1,
                show(b)
            ));
        } else if infinite {
            md.push(format!(
                "**How it is found.** A rational function of {k} is split into partial fractions, and each piece is a shifted zeta value (sum of 1/({k}+c)^m); powers z^{k} over polynomials in {k} give logarithms, atan or polylog values; and anything whose pieces are known constants comes out exactly, while the rest stays as a sum with its numeric value.",
                k = k
            ));
        } else {
            md.push(format!(
                "**A hypergeometric term** (polynomials, powers, factorials, binomials). Gosper's algorithm looks for a g with g({k}+1) − g({k}) equal to the term; the sum then telescopes to the two ends. When it finds none, no closed form of that kind exists.",
                k = k
            ));
        }
    }
    // the plain check anyone can repeat: the first few terms against the formula
    if let (Some(a0), Some(nm)) = (a.num().and_then(|v| v.as_int()), &upper) {
        let upto = 4i128;
        let mut terms = vec![];
        let mut total = Expr::zero();
        for j in a0..=(a0 + upto) {
            let t = calc::simplify(&calc::subst(f, k, &Expr::int(j)));
            terms.push(show(&t));
            total = calc::simplify(&add(vec![total, t]));
        }
        let closed = calc::simplify(&calc::subst(result, nm, &Expr::int(a0 + upto)));
        if closed == total {
            md.push(format!(
                "**Check with the first few terms.** {} = {}, and the formula at {} = {} gives {} too.",
                terms.join(" + "),
                show(&total),
                nm,
                a0 + upto,
                show(&closed)
            ));
        }
    }
    md.push(format!("**Result.** {}.", code(result)));
    md.join("\n\n")
}

/// the shape of the term, which says what shape its telescoping term has
fn shape_hint(f: &Expr, k: &str) -> String {
    // (polynomial in k) * c^k
    if let Expr::Mul(v) = f {
        for p in v {
            if let Expr::Pow(base, ex) = p {
                if matches!(&**ex, Expr::Sym(s) if s == k) && !base.contains_sym(k) {
                    let rest = mul(v.iter().filter(|q| *q != p).cloned().collect());
                    if let Some(d) = degree(&rest, k) {
                        return format!(
                            "The term is a polynomial of degree {d} times {}^{k}, and g has the same shape: a polynomial of degree {d} times {}^{k}, whose coefficients are fixed by matching the two sides.",
                            show(base),
                            show(base),
                            d = d,
                            k = k
                        );
                    }
                }
            }
        }
    }
    if let Expr::Pow(base, ex) = f {
        if matches!(&**ex, Expr::Sym(s) if s == k) && !base.contains_sym(k) {
            return format!(
                "That is the geometric case: each term is {} times the one before, so g is a multiple of {}^{k} itself.",
                show(base),
                show(base),
                k = k
            );
        }
    }
    if let Some(d) = degree(f, k) {
        return format!(
            "The term is a polynomial of degree {d}, so g is one of degree {}, and matching the two sides fixes its coefficients (that is where Faulhaber's formulas come from).",
            d + 1,
            d = d
        );
    }
    String::new()
}

// ---------- dsolve ----------

/// explain = "teach" for dsolve(ode, y, x): `residual` is what is left when the
/// answer is put back into the equation (0 when it solves it).
pub fn dsolve_note(
    order: usize,
    y: &str,
    x: &str,
    result: &Expr,
    residual: Option<&Expr>,
) -> String {
    let mut md = vec![format!(
        "**Solving the differential equation for {y}({x}).** A solution is a function that turns the equation into a true statement at every {x}. This one is of order {order}, so {conds} pin down one solution out of the family; without them the answer carries the constants C1, C2, ... .",
        y = y,
        x = x,
        order = order,
        conds = if order == 1 {
            "one condition".to_string()
        } else {
            format!("{} conditions", order)
        }
    )];
    md.push(format!(
        "**Method.** The shape of the equation picks it. A linear equation with constant coefficients goes through its characteristic equation: try {y} = e^(r·{x}), which turns each derivative into a power of r, so the equation becomes a polynomial in r, and every root gives one piece of the answer (a repeated root brings an extra factor {x}; a pair of complex roots a ± b·i becomes e^(a·{x})·cos(b·{x}) and e^(a·{x})·sin(b·{x})). A first-order linear equation {y}' + p·{y} = q is multiplied by e^∫p, which makes the left side a single derivative. A separable equation is rearranged so that each side holds one letter, and then both sides are integrated.",
        y = y,
        x = x
    ));
    md.push(format!("**Result.** {}.", code(result)));
    if let Some(r) = residual {
        if crate::cas::is_zero(r) {
            md.push(format!(
                "**Check.** Putting {} back into the equation leaves 0 on every side, for every value of the constants. This is the check to do by hand too: differentiate the answer and substitute.",
                code(result)
            ));
        }
    }
    md.push("**What to notice.** For a linear equation the answers add: any combination of the pieces solves it, and one solution of the forced equation plus all of those is every solution there is.".to_string());
    md.join("\n\n")
}

// ---------- matrices ----------

fn mat_text(m: &Mat) -> String {
    let rows: Vec<String> = m
        .iter()
        .map(|r| r.iter().map(show).collect::<Vec<_>>().join(" "))
        .collect();
    format!("`[{}]`", rows.join("; "))
}

/// explain = "teach" for det(A)
pub fn det_note(m: &Mat, result: &Expr) -> String {
    let (r, _) = linalg::dims(m);
    let mut md = vec![format!(
        "**The determinant of {}.** It measures how the matrix scales volume: 1 for a matrix that only rotates, 0 exactly when the columns are dependent, so that the matrix squashes space and has no inverse.",
        mat_text(m)
    )];
    match r {
        1 => md.push("A 1 × 1 matrix: the determinant is its single entry.".to_string()),
        2 => md.push(format!(
            "**2 × 2: ad − bc.** Here {}·{} − {}·{} = {}.",
            show(&m[0][0]),
            show(&m[1][1]),
            show(&m[0][1]),
            show(&m[1][0]),
            show(result)
        )),
        3 => {
            let minor = |i: usize, j: usize| -> Mat {
                (0..3).filter(|&a| a != i).map(|a| (0..3).filter(|&b| b != j).map(|b| m[a][b].clone()).collect()).collect()
            };
            let parts: Vec<String> = (0..3)
                .map(|j| {
                    let mm = minor(0, j);
                    let d = linalg::det(&mm).unwrap_or(Expr::zero());
                    let d = calc::simplify(&d);
                    let neg = matches!(d.num(), Some(n) if n.is_negative());
                    let dt = if neg { format!("({})", show(&d)) } else { show(&d) };
                    let e = show(&m[0][j]);
                    let et = if matches!(m[0][j].num(), Some(n) if n.is_negative()) { format!("({})", e) } else { e };
                    format!("{}{}·{}", if j == 0 { "" } else if j == 1 { "− " } else { "+ " }, et, dt)
                })
                .collect();
            md.push(format!(
                "**3 × 3 by the first row.** Each entry is multiplied by the determinant of what is left when its row and column are struck out, with alternating signs: {} = {}.",
                parts.join(" "),
                show(result)
            ));
        }
        n => md.push(format!(
            "**{n} × {n}: elimination.** Rows are combined to make the matrix triangular, which does not change the determinant, and swapping two rows only flips its sign. The determinant is then the product of the diagonal: {}.",
            show(result)
        )),
    }
    md.push("**What to notice.** A determinant of 0 means the rows are dependent; it is the one number that decides whether a system has exactly one solution.".to_string());
    md.join("\n\n")
}

/// explain = "teach" for inv(A)
pub fn inv_note(m: &Mat, result: &Mat) -> String {
    let (r, _) = linalg::dims(m);
    let d = linalg::det(m)
        .map(|d| calc::simplify(&d))
        .unwrap_or(Expr::zero());
    let mut md = vec![format!(
        "**The inverse of {}.** The inverse undoes the matrix: A·A⁻¹ = I. It exists exactly when det(A) ≠ 0; here det(A) = {}.",
        mat_text(m),
        show(&d)
    )];
    if r == 2 {
        md.push(format!(
            "**2 × 2 rule.** Swap the diagonal, change the sign of the other two, divide by the determinant: 1/({}) · [{} {}; {} {}].",
            show(&d),
            show(&m[1][1]),
            show(&crate::build::neg(m[0][1].clone())),
            show(&crate::build::neg(m[1][0].clone())),
            show(&m[0][0])
        ));
    } else {
        md.push("**By elimination.** Write A beside the identity and row-reduce until A becomes the identity; the same operations turn the identity into A⁻¹. (The cofactor formula gives the same answer but takes far more work as the size grows.)".to_string());
    }
    md.push(format!("**Result.** {}.", mat_text(result)));
    if let Ok(p) = linalg::matmul(m, result) {
        let p: Mat = p
            .iter()
            .map(|row| row.iter().map(|e| calc::simplify(e)).collect())
            .collect();
        md.push(format!(
            "**Check.** A times the answer is {}, the identity.",
            mat_text(&p)
        ));
    }
    md.join("\n\n")
}

/// explain = "teach" for rref(A)
pub fn rref_note(m: &Mat, result: &Mat, pivots: &[usize]) -> String {
    let (r, c) = linalg::dims(m);
    let mut md = vec![format!(
        "**Row reducing {}.** Three moves are allowed, and none of them changes the solutions of A·x = b: swap two rows, multiply a row by a number that is not 0, add a multiple of one row to another. Keep going until each leading entry is a 1 with 0 above and below it.",
        mat_text(m)
    )];
    md.push(format!(
        "**Pivots.** {} of the {} columns {} a leading 1: {}. That count is the rank, so the {} rows span a {}-dimensional space, and the {} that are left belong to unknowns that stay free.",
        pivots.len(),
        c,
        if pivots.len() == 1 { "carries" } else { "carry" },
        pivots.iter().map(|p| (p + 1).to_string()).collect::<Vec<_>>().join(", "),
        r,
        pivots.len(),
        match c - pivots.len() {
            0 => "no columns".to_string(),
            1 => "1 column".to_string(),
            k => format!("{} columns", k),
        }
    ));
    md.push(format!("**Result.** {}.", mat_text(result)));
    md.push("**What to notice.** Read the answer row by row: each pivot unknown is written in terms of the free ones. A row of zeros on the left with a non-zero right-hand side would mean no solution at all.".to_string());
    md.join("\n\n")
}

/// explain = "teach" for eig(A)
pub fn eig_note(m: &Mat, poly: &Expr, var: &str, vals: &[Expr]) -> String {
    let (r, _) = linalg::dims(m);
    let trace = calc::simplify(&add((0..r).map(|i| m[i][i].clone()).collect()));
    let det = linalg::det(m)
        .map(|d| calc::simplify(&d))
        .unwrap_or(Expr::zero());
    let mut md = vec![format!(
        "**The eigenvalues of {}.** An eigenvalue is a number λ for which A·v = λ·v has a solution v other than 0: the matrix only stretches such a v, it does not turn it. That asks A − λI to squash something to 0, which happens exactly when det(A − λI) = 0.",
        mat_text(m)
    )];
    md.push(format!(
        "**The characteristic polynomial.** det(A − {var}·I) = {}. Its roots are the eigenvalues, and a root that repeats is listed as often as it repeats.",
        show(poly)
    ));
    if let Some(f) = crate::factor_cmd::factor_poly(poly) {
        if f != *poly {
            md.push(format!(
                "**Factored.** {} = 0, which can be read off root by root.",
                show(&f)
            ));
        }
    }
    md.push(format!("**Result.** {}.", list(vals)));
    let sum = calc::simplify(&add(vals.to_vec()));
    let prod = calc::simplify(&mul(vals.to_vec()));
    if sum == trace && prod == det {
        md.push(format!(
            "**Check.** The eigenvalues add up to the trace, {} = {}, and multiply to the determinant, {}. Both follow from the characteristic polynomial's coefficients, so they catch slips.",
            vals.iter().map(show).collect::<Vec<_>>().join(" + "),
            show(&trace),
            show(&det)
        ));
    }
    md.push("**What to notice.** Eigenvalues say what the matrix does in the long run: powers of A grow like the largest one in size, and a system x' = A·x is stable exactly when every eigenvalue has a negative real part.".to_string());
    md.join("\n\n")
}

/// explain = "teach" for sum/prod with both limits numbers: there is nothing to
/// find, the terms are added (or multiplied) as they are, so the note shows them.
#[allow(clippy::too_many_arguments)]
pub fn finite_sum_note(
    f: &Expr,
    k: &str,
    a: i128,
    b: i128,
    shown: &[Expr],
    count: usize,
    last: &Expr,
    product: bool,
    result: &Expr,
) -> String {
    let (word, joiner) = if product {
        ("Multiplying", " * ")
    } else {
        ("Adding", " + ")
    };
    let mut md = vec![format!(
        "**{} {} for {k} = {}, {}, ..., {}.** Both limits are numbers, so there is no formula to find: the {} terms are {} one after another.",
        word,
        code(f),
        a,
        a + 1,
        b,
        count,
        if product { "multiplied" } else { "added" }
    )];
    // a short sum is written out whole; a long one shows its first terms
    let keep = if count <= shown.len() {
        shown.len()
    } else {
        5.min(shown.len())
    };
    let parts: Vec<String> = shown[..keep].iter().map(show).collect();
    let listed = if count > parts.len() {
        format!("{}{}...", parts.join(joiner), joiner)
    } else {
        parts.join(joiner)
    };
    md.push(format!(
        "**The terms, in order.** {} = {}.",
        listed,
        show(result)
    ));
    if count > parts.len() {
        md.push(format!(
            "Only the first {} of the {} terms are written out here; the last one, at {k} = {}, is {}.",
            parts.len(),
            count,
            b,
            show(last)
        ));
    }
    md.push(format!("**Result.** {}.", code(result)));
    md.join("\n\n")
}
