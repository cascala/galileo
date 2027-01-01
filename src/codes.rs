//! Linear codes over a finite field gf(q): minimum distance, weight
//! distribution and dual code of the code spanned by the rows of a generator
//! matrix, and circulant matrices for quasi-cyclic codes.
//!
//! Elements are mapped to small integers 0..q with add and multiply tables,
//! so codewords are byte vectors. The minimum distance uses the
//! Brouwer–Zimmermann method: bring the generator to systematic form on
//! several disjoint information sets; a codeword whose message has weight at
//! least w + 1 on every set has weight at least w + 1 - (k - r_j) on set j
//! (r_j is the rank on that set), so after all messages of weight <= w the
//! sum of those bounds is a lower bound for every codeword not yet seen.

use crate::eval::Session;
use crate::expr::Expr;
use crate::ffield::{Elem, Ring};
use crate::fmat::{self, FM};
use std::rc::Rc;

type R<T> = Result<T, String>;

/// gf(q) as tables over 0..q (element index = its coefficients read in base p)
pub struct Fq {
    pub q: usize,
    add: Vec<u8>,
    mul: Vec<u8>,
    inv: Vec<u8>,
    neg: Vec<u8>,
}

/// largest field the tables handle
const MAX_Q: usize = 256;
/// weightdist enumerates at most this many codewords
const MAX_WORDS: f64 = 2e8;

fn index(e: &Elem) -> usize {
    let p = e.ring.n.to_string().parse::<usize>().unwrap_or(0);
    let mut i = 0usize;
    for c in e.v.iter().rev() {
        i = i * p + c.to_string().parse::<usize>().unwrap_or(0);
    }
    i
}

impl Fq {
    pub fn new(r: &Rc<Ring>) -> R<Fq> {
        if !r.gf && !r.is_field() {
            return Err(format!(
                "codes need a field such as gf(4) or gf(7), not {}",
                r.name()
            ));
        }
        let els = r.elements()?;
        let q = els.len();
        if q > MAX_Q {
            return Err(format!(
                "codes work over fields of at most {} elements",
                MAX_Q
            ));
        }
        let mut f = Fq {
            q,
            add: vec![0; q * q],
            mul: vec![0; q * q],
            inv: vec![0; q],
            neg: vec![0; q],
        };
        for (i, x) in els.iter().enumerate() {
            debug_assert_eq!(index(x), i);
            f.neg[i] = index(&x.neg()) as u8;
            if i > 0 {
                f.inv[i] = index(&x.inv()?) as u8;
            }
            for (j, y) in els.iter().enumerate() {
                f.add[i * q + j] = index(&x.add(y)) as u8;
                f.mul[i * q + j] = index(&x.mul(y)) as u8;
            }
        }
        Ok(f)
    }
    #[inline]
    fn add(&self, a: u8, b: u8) -> u8 {
        self.add[a as usize * self.q + b as usize]
    }
    #[inline]
    fn mul(&self, a: u8, b: u8) -> u8 {
        self.mul[a as usize * self.q + b as usize]
    }
    /// y += c * x
    fn axpy(&self, y: &mut [u8], c: u8, x: &[u8]) {
        let row = &self.mul[c as usize * self.q..(c as usize + 1) * self.q];
        for (a, &b) in y.iter_mut().zip(x) {
            *a = self.add[*a as usize * self.q + row[b as usize] as usize];
        }
    }
}

/// A generator matrix as byte rows, reduced to independent rows
pub struct Code {
    pub f: Fq,
    pub n: usize,
    pub rows: Vec<Vec<u8>>,
}

impl Code {
    pub fn new(m: &FM, r: &Rc<Ring>) -> R<Code> {
        let f = Fq::new(r)?;
        let n = m.first().map_or(0, |r| r.len());
        if n == 0 {
            return Err("a code needs a generator matrix with at least one column".into());
        }
        let rows: Vec<Vec<u8>> = m
            .iter()
            .map(|r| r.iter().map(|e| index(e) as u8).collect())
            .collect();
        let mut c = Code { f, n, rows };
        let all: Vec<usize> = (0..n).collect();
        let (rr, piv) = c.systematic(&all);
        c.rows = rr[..piv.len()].to_vec();
        Ok(c)
    }
    pub fn k(&self) -> usize {
        self.rows.len()
    }
    /// Row reduce, choosing pivot columns in the given order; returns the
    /// reduced rows and the pivot columns
    fn systematic(&self, order: &[usize]) -> (Vec<Vec<u8>>, Vec<usize>) {
        let f = &self.f;
        let mut m = self.rows.clone();
        let mut piv = vec![];
        let mut i = 0;
        for &j in order {
            if i == m.len() {
                break;
            }
            let Some(p) = (i..m.len()).find(|&t| m[t][j] != 0) else {
                continue;
            };
            m.swap(i, p);
            let iv = f.inv[m[i][j] as usize];
            m[i] = m[i].iter().map(|&x| f.mul(x, iv)).collect();
            let pr = m[i].clone();
            for (t, row) in m.iter_mut().enumerate() {
                if t != i && row[j] != 0 {
                    let c = f.neg[row[j] as usize];
                    f.axpy(row, c, &pr);
                }
            }
            piv.push(j);
            i += 1;
        }
        (m, piv)
    }

    /// Disjoint information sets: generators in systematic form on each, with
    /// the rank each set has (the last ones may be partial)
    fn info_sets(&self) -> Vec<(Vec<Vec<u8>>, usize)> {
        let k = self.k();
        let mut used = vec![false; self.n];
        let mut out = vec![];
        loop {
            let free: Vec<usize> = (0..self.n).filter(|&c| !used[c]).collect();
            if free.is_empty() {
                break;
            }
            let (_, p) = self.systematic(&free);
            let r = p.len();
            if r == 0 {
                break;
            }
            // pivots inside this set first, the rest anywhere else
            let mut order = p.clone();
            order.extend((0..self.n).filter(|c| !p.contains(c)));
            let (m, piv) = self.systematic(&order);
            if piv.len() < k {
                break;
            }
            for &c in &p {
                used[c] = true;
            }
            out.push((m, r));
        }
        out
    }

    /// The minimum distance (0 for the zero code)
    pub fn mindist(&self) -> usize {
        let k = self.k();
        if k == 0 {
            return 0;
        }
        let sets = self.info_sets();
        let mut best = self.n + 1;
        let mut word = vec![vec![0u8; self.n]; k + 1];
        for w in 1..=k {
            for (g, _) in &sets {
                self.walk(g, w, 0, 0, &mut word, &mut best);
            }
            let lb: usize = sets
                .iter()
                .map(|&(_, r)| (w + 1).saturating_sub(k - r))
                .sum();
            if best <= lb {
                return best;
            }
        }
        best
    }

    /// every message of weight w (first nonzero coefficient 1), tracking the
    /// smallest codeword weight
    fn walk(
        &self,
        g: &[Vec<u8>],
        w: usize,
        depth: usize,
        start: usize,
        word: &mut [Vec<u8>],
        best: &mut usize,
    ) {
        if depth == w {
            let x = word[depth].iter().filter(|&&c| c != 0).count();
            if x < *best {
                *best = x;
            }
            return;
        }
        let k = g.len();
        for i in start..=k - (w - depth) {
            let cs = if depth == 0 { 1..2 } else { 1..self.f.q };
            for c in cs {
                let (lo, hi) = word.split_at_mut(depth + 1);
                hi[0].copy_from_slice(&lo[depth]);
                self.f.axpy(&mut hi[0], c as u8, &g[i]);
                self.walk(g, w, depth + 1, i + 1, word, best);
            }
        }
    }

    /// A_0, ..., A_n: the number of codewords of each weight
    pub fn weightdist(&self) -> R<Vec<u128>> {
        let k = self.k();
        let q = self.f.q;
        if (q as f64).powi(k as i32) > MAX_WORDS {
            return Err(format!(
                "weightdist lists every codeword; {}^{} is more than {:e}",
                q, k, MAX_WORDS
            ));
        }
        let mut a = vec![0u128; self.n + 1];
        let mut digits = vec![0usize; k];
        let mut word = vec![0u8; self.n];
        a[0] = 1;
        // q-ary reflected Gray code: each step adds one multiple of one row
        let mut dir = vec![1i64; k];
        loop {
            let mut i = 0;
            while i < k {
                let nd = digits[i] as i64 + dir[i];
                if nd >= 0 && nd < q as i64 {
                    break;
                }
                dir[i] = -dir[i];
                i += 1;
            }
            if i == k {
                break;
            }
            let old = digits[i] as u8;
            let new = (digits[i] as i64 + dir[i]) as u8;
            digits[i] = new as usize;
            // the coefficient of row i moves from old to new: add (new - old) * row i
            let diff = self.f.add(new, self.f.neg[old as usize]);
            self.f.axpy(&mut word, diff, &self.rows[i]);
            a[word.iter().filter(|&&c| c != 0).count()] += 1;
        }
        Ok(a)
    }
}

/// The generator matrix of the dual code (rows span the vectors orthogonal to
/// every row of g under the plain dot product)
pub fn dual(g: &FM, r: &Rc<Ring>) -> R<FM> {
    let ns = fmat::nullspace(g, r)?;
    if ns.is_empty() {
        return Ok(vec![]);
    }
    let cols = ns[0].len();
    Ok((0..cols)
        .map(|j| ns.iter().map(|row| row[j].clone()).collect())
        .collect())
}

fn matrix_over(e: &Expr, f: &str) -> R<(FM, Rc<Ring>)> {
    let usage = || {
        format!(
            "{}(G) takes a generator matrix over a finite field, such as F = gf(4); G = F([1, 0, a; 0, 1, a + 1])",
            f
        )
    };
    let Expr::Matrix(m) = e else {
        return Err(usage());
    };
    let r = fmat::ring_of(m)?.ok_or_else(usage)?;
    Ok((fmat::lift(m, &r)?, r))
}

impl Session {
    pub(crate) fn code_cmd(&mut self, f: &str, v: &[Expr]) -> R<Expr> {
        match (f, v) {
            ("mindist", [g]) => {
                let (m, r) = matrix_over(g, f)?;
                let c = Code::new(&m, &r)?;
                let d = c.mindist();
                self.note(format!(
                    "The rows span a [{}, {}, {}] code over {}: length {}, dimension {}, and every nonzero codeword has at least {} nonzero entries (some has exactly {}).",
                    c.n, c.k(), d, r.name(), c.n, c.k(), d, d
                ));
                Ok(Expr::int(d as i128))
            }
            ("weightdist", [g]) => {
                let (m, r) = matrix_over(g, f)?;
                let c = Code::new(&m, &r)?;
                let a = c.weightdist()?;
                self.note(format!(
                    "Entry i + 1 counts the codewords of weight i, for i = 0 to {}; they add up to {}^{} codewords.",
                    c.n,
                    c.f.q,
                    c.k()
                ));
                Ok(Expr::Matrix(vec![
                    a.iter()
                        .map(|&x| Expr::Num(crate::num::Number::from_bigint(x.into())))
                        .collect(),
                ]))
            }
            ("dual", [g]) => {
                let (m, r) = matrix_over(g, f)?;
                let d = dual(&m, &r)?;
                if d.is_empty() {
                    return Err("dual: the code is the whole space, so its dual is zero".into());
                }
                self.note(format!(
                    "The rows span the dual code: every vector whose dot product with each row of G is 0 (dimension {} = {} - rank(G)).",
                    d.len(),
                    m[0].len()
                ));
                Ok(fmat::expr(&d))
            }
            ("circulant", [x]) => {
                let row: Vec<Expr> = match x {
                    Expr::Matrix(m) if m.len() == 1 => m[0].clone(),
                    Expr::Matrix(m) if m.iter().all(|r| r.len() == 1) => {
                        m.iter().map(|r| r[0].clone()).collect()
                    }
                    _ => match crate::lang::as_list(x) {
                        Some(l) => l.to_vec(),
                        None => {
                            return Err(
                                "circulant(v) takes a vector, such as circulant([1 1 0 1])".into(),
                            );
                        }
                    },
                };
                let n = row.len();
                Ok(Expr::Matrix(
                    (0..n)
                        .map(|i| (0..n).map(|j| row[(j + n - i) % n].clone()).collect())
                        .collect(),
                ))
            }
            _ => Err(format!(
                "usage: {}(G) with G a generator matrix over gf(q){}",
                f,
                if f == "circulant" {
                    "; circulant(v) takes a vector"
                } else {
                    ""
                }
            )),
        }
    }
}
