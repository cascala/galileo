//! Quantum commands: ket, bra, braket, expect, normalize, density, ptrace,
//! comm, acomm, pauli, spin, destroy, create, gate, cg, threej, sixj, ylm,
//! hydrogen. The math is in `quantum.rs`.

use crate::build::*;
use crate::calc::simplify;
use crate::eval::{R, Session};
use crate::expr::Expr;
use crate::linalg::{Mat, dims, matmul};
use crate::parser::Node;
use crate::print::show;
use crate::quantum as q;

fn m(x: Mat) -> Expr {
    Expr::Matrix(x)
}

/// The one entry of a 1x1 product
fn scalar(x: Mat) -> Expr {
    simplify(&x[0][0])
}

impl Session {
    pub(crate) fn quantum_call(&mut self, f: &str, args: &[Node]) -> Option<R<Expr>> {
        let r = match f {
            "ket" | "bra" => self.ket(f == "bra", args),
            "braket" => self.braket(args),
            "expect" => self.expect(args),
            "normalize" => self.normalize(args),
            "density" => self.density(args),
            "ptrace" => self.ptrace(args),
            "comm" | "acomm" => self.comm(f, args),
            "pauli" => self.pauli(args),
            "spin" => self.spin(args),
            "destroy" | "create" => self.ladder(f, args),
            "gate" => self.gate(args),
            "cg" => self.cg(args),
            "threej" => self.threej(args),
            "sixj" => self.sixj(args),
            "ylm" => self.ylm(args),
            "hydrogen" => self.hydrogen(args),
            _ => return None,
        };
        Some(r)
    }

    /// A whole number in [lo, hi]
    fn whole(&mut self, n: &Node, what: &str, lo: i128, hi: i128) -> R<i128> {
        let v = self.eval(n)?;
        v.num()
            .filter(|x| x.is_exact() && x.is_integer())
            .and_then(|x| x.as_int())
            .filter(|x| (lo..=hi).contains(x))
            .ok_or_else(|| format!("{} must be a whole number from {} to {}", what, lo, hi))
    }

    fn text_arg(&mut self, n: &Node) -> R<Option<String>> {
        Ok(match n {
            Node::Str(s) => Some(s.clone()),
            _ => match self.eval(n)? {
                Expr::Str(s) => Some(s.to_string()),
                _ => None,
            },
        })
    }

    fn vector_arg(&mut self, n: &Node, f: &str) -> R<Mat> {
        let v = self.matrix_arg(n, f)?;
        let (r, c) = dims(&v);
        if c == 1 {
            Ok(v)
        } else if r == 1 {
            Ok(crate::linalg::transpose(&v))
        } else {
            Err(format!(
                "{}: a state is a column vector (a ket); use density(psi) for a density matrix",
                f
            ))
        }
    }

    fn ket(&mut self, bra: bool, args: &[Node]) -> R<Expr> {
        let name = if bra { "bra" } else { "ket" };
        let usage = format!(
            "usage: {0}(k, d) for basis state k (0 to d - 1) of d levels, or {0}(\"01+\") for qubits",
            name
        );
        let v = match args {
            [s] => match self.text_arg(s)? {
                Some(t) => q::ket_string(&t)?,
                None => return Err(usage),
            },
            [k, d] => {
                let d = self.whole(d, &format!("{}(k, d): d", name), 1, 1 << 20)?;
                let k = self.whole(k, &format!("{}(k, d): k", name), 0, d - 1)?;
                q::basis(k as usize, d as usize)
            }
            _ => return Err(usage),
        };
        let n = v.len();
        if bra {
            self.note(format!("A bra is the conjugate transpose of the ket: a row of {} entries. bra * ket is their inner product, a number; ket * bra is an operator (a {}x{} matrix).", n, n, n));
            Ok(m(q::dagger(&v)))
        } else {
            self.note(format!("A ket is a column vector of {} amplitudes. Qubit strings multiply out with kron: ket(\"01\") = kron(ket(\"0\"), ket(\"1\")); ket(\"+\") = (|0> + |1>)/sqrt(2). psi' is the bra.", n));
            Ok(m(v))
        }
    }

    fn braket(&mut self, args: &[Node]) -> R<Expr> {
        let (a, b) =
            match args {
                [a, b] => (self.vector_arg(a, "braket")?, self.vector_arg(b, "braket")?),
                [a, op, b] => {
                    let a = self.vector_arg(a, "braket")?;
                    let op = self.matrix_arg(op, "braket")?;
                    let b = self.vector_arg(b, "braket")?;
                    (a, matmul(&op, &b)?)
                }
                _ => return Err(
                    "usage: braket(phi, psi) = phi' * psi, or braket(phi, A, psi) = phi' * A * psi"
                        .into(),
                ),
            };
        self.note("<phi|psi> = phi' * psi: the conjugated entries of phi times those of psi, added up. |<phi|psi>|^2 is the probability of finding the state psi in the (normalized) state phi.");
        Ok(scalar(matmul(&q::dagger(&a), &b)?))
    }

    fn expect(&mut self, args: &[Node]) -> R<Expr> {
        let [a, s] = args else {
            return Err(
                "usage: expect(A, psi) for a ket psi, or expect(A, rho) for a density matrix"
                    .into(),
            );
        };
        let op = self.matrix_arg(a, "expect")?;
        let st = self.matrix_arg(s, "expect")?;
        let (r, c) = dims(&st);
        if r == c && r > 1 {
            let p = matmul(&op, &st)?;
            self.note("<A> = trace(A * rho) for a density matrix rho: the average of many measurements of A.");
            return Ok(simplify(&add((0..r).map(|i| p[i][i].clone()).collect())));
        }
        let psi = self.vector_arg(s, "expect")?;
        let num = scalar(matmul(&q::dagger(&psi), &matmul(&op, &psi)?)?);
        let den = scalar(matmul(&q::dagger(&psi), &psi)?);
        self.note("<A> = psi' * A * psi / (psi' * psi): the average of many measurements of A in the state psi (real when A is Hermitian).");
        Ok(simplify(&div(num, den)))
    }

    fn normalize(&mut self, args: &[Node]) -> R<Expr> {
        let [v] = args else {
            return Err("usage: normalize(psi)".into());
        };
        let v = self.matrix_arg(v, "normalize")?;
        let flat: Vec<Expr> = v.iter().flatten().cloned().collect();
        let n2 = simplify(&add(flat
            .iter()
            .map(|x| mul2(crate::eval::conj_expr(x), x.clone()))
            .collect()));
        if n2.is_zero() {
            return Err("normalize: the zero vector has no direction".into());
        }
        let n = simplify(&sqrt(n2.clone()));
        // 1/length, with no root left in a denominator when the length is a root of a fraction
        let inv = match n2.num().filter(|x| x.is_exact()) {
            Some(x) => q::root(&crate::num::Number::one().div(x).unwrap()),
            None => div(Expr::one(), n.clone()),
        };
        self.note(format!("Divided by the length sqrt(psi' * psi) = {}, so the probabilities |amplitude|^2 add up to 1.", show(&n)));
        Ok(m(q::mat_simplify(
            v.into_iter()
                .map(|r| r.into_iter().map(|x| mul2(x, inv.clone())).collect())
                .collect(),
        )))
    }

    fn density(&mut self, args: &[Node]) -> R<Expr> {
        let [v] = args else {
            return Err("usage: density(psi), the density matrix psi * psi' / (psi' * psi)".into());
        };
        let psi = self.vector_arg(v, "density")?;
        let den = scalar(matmul(&q::dagger(&psi), &psi)?);
        let outer = matmul(&psi, &q::dagger(&psi))?;
        self.note("The density matrix rho = |psi><psi| of a pure state: trace 1, rho^2 = rho. Mixtures are sums p1*rho1 + p2*rho2 with p1 + p2 = 1.");
        Ok(m(q::mat_simplify(
            outer
                .into_iter()
                .map(|r| r.into_iter().map(|x| div(x, den.clone())).collect())
                .collect(),
        )))
    }

    fn ptrace(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: ptrace(rho, k) traces out qubit k (counted from 1); ptrace(rho, [1 3], [2 2 3]) traces out subsystems 1 and 3 of sizes 2, 2, 3";
        let (rho, out, ds) = match args {
            [r, k] => (r, k, None),
            [r, k, d] => (r, k, Some(d)),
            _ => return Err(usage.into()),
        };
        let mut rho = self.matrix_arg(rho, "ptrace")?;
        if dims(&rho).1 == 1 {
            // a ket: its density matrix
            rho = q::mat_simplify(matmul(&rho, &q::dagger(&rho))?);
        }
        let n = rho.len();
        let ints = |e: Expr, what: &str| -> R<Vec<usize>> {
            let v: Vec<Expr> = match e {
                Expr::Matrix(x) => x.into_iter().flatten().collect(),
                x => vec![x],
            };
            v.iter()
                .map(|x| {
                    x.num()
                        .filter(|y| y.is_exact() && y.is_integer() && !y.is_negative())
                        .and_then(|y| y.as_int())
                        .map(|y| y as usize)
                        .ok_or_else(|| format!("ptrace: {} must be whole numbers", what))
                })
                .collect()
        };
        let dims_v: Vec<usize> = match ds {
            Some(d) => {
                let e = self.eval(d)?;
                ints(e, "the subsystem sizes")?
            }
            None => {
                if !n.is_power_of_two() || n < 2 {
                    return Err(format!(
                        "ptrace: a {}x{} matrix is not a register of qubits; give the subsystem sizes as a third argument",
                        n, n
                    ));
                }
                vec![2; n.trailing_zeros() as usize]
            }
        };
        if dims_v.iter().any(|d| *d == 0) {
            return Err("ptrace: subsystem sizes must be positive".into());
        }
        let ke = self.eval(out)?;
        let ks = ints(ke, "the subsystems")?;
        if ks.iter().any(|k| *k == 0 || *k > dims_v.len()) {
            return Err(format!(
                "ptrace: the subsystems are numbered 1 to {}",
                dims_v.len()
            ));
        }
        let ks0: Vec<usize> = ks.iter().map(|k| k - 1).collect();
        let r = q::ptrace(&rho, &dims_v, &ks0)?;
        self.note(format!(
            "The partial trace sums over the states of subsystem{} {}, leaving the density matrix of the rest ({}x{}). A mixed result (rho^2 ≠ rho) from a pure state means the parts were entangled.",
            if ks.len() == 1 { "" } else { "s" },
            ks.iter().map(|k| k.to_string()).collect::<Vec<_>>().join(", "),
            r.len(),
            r.len()
        ));
        Ok(m(r))
    }

    fn comm(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        let [a, b] = args else {
            return Err(format!("usage: {}(A, B)", f));
        };
        let a = self.matrix_arg(a, f)?;
        let b = self.matrix_arg(b, f)?;
        if f == "comm" {
            self.note("[A, B] = A*B - B*A. It is 0 exactly when A and B commute, so both can be measured sharply at once.");
            Ok(m(q::commutator(&a, &b, -1)?))
        } else {
            self.note("{A, B} = A*B + B*A, the anticommutator.");
            Ok(m(q::commutator(&a, &b, 1)?))
        }
    }

    fn pauli(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: pauli(\"x\"), pauli(\"y\"), pauli(\"z\") or pauli(k) for k = 1, 2, 3 (pauli(0) is the identity)";
        let [a] = args else { return Err(usage.into()) };
        let axis = match a {
            Node::Str(s) => Some(s.clone()),
            Node::Ident(s) if !self.vars.contains_key(s.as_str()) => Some(s.clone()),
            _ => None,
        };
        let k = match axis.as_deref() {
            Some("x") => 1,
            Some("y") => 2,
            Some("z") => 3,
            Some(_) if matches!(a, Node::Str(_)) => return Err(usage.into()),
            _ => self.whole(a, "pauli(k): k", 0, 3)? as usize,
        };
        self.note("The Pauli matrices are Hermitian, square to the identity and satisfy sigma_x*sigma_y = i*sigma_z (and cyclic). The spin-1/2 operators are S = sigma/2 in units of ħ.");
        Ok(m(q::pauli(k)))
    }

    fn spin(&mut self, args: &[Node]) -> R<Expr> {
        let [s] = args else {
            return Err(
                "usage: S = spin(s) for s = 1/2, 1, 3/2, ...; then S.x, S.y, S.z, S.plus, S.minus"
                    .into(),
            );
        };
        let sv = self.eval(s)?;
        let n2 = q::twice(&sv, "spin(s): s")?;
        if !(1..=200).contains(&n2) {
            return Err("spin(s): s must be from 1/2 to 100".into());
        }
        let (sx, sy, sz, sp, sm) = q::spin(n2);
        let d = n2 + 1;
        self.note(format!(
            "Spin {} in units of ħ, on the {} states m = {}, ..., {} (top to bottom). S.x, S.y, S.z satisfy [S.x, S.y] = i S.z; S.plus and S.minus raise and lower m by 1; S.x^2 + S.y^2 + S.z^2 = s(s + 1) = {}.",
            show(&sv),
            d,
            show(&sv),
            show(&simplify(&neg(sv.clone()))),
            show(&simplify(&mul2(sv.clone(), add2(sv.clone(), Expr::one()))))
        ));
        Ok(crate::lang::record(vec![
            ("x".into(), m(sx)),
            ("y".into(), m(sy)),
            ("z".into(), m(sz)),
            ("plus".into(), m(sp)),
            ("minus".into(), m(sm)),
        ]))
    }

    fn ladder(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        let [n] = args else {
            return Err(format!(
                "usage: {}(n), on the lowest n levels of the oscillator",
                f
            ));
        };
        let n = self.whole(n, &format!("{}(n): n", f), 1, 1000)? as usize;
        let a = q::destroy(n);
        self.note(format!(
            "The harmonic-oscillator {} operator on the levels 0 to {}: a|k> = sqrt(k)|k-1> and a'|k> = sqrt(k+1)|k+1>. a'*a is the number operator diag(0, 1, ..., {}); a*a' - a'*a is the identity except in the last level, where the cut-off shows.",
            if f == "destroy" { "lowering" } else { "raising" },
            n - 1,
            n - 1
        ));
        Ok(m(if f == "destroy" {
            a
        } else {
            crate::linalg::transpose(&a)
        }))
    }

    fn gate(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: gate(\"h\"), gate(\"cnot\"), gate(\"rx\", theta), ...";
        let (name, angle) = match args {
            [n] => (n, None),
            [n, a] => (n, Some(a)),
            _ => return Err(usage.into()),
        };
        let name = self
            .text_arg(name)?
            .ok_or_else(|| usage.to_string())?
            .to_lowercase();
        let angle = match angle {
            Some(a) => Some(self.eval(a)?),
            None => None,
        };
        let g = q::gate(&name, angle)?;
        let qubits = if g.len() == 4 {
            "two qubits"
        } else {
            "one qubit"
        };
        self.note(format!("A unitary matrix on {} (U' * U = I). Gates act on kets by multiplication, gate * psi; on one qubit of several, kron it with identities: kron(gate(\"h\"), eye(2)).", qubits));
        Ok(m(g))
    }

    /// whole or half-whole arguments, doubled
    fn doubled(&mut self, args: &[Node], usage: &str, n: usize) -> R<Vec<i128>> {
        if args.len() != n {
            return Err(usage.into());
        }
        let mut v = vec![];
        for a in args {
            let e = self.eval(a)?;
            v.push(q::twice(&e, "each argument")?);
        }
        if v.iter().any(|x| x.abs() > 400) {
            return Err("angular momenta up to 200 only".into());
        }
        Ok(v)
    }

    fn cg(&mut self, args: &[Node]) -> R<Expr> {
        let v = self.doubled(
            args,
            "usage: cg(j1, m1, j2, m2, J, M), the Clebsch-Gordan coefficient <j1 m1; j2 m2 | J M>",
            6,
        )?;
        if v[0] < 0 || v[2] < 0 || v[4] < 0 {
            return Err("cg: j1, j2 and J can't be negative".into());
        }
        self.note("The Clebsch-Gordan coefficient is the amplitude of |j1 m1>|j2 m2> in the state |J M> of total angular momentum. It is 0 unless m1 + m2 = M and |j1 - j2| <= J <= j1 + j2.");
        Ok(q::clebsch(v[0], v[1], v[2], v[3], v[4], v[5]))
    }

    fn threej(&mut self, args: &[Node]) -> R<Expr> {
        let v = self.doubled(
            args,
            "usage: threej(j1, j2, j3, m1, m2, m3), the Wigner 3j symbol",
            6,
        )?;
        if v[..3].iter().any(|x| *x < 0) {
            return Err("threej: j1, j2 and j3 can't be negative".into());
        }
        self.note("The Wigner 3j symbol is the Clebsch-Gordan coefficient in symmetric form: (j1 j2 j3; m1 m2 m3) = (-1)^(j1 - j2 - m3) <j1 m1; j2 m2 | j3 -m3> / sqrt(2 j3 + 1). It is 0 unless m1 + m2 + m3 = 0.");
        Ok(q::threej(v[0], v[1], v[2], v[3], v[4], v[5]))
    }

    fn sixj(&mut self, args: &[Node]) -> R<Expr> {
        let v = self.doubled(
            args,
            "usage: sixj(j1, j2, j3, j4, j5, j6), the Wigner 6j symbol {j1 j2 j3; j4 j5 j6}",
            6,
        )?;
        if v.iter().any(|x| *x < 0) {
            return Err("sixj: the arguments can't be negative".into());
        }
        self.note("The Wigner 6j symbol {j1 j2 j3; j4 j5 j6} relates the ways of coupling three angular momenta (Racah's formula). It is 0 unless (j1 j2 j3), (j1 j5 j6), (j4 j2 j6) and (j4 j5 j3) each satisfy the triangle rule.");
        Ok(q::sixj([v[0], v[1], v[2], v[3], v[4], v[5]]))
    }

    fn ylm(&mut self, args: &[Node]) -> R<Expr> {
        let usage = "usage: ylm(l, m, theta, phi), the spherical harmonic Y_l^m";
        let [l, mm, th, ph] = args else {
            return Err(usage.into());
        };
        let l = self.whole(l, "ylm: l", 0, 60)?;
        let mv = self.whole(mm, "ylm: m", -l, l)?;
        let th = self.eval(th)?;
        let ph = self.eval(ph)?;
        self.note(format!(
            "Y_l^m(θ, φ) = (-1)^m sqrt((2l+1)/(4π) (l-m)!/(l+m)!) P_l^m(cos θ) e^(i m φ), with θ from the z axis and φ around it. They are orthonormal on the sphere and are the angular parts of the states of angular momentum l(l+1)ħ² and L_z = mħ (here l = {}, m = {}).",
            l, mv
        ));
        Ok(q::ylm(l as usize, mv, &th, &ph))
    }

    fn hydrogen(&mut self, args: &[Node]) -> R<Expr> {
        let usage =
            "usage: hydrogen(n, l, m) in r, theta, phi, or hydrogen(n, l, m, [r theta phi])";
        let (n, l, mm, vars) = match args {
            [n, l, mm] => (n, l, mm, None),
            [n, l, mm, v] => (n, l, mm, Some(v)),
            _ => return Err(usage.into()),
        };
        let n = self.whole(n, "hydrogen: n", 1, 30)?;
        let l = self.whole(l, "hydrogen: l", 0, n - 1)?;
        let mv = self.whole(mm, "hydrogen: m", -l, l)?;
        let names = match vars {
            Some(v) => crate::commands::names(v, "hydrogen: the variables")?,
            None => vec!["r".into(), "theta".into(), "phi".into()],
        };
        if names.len() != 3 {
            return Err(usage.into());
        }
        let s = |k: usize| Expr::sym(&names[k]);
        self.note(format!(
            "The hydrogen state ψ_nlm = R_nl(r) Y_l^m(θ, φ) with r in Bohr radii, energy -1/(2n²) hartree = -13.6 eV/n² = {} eV. It has {} radial node{} and is normalized: ∫|ψ|² r² sin θ dr dθ dφ = 1.",
            crate::num::fmt_float(-13.605693122994 / (n * n) as f64),
            n - l - 1,
            if n - l - 1 == 1 { "" } else { "s" }
        ));
        Ok(q::hydrogen(n as usize, l as usize, mv, &s(0), &s(1), &s(2)))
    }
}
