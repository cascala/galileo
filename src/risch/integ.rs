//! The transcendental Risch algorithm: Hermite reduction, the residue criterion
//! (Rothstein-Trager), the polynomial parts for logarithms and exponentials, and
//! the Risch differential equation Dy + f y = g. The steps follow Bronstein,
//! "Symbolic Integration I", chapters 5 and 6.

use super::field::*;
use super::tower::*;
use crate::num::Number;
use std::collections::BTreeMap;

type Laurent = BTreeMap<i64, F>;

fn lau_add(l: &mut Laurent, k: i64, c: F) {
    if c.is_zero() {
        return;
    }
    let e = l.entry(k).or_insert_with(F::zero);
    *e = add(e, &c);
    if e.is_zero() {
        l.remove(&k);
    }
}

fn ppow(p: &[F], k: usize) -> P {
    let mut r = vec![F::one()];
    for _ in 0..k {
        r = pmul(&r, p);
    }
    r
}

fn rat_g(n: i64, d: i64) -> F {
    F::C(G::rat(Number::rat(n as i128, d as i128).unwrap()))
}

impl Tower {
    fn kind(&self, l: usize) -> &Kind {
        &self.lv[l].kind
    }

    /// an element that is a Laurent polynomial in level lv
    fn as_laurent(&self, a: &F, lv: usize) -> Result<Laurent, Unk> {
        let (n, d) = a.frac(lv);
        let k = d.iter().take_while(|c| c.is_zero()).count();
        if d.len() != k + 1 {
            return Err(Unk);
        }
        let mut l = Laurent::new();
        for (i, c) in n.iter().enumerate() {
            lau_add(&mut l, i as i64 - k as i64, c.clone());
        }
        Ok(l)
    }

    pub fn integrate(&self, f: &F) -> R3<Anti> {
        self.tick(10)?;
        if f.is_zero() {
            return Ok(Some(Anti::zero()));
        }
        let l = match f.level() {
            Some(l) if l >= self.x => l,
            _ => {
                return Ok(Some(Anti {
                    g: mul(f, &F::var(self.x)),
                    logs: vec![],
                }));
            }
        };
        let (a, d) = f.frac(l);
        let exp = matches!(self.kind(l), Kind::Exp(_));
        let mut lau = Laurent::new();
        let (an, dn) = if exp {
            let m = d.iter().take_while(|c| c.is_zero()).count();
            let dn: P = d[m..].to_vec();
            let (q, r) = pdivrem(&a, &d);
            for (i, c) in q.iter().enumerate() {
                lau_add(&mut lau, i as i64, c.clone());
            }
            if m == 0 {
                (r, dn)
            } else {
                let (s, w) = pdioph(&dn, &monomial(F::one(), m), &r).ok_or(Unk)?;
                for (i, c) in s.iter().enumerate() {
                    lau_add(&mut lau, i as i64 - m as i64, c.clone());
                }
                (w, dn)
            }
        } else {
            let (q, r) = pdivrem(&a, &d);
            for (i, c) in q.iter().enumerate() {
                lau_add(&mut lau, i as i64, c.clone());
            }
            (r, d)
        };
        let mut out = Anti::zero();
        if !an.is_empty() && deg(&dn) >= 1 {
            let (g, ah, dh, q) = self.hermite(&an, &dn, l)?;
            out.g = g;
            for (i, c) in q.iter().enumerate() {
                lau_add(&mut lau, i as i64, c.clone());
            }
            let Some((logs, rem)) = self.residue_reduce(&ah, &dh, l)? else {
                return Ok(None);
            };
            out.logs = logs;
            for (k, c) in self.as_laurent(&rem, l)? {
                lau_add(&mut lau, k, c);
            }
        }
        let rest = match self.kind(l) {
            Kind::X => {
                let mut g = F::zero();
                for (k, c) in &lau {
                    if *k < 0 {
                        return Err(Unk);
                    }
                    g = add(
                        &g,
                        &mul(&mul(c, &rat_g(1, k + 1)), &powi(&F::var(l), k + 1)),
                    );
                }
                Some(Anti { g, logs: vec![] })
            }
            Kind::Log(_) => self.prim_poly(&lau, l)?,
            Kind::Exp(_) => self.exp_poly(&lau, l)?,
            Kind::Param => return Err(Unk),
        };
        Ok(rest.map(|r| out.plus(r)))
    }

    /// a/d = Dg + ah/dh + q with dh square-free (d normal)
    fn hermite(&self, a: &P, d: &P, l: usize) -> Result<(F, P, P, P), Unk> {
        let sq = squarefree(d);
        let mut a = a.clone();
        let mut dd = monic(d);
        a = pscale(&a, &inv(&lc(d)));
        let mut g = F::zero();
        for (idx, v) in sq.iter().enumerate() {
            let i = idx + 1;
            if i < 2 || deg(v) <= 0 {
                continue;
            }
            self.tick(5)?;
            let u = pquo(&dd, &ppow(v, i));
            let dv = self.dp(v, l);
            for j in (1..i).rev() {
                let rhs = pscale(&a, &rat_g(-1, j as i64));
                let (b, c) = pdioph(&pmul(&u, &dv), v, &rhs).ok_or(Unk)?;
                g = add(&g, &frac(b.clone(), ppow(v, j), l));
                a = psub(
                    &pscale(&c, &F::int(-(j as i128))),
                    &pmul(&u, &self.dp(&b, l)),
                );
            }
            dd = pmul(&u, v);
        }
        let (q, r) = pdivrem(&a, &dd);
        Ok((g, r, dd, q))
    }

    /// the polynomial R(z) = res_t(d, a - z Dd), by interpolation in z
    fn rt_resultant(&self, a: &P, d: &P, l: usize) -> Result<P, Unk> {
        let dd = self.dp(d, l);
        let n = deg(d).max(0) as usize;
        let mut xs = vec![];
        let mut ys = vec![];
        for k in 0..=n {
            self.tick(3)?;
            let z = F::int(k as i128);
            ys.push(resultant(d, &psub(a, &pscale(&dd, &z))));
            xs.push(z);
        }
        Ok(interpolate(&xs, &ys))
    }

    /// the log part of a simple a/d: (sum of c log S, a/d - sum c DS/S);
    /// Ok(None) when a residue is not constant (no elementary integral)
    fn residue_reduce(&self, a: &P, d: &P, l: usize) -> R3<(Vec<(F, F)>, F)> {
        if a.is_empty() || deg(d) <= 0 {
            return Ok(Some((vec![], F::zero())));
        }
        let r = self.rt_resultant(a, d, l)?;
        if r.is_empty() {
            return Err(Unk);
        }
        let r = monic(&r);
        if r.iter().any(|c| !self.d(c).is_zero()) {
            return Ok(None);
        }
        let roots = self.const_roots(&r)?;
        let dd = self.dp(d, l);
        let mut logs = vec![];
        let mut rem = frac(a.clone(), d.clone(), l);
        for al in roots {
            let s = pgcd(d, &psub(a, &pscale(&dd, &al)));
            if deg(&s) >= 1 {
                let ds = self.dp(&s, l);
                rem = sub(&rem, &mul(&al, &frac(ds, s.clone(), l)));
                logs.push((al, F::from_poly(&s, l)));
            }
        }
        Ok(Some((logs, rem)))
    }

    /// the distinct roots of a polynomial with constant coefficients, all of
    /// them in the constant field; Err when some root lies outside it
    pub fn const_roots(&self, r: &P) -> Result<Vec<F>, Unk> {
        let mut out = vec![];
        for f in squarefree(r) {
            if deg(&f) <= 0 {
                continue;
            }
            if deg(&f) == 1 {
                out.push(neg(&div(&f[0], &f[1])));
                continue;
            }
            if f.iter().any(|c| c.as_g().is_none()) {
                return Err(Unk);
            }
            let cs: Vec<C> = f.iter().map(|c| c.as_g().unwrap().to_c()).collect();
            let mut found = 0;
            for z in croots(&cs) {
                let (Some(re), Some(im)) = (rationalize(z.re), rationalize(z.im)) else {
                    continue;
                };
                let g = F::C(G::new(re, im));
                if peval(&f, &g).is_zero() && !out.contains(&g) {
                    out.push(g);
                    found += 1;
                }
            }
            if found != deg(&f) {
                return Err(Unk);
            }
        }
        Ok(out)
    }

    /// integral of a polynomial in a logarithm t = level l
    fn prim_poly(&self, lau: &Laurent, l: usize) -> R3<Anti> {
        let mut p: P = vec![];
        for (k, c) in lau {
            if *k < 0 {
                return Err(Unk);
            }
            p = padd(&p, &monomial(c.clone(), *k as usize));
        }
        let mut q = F::zero();
        while deg(&p) > 0 {
            self.tick(5)?;
            let m = deg(&p);
            let a = lc(&p);
            // a = Db + c Dt with b below t and c constant
            let Some(anti) = self.integrate(&a)? else {
                return Ok(None);
            };
            let Some((extra, c)) = self.logs_in_field(&anti.logs, l, Some(l))? else {
                return Ok(None);
            };
            let b = add(&anti.g, &extra);
            let t = F::var(l);
            let q0 = add(
                &mul(&mul(&c, &rat_g(1, m + 1)), &powi(&t, m + 1)),
                &mul(&b, &powi(&t, m)),
            );
            q = add(&q, &q0);
            let dq = self.d(&q0).poly(l).ok_or(Unk)?;
            let np = psub(&p, &dq);
            if deg(&np) >= m {
                return Err(Unk);
            }
            p = np;
        }
        let p0 = p.first().cloned().unwrap_or_else(F::zero);
        let Some(rest) = self.integrate(&p0)? else {
            return Ok(None);
        };
        Ok(Some(Anti { g: q, logs: vec![] }.plus(rest)))
    }

    /// integral of a Laurent polynomial in an exponential t = level l
    fn exp_poly(&self, lau: &Laurent, l: usize) -> R3<Anti> {
        let du = self.d(self.exp_arg(l).unwrap());
        let t = F::var(l);
        let mut g = F::zero();
        let mut p0 = F::zero();
        for (j, pj) in lau {
            if *j == 0 {
                p0 = pj.clone();
                continue;
            }
            let Some(q) = self.rde(&mul(&F::int(*j as i128), &du), pj)? else {
                return Ok(None);
            };
            g = add(&g, &mul(&q, &powi(&t, *j)));
        }
        let Some(rest) = self.integrate(&p0)? else {
            return Ok(None);
        };
        Ok(Some(Anti { g, logs: vec![] }.plus(rest)))
    }

    /// the integral as an element of the tower up to `top` (no new logarithms)
    pub fn integrate_in_field(&self, c: &F, top: usize) -> R3<F> {
        let Some(anti) = self.integrate(c)? else {
            return Ok(None);
        };
        let Some((e, _)) = self.logs_in_field(&anti.logs, top, None)? else {
            return Ok(None);
        };
        Ok(Some(add(&anti.g, &e)))
    }

    fn split_special(&self, d: &P, l: usize) -> (P, usize) {
        if matches!(self.kind(l), Kind::Exp(_)) {
            let m = d.iter().take_while(|c| c.is_zero()).count();
            (d[m..].to_vec(), m)
        } else {
            (d.clone(), 0)
        }
    }

    /// Dy + f y = g with y in the tower; Ok(None) when there is no solution
    pub fn rde(&self, f: &F, g: &F) -> R3<F> {
        self.tick(10)?;
        if g.is_zero() {
            return Ok(Some(F::zero()));
        }
        let l = f.level().max(g.level()).unwrap_or(self.x).max(self.x);
        if l < self.x {
            return Err(Unk);
        }
        // weak normalization: y = z / qw
        let (qw, f1) = self.weak_normalizer(f, l)?;
        let g1 = mul(g, &F::from_poly(&qw, l));
        // normal denominator
        let (_, fd) = f1.frac(l);
        let (_, gd) = g1.frac(l);
        let (dn, _) = self.split_special(&fd, l);
        let (en, _) = self.split_special(&gd, l);
        let p = pgcd(&dn, &en);
        let h = pquo(&pgcd(&en, &pdiff(&en)), &pgcd(&p, &pdiff(&p)));
        if !prem(&pmul(&dn, &pmul(&h, &h)), &en).is_empty() {
            return Ok(None);
        }
        let a = pmul(&dn, &h);
        let ae = F::from_poly(&a, l);
        let b = sub(
            &mul(&ae, &f1),
            &F::from_poly(&pmul(&dn, &self.dp(&h, l)), l),
        );
        let c = mul(&mul(&ae, &F::from_poly(&h, l)), &g1);
        let (aa, bb, cc, hs) = if matches!(self.kind(l), Kind::Exp(_)) {
            match self.special_denom(&a, &b, &c, l)? {
                Some(x) => x,
                None => return Ok(None),
            }
        } else {
            (a, b.poly(l).ok_or(Unk)?, c.poly(l).ok_or(Unk)?, F::one())
        };
        let n = self.bound_degree(&aa, &bb, &cc, l)?;
        let Some((b2, c2, m, alpha, beta)) = self.spde(aa, bb, cc, n, l)? else {
            return Ok(None);
        };
        let s = if c2.is_empty() {
            vec![]
        } else {
            match self.poly_rde(&b2, &c2, m, l)? {
                Some(s) => s,
                None => return Ok(None),
            }
        };
        let s = padd(&pmul(&alpha, &s), &beta);
        let y = div(
            &F::from_poly(&s, l),
            &mul(&mul(&F::from_poly(&h, l), &hs), &F::from_poly(&qw, l)),
        );
        Ok(Some(y))
    }

    /// q with f - Dq/q weakly normalized
    fn weak_normalizer(&self, f: &F, l: usize) -> Result<(P, F), Unk> {
        let one = vec![F::one()];
        if f.is_zero() {
            return Ok((one, f.clone()));
        }
        let (a, d) = f.frac(l);
        let (dn, _) = self.split_special(&d, l);
        if deg(&dn) <= 0 {
            return Ok((one, f.clone()));
        }
        let g = pgcd(&dn, &pdiff(&dn));
        let dstar = pquo(&dn, &g);
        let d1 = pquo(&dstar, &pgcd(&dstar, &g));
        if deg(&d1) <= 0 {
            return Ok((one, f.clone()));
        }
        let (a1, _) = pdioph(&pquo(&d, &d1), &d1, &a).ok_or(Unk)?;
        let dd1 = self.dp(&d1, l);
        let r = self.rt_resultant(&a1, &d1, l)?;
        if r.is_empty() {
            return Err(Unk);
        }
        // positive integer roots of r: candidates from a numeric probe, checked exactly
        let vals = self.probe(1);
        let cs: Vec<C> = r.iter().map(|c| ceval(c, &vals)).collect();
        let mut q = one.clone();
        let mut seen = vec![];
        for z in croots(&cs) {
            let n = z.re.round();
            if !(1.0..=1e6).contains(&n) || (z.re - n).abs() > 1e-6 * n || z.im.abs() > 1e-6 * n {
                continue;
            }
            let n = n as i64;
            if seen.contains(&n) {
                continue;
            }
            seen.push(n);
            let gg = pgcd(&psub(&a1, &pscale(&dd1, &F::int(n as i128))), &d1);
            if deg(&gg) >= 1 {
                q = pmul(&q, &ppow(&gg, n as usize));
            }
        }
        if deg(&q) <= 0 {
            return Ok((one, f.clone()));
        }
        let qe = F::from_poly(&q, l);
        Ok((q, sub(f, &div(&self.d(&qe), &qe))))
    }

    fn order_at_t(&self, a: &F, l: usize) -> i64 {
        let (n, d) = a.frac(l);
        let on = n.iter().take_while(|c| c.is_zero()).count() as i64;
        let od = d.iter().take_while(|c| c.is_zero()).count() as i64;
        on - od
    }

    /// the special part of the denominator for an exponential t
    #[allow(clippy::type_complexity)]
    fn special_denom(&self, a: &P, b: &F, c: &F, l: usize) -> R3<(P, P, P, F)> {
        let nb = if b.is_zero() {
            0
        } else {
            self.order_at_t(b, l)
        };
        let nc = self.order_at_t(c, l);
        let mut n = 0.min(nc - 0.min(nb));
        let du = self.d(self.exp_arg(l).unwrap());
        if nb == 0 && !b.is_zero() {
            let (bn, bd) = b.frac(l);
            let b0 = div(&bn[0], &bd[0]);
            let alpha = neg(&div(&b0, &a[0]));
            if let Some((_, m)) = self.log_deriv(&alpha, l - 1, Some(l))? {
                n = n.min(m);
            }
        }
        let nn = 0.max(-nb).max(n - nc);
        let t = F::var(l);
        let tn = powi(&t, nn);
        let ae = F::from_poly(a, l);
        let aa = pmul(a, &monomial(F::one(), nn as usize));
        let bb = mul(&add(b, &mul(&mul(&F::int(n as i128), &ae), &du)), &tn);
        let cc = mul(c, &powi(&t, nn - n));
        let bb = bb.poly(l).ok_or(Unk)?;
        let cc = cc.poly(l).ok_or(Unk)?;
        Ok(Some((aa, bb, cc, powi(&t, -n))))
    }

    /// a bound on the degree of a polynomial solution of a Dq + b q = c
    fn bound_degree(&self, a: &P, b: &P, c: &P, l: usize) -> Result<i64, Unk> {
        let (da, db, dc) = (deg(a), deg(b), deg(c));
        let alpha = neg(&div(&lc(b), &lc(a)));
        match self.kind(l) {
            Kind::X => {
                let mut n = 0.max(dc - db.max(da - 1));
                if db == da - 1 {
                    if let Some(k) = alpha.as_g().and_then(|g| g.as_int()) {
                        n = n.max(k as i64).max(dc - db);
                    }
                }
                Ok(n)
            }
            Kind::Log(_) => {
                let mut n = if db > da {
                    0.max(dc - db)
                } else {
                    0.max(dc - da + 1)
                };
                if db == da - 1 {
                    if let Some(anti) = self.integrate(&alpha)? {
                        if let Some((_, c)) = self.logs_in_field(&anti.logs, l, Some(l))? {
                            if let Some(k) = c.as_g().and_then(|g| g.as_int()) {
                                n = n.max(k as i64);
                            }
                        }
                    }
                } else if db == da {
                    if let Some((z, _)) = self.log_deriv(&alpha, l - 1, None)? {
                        // beta = -lc(a Dz + b z) / (z lc(a))
                        let dz = self.d(&z);
                        let s = padd(&pscale(a, &dz), &pscale(b, &z));
                        let beta = neg(&div(&lc(&s), &mul(&z, &lc(a))));
                        if let Some(anti) = self.integrate(&beta)? {
                            if let Some((_, c)) = self.logs_in_field(&anti.logs, l, Some(l))? {
                                if let Some(k) = c.as_g().and_then(|g| g.as_int()) {
                                    n = n.max(k as i64);
                                }
                            }
                        }
                    }
                }
                Ok(n)
            }
            Kind::Exp(_) => {
                let mut n = 0.max(dc - db.max(da));
                if da == db {
                    if let Some((_, m)) = self.log_deriv(&alpha, l - 1, Some(l))? {
                        n = n.max(m);
                    }
                }
                Ok(n)
            }
            Kind::Param => Err(Unk),
        }
    }

    /// Risch's reduction to Dq + b q = c: the solution is alpha q + beta
    #[allow(clippy::type_complexity)]
    fn spde(&self, mut a: P, mut b: P, mut c: P, mut n: i64, l: usize) -> R3<(P, P, i64, P, P)> {
        let mut alpha = vec![F::one()];
        let mut beta: P = vec![];
        loop {
            self.tick(3)?;
            if c.is_empty() {
                return Ok(Some((vec![], vec![], 0, alpha, beta)));
            }
            if n < 0 {
                return Ok(None);
            }
            let g = pgcd(&a, &b);
            let (cq, cr) = pdivrem(&c, &g);
            if !cr.is_empty() {
                return Ok(None);
            }
            a = pquo(&a, &g);
            b = pquo(&b, &g);
            c = cq;
            if deg(&a) == 0 {
                let ai = inv(&a[0]);
                return Ok(Some((pscale(&b, &ai), pscale(&c, &ai), n, alpha, beta)));
            }
            let (r, z) = pdioph(&b, &a, &c).ok_or(Unk)?;
            b = padd(&b, &self.dp(&a, l));
            c = psub(&z, &self.dp(&r, l));
            n -= deg(&a);
            beta = padd(&beta, &pmul(&alpha, &r));
            alpha = pmul(&alpha, &a);
        }
    }

    /// Dq + b q = c for a polynomial q of degree at most n
    fn poly_rde(&self, b: &P, c: &P, n: i64, l: usize) -> R3<P> {
        let large = match self.kind(l) {
            Kind::X => !b.is_empty(),
            _ => deg(b) > 0,
        };
        if large {
            return self.no_cancel_large(b, c, n, l);
        }
        if b.is_empty() {
            // Dq = c
            let Some(q) = self.integrate_in_field(&F::from_poly(c, l), l)? else {
                return Ok(None);
            };
            let Some(q) = q.poly(l) else {
                return Ok(None);
            };
            // drop a constant term so that the degree is the true one
            return Ok(if deg(&q) <= n.max(0) { Some(q) } else { None });
        }
        let b0 = b[0].clone();
        match self.kind(l) {
            Kind::Log(_) => self.cancel_prim(&b0, c, n, l),
            Kind::Exp(_) => self.cancel_exp(&b0, c, n, l),
            _ => Err(Unk),
        }
    }

    fn no_cancel_large(&self, b: &P, c: &P, mut n: i64, l: usize) -> R3<P> {
        let mut q: P = vec![];
        let mut c = c.clone();
        while !c.is_empty() {
            self.tick(2)?;
            let m = deg(&c) - deg(b);
            if m < 0 || m > n {
                return Ok(None);
            }
            let p = monomial(div(&lc(&c), &lc(b)), m as usize);
            q = padd(&q, &p);
            n = m - 1;
            let nc = psub(&psub(&c, &self.dp(&p, l)), &pmul(b, &p));
            if deg(&nc) >= deg(&c) {
                return Err(Unk);
            }
            c = nc;
        }
        Ok(Some(q))
    }

    fn cancel_prim(&self, b: &F, c: &P, n: i64, l: usize) -> R3<P> {
        if let Some((z, _)) = self.log_deriv(b, l - 1, None)? {
            // b = Dz/z: q = (1/z) integral of z c
            let Some(w) = self.integrate_in_field(&mul(&z, &F::from_poly(c, l)), l)? else {
                return Ok(None);
            };
            let Some(q) = div(&w, &z).poly(l) else {
                return Ok(None);
            };
            return Ok(if deg(&q) <= n { Some(q) } else { None });
        }
        self.cancel_iter(b, c, n, l, &F::zero())
    }

    fn cancel_exp(&self, b: &F, c: &P, n: i64, l: usize) -> R3<P> {
        let du = self.d(self.exp_arg(l).unwrap());
        if let Some((z, m)) = self.log_deriv(b, l - 1, Some(l))? {
            // b = m Du + Dz/z: q = 1/(z t^m) times the integral of c z t^m
            let ztm = mul(&z, &powi(&F::var(l), m));
            let Some(w) = self.integrate_in_field(&mul(&ztm, &F::from_poly(c, l)), l)? else {
                return Ok(None);
            };
            let Some(q) = div(&w, &ztm).poly(l) else {
                return Ok(None);
            };
            return Ok(if deg(&q) <= n { Some(q) } else { None });
        }
        self.cancel_iter(b, c, n, l, &du)
    }

    /// top-down: the coefficient of t^m solves Ds + (b + m eta) s = lc(c) below t
    fn cancel_iter(&self, b: &F, c: &P, mut n: i64, l: usize, eta: &F) -> R3<P> {
        let mut c = c.clone();
        let mut q: P = vec![];
        if n < deg(&c) {
            return Ok(None);
        }
        while !c.is_empty() {
            self.tick(2)?;
            let m = deg(&c);
            if n < m {
                return Ok(None);
            }
            let coef = add(b, &mul(&F::int(m as i128), eta));
            let Some(s) = self.rde(&coef, &lc(&c))? else {
                return Ok(None);
            };
            let stm = monomial(s, m as usize);
            q = padd(&q, &stm);
            n = m - 1;
            let nc = psub(&psub(&c, &pscale(&stm, b)), &self.dp(&stm, l));
            if deg(&nc) >= m {
                return Err(Unk);
            }
            c = nc;
        }
        Ok(Some(q))
    }
}

/// the polynomial through (xs, ys), coefficients from low degree up
fn interpolate(xs: &[F], ys: &[F]) -> P {
    let n = xs.len();
    // Newton divided differences
    let mut c: Vec<F> = ys.to_vec();
    for j in 1..n {
        for i in (j..n).rev() {
            c[i] = div(&sub(&c[i], &c[i - 1]), &sub(&xs[i], &xs[i - j]));
        }
    }
    let mut p: P = vec![];
    for i in (0..n).rev() {
        // p = p (z - x_i) + c_i
        p = padd(&pmul(&p, &[neg(&xs[i]), F::one()]), &[c[i].clone()]);
    }
    p
}
