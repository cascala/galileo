//! Numbers: exact rationals, with floating point as the inexact fallback.
//!
//! Integer literals stay exact (`1/3 + 2/6` is `2/3`). Exact numbers have no
//! size limit: small ones use i128, larger ones switch to big integers
//! automatically and never become floats.
//!
//! Decimal literals are 64-bit floats: `0.1` is the float nearest one
//! tenth, so `0.1 + 0.2 == 0.3` is false, while `1/10 + 2/10 == 3/10` is
//! true. Floats are contagious: anything combined with a float is a float.
//! A decimal literal with more digits than a float holds is a many-digit
//! decimal (Dec), inexact like a float.

use num_bigint::BigInt;
use num_rational::BigRational;
use num_traits::{One, Signed, ToPrimitive, Zero};
use std::borrow::Borrow;
use std::cmp::Ordering;
use std::fmt;
use std::rc::Rc;

/// Results with more bits than this stay symbolic (2^(10^9) is not expanded).
pub const MAX_BITS: u64 = 1 << 22;

fn big_f64(r: &BigRational) -> f64 {
    r.to_f64().unwrap_or_else(|| {
        // numerator and denominator too large for f64: their leading 64 bits
        // give the ratio (a huge exact fraction from decimals is a normal number)
        let (n, d) = (r.numer(), r.denom());
        let (nb, db) = (n.bits() as i64, d.bits() as i64);
        let s = if r.is_negative() { -1.0 } else { 1.0 };
        if nb - db > 1100 {
            return s * f64::INFINITY;
        }
        if db - nb > 1100 {
            return 0.0;
        }
        let top = |x: &BigInt, b: i64| -> f64 {
            let k = (b - 64).max(0);
            (x.abs() >> k as usize).to_f64().unwrap_or(0.0)
        };
        let k = (nb - 64).max(0) - (db - 64).max(0);
        s * top(n, nb) / top(d, db) * 2f64.powi(k as i32)
    })
}

/// gcd, quick when one side is small: num-integer's binary gcd takes about
/// one step per bit of the big side, so gcd(1, 100000!) took seconds
fn gcd_big(a: &BigInt, b: &BigInt) -> BigInt {
    let (s, l) = if a.bits() <= b.bits() { (a, b) } else { (b, a) };
    if s.bits() <= 64 {
        if s.is_zero() {
            return l.abs();
        }
        let r = (l % s).abs().to_u128().unwrap();
        let mut x = s.abs().to_u128().unwrap();
        let mut y = r;
        while y != 0 {
            let t = x % y;
            x = y;
            y = t;
        }
        return BigInt::from(x);
    }
    num_integer::Integer::gcd(a, b)
}

/// (a/b)(c/d) in lowest terms, with the cross gcds of gcd_big
fn rat_mul_big(x: &BigRational, y: &BigRational) -> BigRational {
    let g1 = gcd_big(x.numer(), y.denom());
    let g2 = gcd_big(y.numer(), x.denom());
    let n = (x.numer() / &g1) * (y.numer() / &g2);
    let d = (x.denom() / &g2) * (y.denom() / &g1);
    if n.is_zero() {
        return BigRational::zero();
    }
    BigRational::new_raw(n, d)
}

/// a/b + c/d in lowest terms, with gcd_big
fn rat_add_big(x: &BigRational, y: &BigRational) -> BigRational {
    let (a, b, c, d) = (x.numer(), x.denom(), y.numer(), y.denom());
    let g = gcd_big(b, d);
    let l = (b / &g) * d;
    let n = a * (&l / b) + c * (&l / d);
    if n.is_zero() {
        return BigRational::zero();
    }
    let g2 = gcd_big(&n, &l);
    BigRational::new_raw(n / &g2, l / g2)
}

#[derive(Clone, Debug)]
pub enum Number {
    /// numerator, denominator; denominator > 0 and gcd == 1
    Rat(i128, i128),
    /// an exact rational that does not fit in Rat (never one that does)
    Big(Rc<BigRational>),
    Float(f64),
    /// a decimal with many digits, from eval(x, digits) or a long decimal
    /// literal: the value rounded to that many significant digits. Inexact,
    /// like a float; arithmetic keeps the smaller number of digits.
    Dec(Rc<BigRational>, u32),
}

use Number::*;

fn gcd(a: i128, b: i128) -> i128 {
    let (mut a, mut b) = (a.abs(), b.abs());
    while b != 0 {
        let t = a % b;
        a = b;
        b = t;
    }
    a
}

/// 10^k
fn ten_pow(k: u32) -> BigInt {
    num_traits::pow(BigInt::from(10), k as usize)
}

/// floor(log10(|r|)) for r != 0
fn log10_floor(r: &BigRational) -> i64 {
    let a = r.abs();
    // estimate from bit lengths, then correct
    let bits = a.numer().bits() as i64 - a.denom().bits() as i64;
    let mut e = ((bits as f64) * std::f64::consts::LOG10_2).floor() as i64 - 1;
    let ten = BigRational::from_integer(BigInt::from(10));
    let pw = |k: i64| -> BigRational {
        if k >= 0 {
            BigRational::from_integer(ten_pow(k as u32))
        } else {
            BigRational::new(BigInt::from(1), ten_pow((-k) as u32))
        }
    };
    let mut p = pw(e);
    while p > a {
        e -= 1;
        p = p / ten.clone();
    }
    loop {
        let next = p.clone() * ten.clone();
        if next > a {
            return e;
        }
        e += 1;
        p = next;
    }
}

/// r rounded to `digits` significant decimal digits
pub fn round_sig(r: &BigRational, digits: u32) -> BigRational {
    if r.is_zero() {
        return r.clone();
    }
    let e = log10_floor(r);
    let k = digits as i64 - 1 - e;
    let scale = if k >= 0 {
        BigRational::from_integer(ten_pow(k as u32))
    } else {
        BigRational::new(BigInt::from(1), ten_pow((-k) as u32))
    };
    (r * scale.clone()).round() / scale
}

/// Digits a float holds: eval(x, n) with fewer digits rounds only the display
pub const FLOAT_DIGITS: u32 = 17;

/// eval(x, n): a value shown with n significant digits. With fewer digits than
/// a float holds the value is kept to float precision (FLOAT_DIGITS digits) and
/// only the display is rounded; arithmetic with it is float arithmetic, so
/// eval(2/3, 3)*1000000 is 666666.67, not 667000. With more digits it is a
/// many-digit decimal rounded to n digits.
pub fn dec_shown(r: BigRational, digits: u32) -> Number {
    let digits = digits.clamp(1, 100_000);
    if digits >= FLOAT_DIGITS {
        return dec(r, digits);
    }
    Dec(Rc::new(round_sig(&r, FLOAT_DIGITS)), digits)
}

/// a value as a many-digit decimal
pub fn dec(r: BigRational, digits: u32) -> Number {
    let digits = digits.clamp(1, 100_000);
    Dec(Rc::new(round_sig(&r, digits)), digits)
}

/// the text of a many-digit decimal: all its digits, as a literal that reads back
fn fmt_dec(r: &BigRational, digits: u32) -> String {
    // float precision: show it as a float, without binary rounding noise
    // (150.00000000000023 is 150.0, as with floats)
    if digits == FLOAT_DIGITS {
        let f = big_f64(r);
        if f.is_finite() {
            let s = fmt_float(f);
            if sig_digits(&s) <= 12 {
                return s;
            }
        }
    }
    if r.is_zero() {
        return format!("0.{}", "0".repeat(digits.max(1) as usize));
    }
    let mut e = log10_floor(r);
    let k = digits as i64 - 1 - e;
    let scale = |k: i64| {
        if k >= 0 {
            BigRational::from_integer(ten_pow(k as u32))
        } else {
            BigRational::new(BigInt::from(1), ten_pow((-k) as u32))
        }
    };
    let mut m = (r.abs() * scale(k)).round().to_integer().to_string();
    if m.len() > digits as usize {
        // rounding carried into a new digit (9.99 -> 10.0)
        m.truncate(digits as usize);
        e += 1;
    }
    let sign = if r.is_negative() { "-" } else { "" };
    let d = digits as i64;
    if (-6..d.max(1).min(40)).contains(&e) || (e >= 0 && e < d) {
        if e >= 0 {
            let (a, b) = m.split_at((e + 1) as usize);
            if b.is_empty() {
                format!("{}{}.0", sign, a)
            } else {
                format!("{}{}.{}", sign, a, b)
            }
        } else {
            format!("{}0.{}{}", sign, "0".repeat((-e - 1) as usize), m)
        }
    } else {
        let (a, b) = m.split_at(1);
        format!("{}{}.{}e{}", sign, a, if b.is_empty() { "0" } else { b }, e)
    }
}

/// a decimal literal with more significant digits than a float holds: its
/// exact value and digit count
fn long_decimal(t: &str) -> Option<(BigRational, u32)> {
    let (mant, exp) = match t.find(['e', 'E']) {
        Some(p) => (&t[..p], t[p + 1..].parse::<i64>().ok()?),
        None => (t, 0),
    };
    let (neg, mant) = match mant.strip_prefix('-') {
        Some(m) => (true, m),
        None => (false, mant),
    };
    let (ip, fp) = match mant.find('.') {
        Some(p) => (&mant[..p], &mant[p + 1..]),
        None => return None,
    };
    if !(ip.chars().all(|c| c.is_ascii_digit()) && fp.chars().all(|c| c.is_ascii_digit())) {
        return None;
    }
    let all = format!("{}{}", ip, fp);
    let sig = all.trim_start_matches('0').len();
    if sig <= 17 {
        return None;
    }
    let n: BigInt = all.parse().ok()?;
    let n = if neg { -n } else { n };
    let shift = exp - fp.len() as i64;
    if shift.unsigned_abs() > 1_000_000 {
        return None;
    }
    let r = if shift >= 0 {
        BigRational::from_integer(n * ten_pow(shift as u32))
    } else {
        BigRational::new(n, ten_pow((-shift) as u32))
    };
    Some((r, sig as u32))
}

/// the exact value of a decimal literal like 0.1, 2.5e-3 or 1e20
pub fn decimal_value(t: &str) -> Option<BigRational> {
    let (mant, exp) = match t.find(['e', 'E']) {
        Some(p) => (
            &t[..p],
            t[p + 1..].trim_start_matches('+').parse::<i64>().ok()?,
        ),
        None => (t, 0),
    };
    let (neg, mant) = match mant.strip_prefix('-') {
        Some(m) => (true, m),
        None => (false, mant),
    };
    let (ip, fp) = match mant.find('.') {
        Some(p) => (&mant[..p], &mant[p + 1..]),
        None => (mant, ""),
    };
    if ip.is_empty() && fp.is_empty() {
        return None;
    }
    if !(ip.chars().all(|c| c.is_ascii_digit()) && fp.chars().all(|c| c.is_ascii_digit())) {
        return None;
    }
    let all = format!("{}{}", ip, fp);
    let n: BigInt = if all.is_empty() {
        BigInt::zero()
    } else {
        all.parse().ok()?
    };
    let n = if neg { -n } else { n };
    let shift = exp - fp.len() as i64;
    if shift.unsigned_abs() > 400 {
        return None;
    }
    Some(if shift >= 0 {
        BigRational::from_integer(n * ten_pow(shift as u32))
    } else {
        BigRational::new(n, ten_pow((-shift) as u32))
    })
}

/// a normalized big rational as a Number, small when it fits
fn norm(r: BigRational) -> Number {
    match (r.numer().to_i128(), r.denom().to_i128()) {
        (Some(n), Some(d)) => Rat(n, d),
        _ => Big(Rc::new(r)),
    }
}

impl Number {
    pub fn int(n: i128) -> Number {
        Rat(n, 1)
    }
    pub fn from_bigint(n: BigInt) -> Number {
        norm(BigRational::from_integer(n))
    }
    pub fn from_big(r: BigRational) -> Number {
        norm(r)
    }
    pub fn zero() -> Number {
        Rat(0, 1)
    }
    pub fn one() -> Number {
        Rat(1, 1)
    }
    pub fn rat(n: i128, d: i128) -> Option<Number> {
        if d == 0 {
            return None;
        }
        if d == 1 {
            return Some(Rat(n, 1));
        }
        let g = gcd(n, d);
        let (n, d) = (n / g, d / g);
        if d < 0 {
            return match (n.checked_neg(), d.checked_neg()) {
                (Some(n), Some(d)) => Some(Rat(n, d)),
                _ => Some(norm(BigRational::new(n.into(), d.into()))),
            };
        }
        Some(Rat(n, d))
    }
    /// Parse a numeric literal: integers are exact (of any length), decimals are floats.
    pub fn parse(s: &str) -> Option<Number> {
        let t = s.trim_end_matches(['f', 'F', 'd', 'D']);
        if !t.is_empty() && t.chars().all(|c| c.is_ascii_digit() || c == '-') {
            if let Ok(n) = t.parse::<i128>() {
                return Some(Rat(n, 1));
            }
            if let Ok(n) = t.parse::<BigInt>() {
                return Some(Number::from_bigint(n));
            }
        }
        if let Some((r, d)) = long_decimal(t) {
            return Some(Dec(Rc::new(r), d));
        }
        t.parse::<f64>().ok().map(Float)
    }

    /// the digits of a many-digit decimal (None for other numbers)
    pub fn digits(&self) -> Option<u32> {
        if let Dec(_, d) = self { Some(*d) } else { None }
    }

    /// the value as a big rational, for exact numbers and many-digit decimals
    pub fn rational(&self) -> Option<BigRational> {
        match self {
            Dec(r, _) => Some((**r).clone()),
            _ => self.big(),
        }
    }

    /// the value of a float: numeric functions evaluate these directly
    pub fn decimal(&self) -> Option<f64> {
        match self {
            Float(f) => Some(*f),
            _ => None,
        }
    }

    /// arithmetic where a many-digit decimal takes part: Some(result) when
    /// neither side is a float (then the result keeps the smaller digit count)
    fn dec_op(
        &self,
        o: &Number,
        f: impl Fn(BigRational, BigRational) -> Option<BigRational>,
    ) -> Option<Option<Number>> {
        let d = match (self, o) {
            (Dec(_, a), Dec(_, b)) => (*a).min(*b),
            (Dec(_, a), x) | (x, Dec(_, a)) if x.is_exact() => *a,
            _ => return None,
        };
        // a value rounded only for display: float arithmetic
        if d < FLOAT_DIGITS {
            return None;
        }
        Some(f(self.rational()?, o.rational()?).map(|r| dec(r, d)))
    }

    /// the exact value as a big rational (None for floats)
    pub fn big(&self) -> Option<BigRational> {
        match self {
            Rat(n, d) => Some(BigRational::new_raw(BigInt::from(*n), BigInt::from(*d))),
            Big(r) => Some((**r).clone()),
            Float(_) | Dec(..) => None,
        }
    }
    /// the exact integer value, of any size
    pub fn as_bigint(&self) -> Option<BigInt> {
        match self {
            Rat(n, 1) => Some(BigInt::from(*n)),
            Big(r) if r.is_integer() => Some(r.numer().clone()),
            _ => None,
        }
    }

    pub fn to_f64(&self) -> f64 {
        match self {
            Rat(n, d) => *n as f64 / *d as f64,
            Big(r) => big_f64(r),
            Float(f) => *f,
            Dec(r, _) => Big(r.clone()).to_f64(),
        }
    }
    pub fn is_exact(&self) -> bool {
        !matches!(self, Float(_) | Dec(..))
    }
    pub fn is_zero(&self) -> bool {
        match self {
            Rat(n, _) => *n == 0,
            Big(_) => false,
            Float(f) => *f == 0.0,
            Dec(r, _) => r.is_zero(),
        }
    }
    pub fn is_one(&self) -> bool {
        match self {
            Rat(n, d) => *n == 1 && *d == 1,
            Big(_) => false,
            Float(f) => *f == 1.0,
            Dec(r, _) => r.is_one(),
        }
    }
    pub fn is_minus_one(&self) -> bool {
        match self {
            Rat(n, d) => *n == -1 && *d == 1,
            Big(_) => false,
            Float(f) => *f == -1.0,
            Dec(r, _) => (-(**r).clone()).is_one(),
        }
    }
    pub fn is_negative(&self) -> bool {
        match self {
            Rat(n, _) => *n < 0,
            Big(r) | Dec(r, _) => r.is_negative(),
            Float(f) => *f < 0.0,
        }
    }
    pub fn is_integer(&self) -> bool {
        match self {
            Rat(_, d) => *d == 1,
            Big(r) | Dec(r, _) => r.is_integer(),
            Float(f) => f.fract() == 0.0 && f.is_finite(),
        }
    }
    /// Exact integer value, if this is an exact integer that fits in i128
    pub fn as_int(&self) -> Option<i128> {
        match self {
            Rat(n, 1) => Some(*n),
            _ => None,
        }
    }
    pub fn numer(&self) -> Option<i128> {
        if let Rat(n, _) = self { Some(*n) } else { None }
    }
    pub fn denom(&self) -> Option<i128> {
        if let Rat(_, d) = self { Some(*d) } else { None }
    }

    pub fn neg(&self) -> Number {
        match self {
            Rat(n, d) => n
                .checked_neg()
                .map(|n| Rat(n, *d))
                .unwrap_or_else(|| norm(-self.big().unwrap())),
            Big(r) => norm(-(**r).clone()),
            Float(f) => Float(-f),
            Dec(r, d) => Dec(Rc::new(-(**r).clone()), *d),
        }
    }
    pub fn abs(&self) -> Number {
        if self.is_negative() {
            self.neg()
        } else {
            self.clone()
        }
    }

    pub fn add(&self, o: impl Borrow<Number>) -> Number {
        let o = o.borrow();
        // two integers: the common case in a loop counter or an index
        if let (Rat(a, 1), Rat(c, 1)) = (self, o) {
            if let Some(n) = a.checked_add(*c) {
                return Rat(n, 1);
            }
        }
        if let Some(Some(r)) = self.dec_op(o, |x, y| Some(x + y)) {
            return r;
        }
        if matches!(self, Dec(..)) && o.is_exact() && o.is_zero() {
            return self.clone();
        }
        if matches!(o, Dec(..)) && self.is_exact() && self.is_zero() {
            return o.clone();
        }
        if let (Rat(a, b), Rat(c, d)) = (self, o) {
            let (a, b, c, d) = (*a, *b, *c, *d);
            let r = (|| {
                let g = gcd(b, d);
                let l = (b / g).checked_mul(d)?;
                let n = a.checked_mul(l / b)?.checked_add(c.checked_mul(l / d)?)?;
                Number::rat(n, l)
            })();
            if let Some(r) = r {
                return r;
            }
        }
        match (self.big(), o.big()) {
            (Some(x), Some(y)) => norm(rat_add_big(&x, &y)),
            _ => Float(self.to_f64() + o.to_f64()),
        }
    }
    pub fn sub(&self, o: impl Borrow<Number>) -> Number {
        self.add(o.borrow().neg())
    }
    pub fn mul(&self, o: impl Borrow<Number>) -> Number {
        let o = o.borrow();
        if let (Rat(a, 1), Rat(c, 1)) = (self, o) {
            if let Some(n) = a.checked_mul(*c) {
                return Rat(n, 1);
            }
        }
        if let Some(Some(r)) = self.dec_op(o, |x, y| Some(x * y)) {
            return r;
        }
        // a value shown with few digits keeps its display when multiplied by 1 or -1
        if matches!(self, Dec(..)) && o.is_exact() && o.is_one() {
            return self.clone();
        }
        if matches!(self, Dec(..)) && o.is_exact() && o.is_minus_one() {
            return self.neg();
        }
        if matches!(o, Dec(..)) && self.is_exact() && (self.is_one() || self.is_minus_one()) {
            return if self.is_one() { o.clone() } else { o.neg() };
        }
        if matches!(o, Dec(..)) && self.is_exact() && self.is_one() {
            return o.clone();
        }
        if let (Rat(a, b), Rat(c, d)) = (self, o) {
            let (a, b, c, d) = (*a, *b, *c, *d);
            let g1 = gcd(a, d).max(1);
            let g2 = gcd(c, b).max(1);
            let r =
                (|| Number::rat((a / g1).checked_mul(c / g2)?, (b / g2).checked_mul(d / g1)?))();
            if let Some(r) = r {
                return r;
            }
        }
        match (self.big(), o.big()) {
            (Some(x), Some(y)) => {
                // a/b * c/d where d divides a (or b divides c), as in
                // factorial(100000)/factorial(99990): divide exactly instead
                // of taking the gcd of two huge numbers
                for (p, q) in [(&x, &y), (&y, &x)] {
                    if p.denom().is_one() && q.numer().abs().is_one() && q.denom().bits() > 128 {
                        let (quo, rem) = num_integer::Integer::div_rem(p.numer(), q.denom());
                        if rem.is_zero() {
                            return norm(BigRational::from_integer(quo * q.numer()));
                        }
                        // or p divides d: p/d = 1/(d/p)
                        if quo.is_zero() && !p.numer().is_zero() {
                            let (quo, rem) = num_integer::Integer::div_rem(q.denom(), p.numer());
                            if rem.is_zero() {
                                // already in lowest terms; new() would take a slow gcd
                                let sign = if quo.is_negative() {
                                    -q.numer()
                                } else {
                                    q.numer().clone()
                                };
                                return norm(BigRational::new_raw(sign, quo.abs()));
                            }
                        }
                    }
                }
                norm(rat_mul_big(&x, &y))
            }
            _ => Float(self.to_f64() * o.to_f64()),
        }
    }
    pub fn recip(&self) -> Option<Number> {
        match self {
            Rat(0, _) => None,
            Rat(n, d) => Number::rat(*d, *n),
            Big(r) => Some(norm(r.recip())),
            Float(f) => Some(Float(1.0 / f)),
            Dec(r, _) if r.is_zero() => None,
            Dec(r, d) if *d < FLOAT_DIGITS => Some(Float(1.0 / big_f64(r))),
            Dec(r, d) => Some(dec(r.recip(), *d)),
        }
    }
    pub fn div(&self, o: impl Borrow<Number>) -> Option<Number> {
        Some(self.mul(o.borrow().recip()?))
    }

    /// self^e when the result is a plain number. Returns None when an exact
    /// result does not exist (e.g. 2^(1/2)) or would be gigantic, so the
    /// caller keeps it symbolic.
    pub fn pow(&self, e: impl Borrow<Number>) -> Option<Number> {
        let e = e.borrow();
        // a fraction to a small whole power, without big numbers
        if let (Rat(n, d), Rat(k @ 1..=127, 1)) = (self, e) {
            if let (Some(a), Some(b)) = (n.checked_pow(*k as u32), d.checked_pow(*k as u32)) {
                return Some(Rat(a, b));
            }
        }
        if let (Dec(r, d), true) = (
            self,
            e.is_exact() && e.is_integer() && self.digits() >= Some(FLOAT_DIGITS),
        ) {
            let k = e.as_int()?;
            if k.unsigned_abs() > 100_000 || (r.is_zero() && k < 0) {
                return None;
            }
            let p = num_traits::pow(r.abs(), k.unsigned_abs() as usize);
            let p = if r.is_negative() && k % 2 != 0 { -p } else { p };
            return Some(dec(if k < 0 { p.recip() } else { p }, *d));
        }
        if !self.is_exact() || !e.is_exact() {
            let r = self.to_f64().powf(e.to_f64());
            return if r.is_nan() { None } else { Some(Float(r)) };
        }
        let eb = e.big()?;
        if eb.is_integer() {
            // 0, 1 and -1 to any whole power
            if self.is_zero() {
                return if eb.is_negative() {
                    None
                } else if eb.is_zero() {
                    Some(Number::one())
                } else {
                    Some(Number::zero())
                };
            }
            if self.is_one() {
                return Some(Number::one());
            }
            if self.is_minus_one() {
                let odd = (eb.numer() % BigInt::from(2)).is_zero();
                return Some(if odd { Number::one() } else { Number::int(-1) });
            }
            if eb.is_negative() {
                return self.recip()?.pow(e.neg());
            }
            let p = eb.numer().to_u32()?;
            if let Rat(n, d) = self {
                if let (Some(a), Some(b)) = (n.checked_pow(p), d.checked_pow(p)) {
                    return Number::rat(a, b);
                }
            }
            let b = self.big()?;
            let bits = b.numer().bits().max(b.denom().bits());
            if bits.saturating_mul(p as u64) > MAX_BITS {
                return None;
            }
            return Some(norm(BigRational::new_raw(
                b.numer().pow(p),
                b.denom().pow(p),
            )));
        }
        // rational exponent p/q: exact if numerator and denominator are perfect q-th powers
        if self.is_negative() {
            return None;
        }
        let q = eb.denom().to_u32()?;
        let b = self.big()?;
        let rn = b.numer().nth_root(q);
        let rd = b.denom().nth_root(q);
        if rn.pow(q) != *b.numer() || rd.pow(q) != *b.denom() {
            return None;
        }
        norm(BigRational::new_raw(rn, rd)).pow(Number::from_bigint(eb.numer().clone()))
    }

    pub fn cmp_value(&self, o: impl Borrow<Number>) -> Ordering {
        let o = o.borrow();
        if let (Rat(a, b), Rat(c, d)) = (self, o) {
            if let (Some(x), Some(y)) = (a.checked_mul(*d), c.checked_mul(*b)) {
                return x.cmp(&y);
            }
        }
        match (self.rational(), o.rational()) {
            (Some(x), Some(y)) if !matches!(self, Float(_)) && !matches!(o, Float(_)) => x.cmp(&y),
            _ => self.to_f64().total_cmp(&o.to_f64()),
        }
    }
}

impl PartialEq for Number {
    fn eq(&self, o: &Number) -> bool {
        match (self, o) {
            (Rat(a, b), Rat(c, d)) => a == c && b == d,
            (Big(a), Big(b)) => a == b,
            (Float(a), Float(b)) => a == b,
            (Dec(a, p), Dec(b, q)) => a == b && p == q,
            _ => false, // 1 and 1.0 are different expressions
        }
    }
}

pub fn fmt_float(f: f64) -> String {
    if f.is_nan() {
        return "NaN".into();
    }
    if f.is_infinite() {
        return if f > 0.0 { "Inf".into() } else { "-Inf".into() };
    }
    let a = f.abs();
    let sci = a != 0.0 && !(1e-5..1e16).contains(&a);
    let show = |x: f64| {
        if sci {
            format!("{:e}", x)
        } else {
            format!("{}", x)
        }
    };
    let mut s = show(f);
    // binary rounding noise: 0.1 + 0.2 shows as 0.3, 0.35000000000000003 as 0.35, and
    // 574.10 - 531.54 as 42.56 (a value with 16 or 17 digits whose rounding to 15
    // digits is short, or to 14 digits when that moves it by a few units in the last place)
    if sig_digits(&s) >= 16 {
        for k in [14, 13] {
            if let Ok(r) = format!("{:.*e}", k, f).parse::<f64>() {
                let t = show(r);
                if sig_digits(&t) <= 12 && (k == 14 || (r - f).abs() <= 4e-15 * a) {
                    s = t;
                    break;
                }
            }
        }
    }
    if s.contains('.') || s.contains('e') {
        s
    } else {
        s + ".0"
    }
}

/// significant digits in a plain decimal text
fn sig_digits(s: &str) -> usize {
    // the mantissa only: 1.5e-18 has 2
    let s = s.split(['e', 'E']).next().unwrap_or(s);
    let d: String = s.chars().filter(|c| c.is_ascii_digit()).collect();
    let d = d.trim_start_matches('0');
    if s.contains('.') {
        d.len()
    } else {
        d.trim_end_matches('0').len()
    }
}

impl fmt::Display for Number {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Rat(n, 1) => write!(f, "{}", n),
            Rat(n, d) => write!(f, "{}/{}", n, d),
            Big(r) if r.is_integer() => write!(f, "{}", r.numer()),
            Big(r) => write!(f, "{}/{}", r.numer(), r.denom()),
            Float(x) => write!(f, "{}", fmt_float(*x)),
            Dec(r, d) => write!(f, "{}", fmt_dec(r, *d)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn rational_arithmetic() {
        let a = Number::rat(1, 3).unwrap();
        let b = Number::rat(2, 6).unwrap();
        assert_eq!(a.add(b), Number::rat(2, 3).unwrap());
        assert_eq!(
            Number::int(-12).div(Number::int(3)).unwrap(),
            Number::int(-4)
        );
        assert_eq!(
            Number::rat(4, 9).unwrap().pow(Number::rat(1, 2).unwrap()),
            Number::rat(2, 3)
        );
        assert_eq!(Number::int(2).pow(Number::rat(1, 2).unwrap()), None);
        assert_eq!(Number::int(2).pow(Number::int(-2)), Number::rat(1, 4));
        assert_eq!(format!("{}", Number::Float(3.0)), "3.0");
        assert_eq!(format!("{}", Number::rat(-5, 6).unwrap()), "-5/6");
    }
}
