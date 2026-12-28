//! Sound: a formula in time, or a row of notes, as samples that play and save as WAV.

use crate::commands::ident;
use crate::eval::{R, Session};
use crate::expr::{Expr, Obj};
use crate::parser::Node;
use crate::print::show;
use std::rc::Rc;

/// samples per second
pub const RATE: usize = 44100;
/// the longest sound, in seconds
const LONGEST: f64 = 60.0;
/// how long a note takes to rise from and fall to silence, in seconds: a wave cut off
/// in mid swing is heard as a click
const FADE: f64 = 0.005;

#[derive(Clone, Debug, PartialEq)]
pub struct Sound {
    /// the Galileo call that makes this sound
    pub code: String,
    /// 16-bit samples, one channel, RATE per second
    pub samples: Rc<Vec<i16>>,
}

impl Sound {
    pub fn seconds(&self) -> f64 {
        self.samples.len() as f64 / RATE as f64
    }

    /// The sound as a WAV file
    pub fn wav(&self) -> Vec<u8> {
        let size = 2 * self.samples.len() as u32;
        let rate = RATE as u32;
        let mut w = Vec::with_capacity(44 + size as usize);
        w.extend(b"RIFF");
        w.extend((36 + size).to_le_bytes());
        w.extend(b"WAVEfmt ");
        w.extend(16u32.to_le_bytes()); // length of this block
        w.extend(1u16.to_le_bytes()); // plain samples
        w.extend(1u16.to_le_bytes()); // channels
        w.extend(rate.to_le_bytes());
        w.extend((2 * rate).to_le_bytes()); // bytes per second
        w.extend(2u16.to_le_bytes()); // bytes per sample
        w.extend(16u16.to_le_bytes()); // bits per sample
        w.extend(b"data");
        w.extend(size.to_le_bytes());
        for s in self.samples.iter() {
            w.extend(s.to_le_bytes());
        }
        w
    }
}

/// Fade the first and last moments of a stretch of samples
fn fade(ys: &mut [f64]) {
    let n = ((FADE * RATE as f64) as usize).min(ys.len() / 2);
    let last = ys.len().saturating_sub(1);
    for k in 0..n {
        let g = k as f64 / n as f64;
        ys[k] *= g;
        ys[last - k] *= g;
    }
}

fn to_samples(ys: &[f64], gain: f64) -> Rc<Vec<i16>> {
    let full = gain * i16::MAX as f64;
    Rc::new(ys.iter().map(|y| (y * full).round() as i16).collect())
}

fn numbers(e: &Expr, what: &str) -> R<Vec<f64>> {
    let entries: Vec<&Expr> = match e {
        Expr::Matrix(m) => m.iter().flatten().collect(),
        x => vec![x],
    };
    let xs: Vec<f64> = entries.into_iter().map(crate::numeric::value).collect();
    if xs.iter().all(|x| x.is_finite()) {
        Ok(xs)
    } else {
        Err(format!("tones: {} must be numbers, not {}", what, show(e)))
    }
}

fn check_length(cmd: &str, seconds: f64) -> R<()> {
    if seconds > LONGEST {
        return Err(format!(
            "{}: a sound can last up to {} seconds, not {}",
            cmd,
            LONGEST,
            show(&Expr::float(seconds))
        ));
    }
    Ok(())
}

impl Session {
    pub(crate) fn sound_call(&mut self, f: &str, args: &[Node]) -> R<Expr> {
        if f == "tones" {
            self.tones(args)
        } else {
            self.sound(args)
        }
    }

    /// sound(f, t, from, to): the wave f(t), with t in seconds
    fn sound(&mut self, args: &[Node]) -> R<Expr> {
        let [f, t, a, b] = args else {
            return Err("usage: sound(f, t, from, to), with t in seconds".into());
        };
        let t = ident(t, "the time")?;
        let (from, to) = (self.eval(a)?, self.eval(b)?);
        let (t0, t1) = self.range("sound", a, b)?;
        if t1 < t0 {
            return Err("sound: the time must run forward, from the smaller number".into());
        }
        check_length("sound", t1 - t0)?;
        let (code, e) = self.function(f, std::slice::from_ref(&t))?;
        let n = ((t1 - t0) * RATE as f64).round().max(1.0) as usize;
        let mut ys = Vec::with_capacity(n);
        for k in 0..n {
            let at = t0 + k as f64 / RATE as f64;
            let y = crate::numeric::run(&code, &[at]);
            if !y.is_finite() {
                return Err(format!(
                    "sound: {} is not a real number at {} = {}",
                    show(&e),
                    t,
                    show(&Expr::float(at))
                ));
            }
            ys.push(y);
        }
        let peak = ys.iter().fold(0.0f64, |m, y| m.max(y.abs()));
        fade(&mut ys);
        let gain = if peak > 1.0 { 1.0 / peak } else { 1.0 };
        if peak > 1.0 {
            self.note(format!(
                "sound: the wave reaches {}, and a loudspeaker takes -1 to 1, so it was scaled to fit.",
                show(&Expr::float((peak * 1000.0).round() / 1000.0))
            ));
        } else if peak == 0.0 {
            self.note("sound: the wave is 0 all the time, which is silence.".to_string());
        }
        Ok(Expr::Obj(Rc::new(Obj::Sound(Sound {
            code: format!("sound({}, {}, {}, {})", show(&e), t, show(&from), show(&to)),
            samples: to_samples(&ys, gain),
        }))))
    }

    /// tones(freqs, lengths): one pure tone after another
    fn tones(&mut self, args: &[Node]) -> R<Expr> {
        let [fs, ds] = args else {
            return Err(
                "usage: tones(frequencies, lengths), in hertz and seconds, as in tones([440 550 660], [1/2 1/2 1])"
                    .into(),
            );
        };
        let (fv, dv) = (self.eval(fs)?, self.eval(ds)?);
        let freqs = numbers(&fv, "the frequencies")?;
        let mut lengths = numbers(&dv, "the lengths")?;
        if lengths.len() == 1 {
            lengths = vec![lengths[0]; freqs.len()];
        }
        if freqs.is_empty() || lengths.len() != freqs.len() {
            return Err(format!(
                "tones: {} frequencies but {} lengths; give one length per note, or one for all",
                freqs.len(),
                lengths.len()
            ));
        }
        let top = RATE as f64 / 2.0;
        if let Some(f) = freqs.iter().find(|f| !(0.0..top).contains(*f)) {
            return Err(format!(
                "tones: a frequency lies between 0 (a rest) and {} hertz, not {}",
                top,
                show(&Expr::float(*f))
            ));
        }
        if lengths.iter().any(|d| *d <= 0.0) {
            return Err("tones: every length must be more than 0 seconds".into());
        }
        check_length("tones", lengths.iter().sum())?;
        let mut ys = vec![];
        let mut end = 0.0;
        for (f, d) in freqs.iter().zip(&lengths) {
            // each note ends at its place in the total, so rounding never adds up
            end += d;
            let start = ys.len();
            let n = ((end * RATE as f64).round() as usize).saturating_sub(start);
            let w = std::f64::consts::TAU * f / RATE as f64;
            ys.extend((0..n).map(|k| (w * k as f64).sin()));
            fade(&mut ys[start..]);
        }
        Ok(Expr::Obj(Rc::new(Obj::Sound(Sound {
            code: format!("tones({}, {})", show(&fv), show(&dv)),
            samples: to_samples(&ys, 1.0),
        }))))
    }
}
