//! Sound: sound(f, t, from, to), tones(freqs, lengths) and WAV files.

use galileo_rs::Output;
use galileo_rs::display::bundle;
use galileo_rs::eval::Session;
use galileo_rs::expr::{Expr, Obj};
use galileo_rs::sound::{RATE, Sound};

fn run(code: &str) -> Result<(Sound, String), String> {
    let mut last = Err("nothing".to_string());
    for (r, _, notes) in Session::new().run_notes(code) {
        last = match r? {
            Output::Value(Expr::Obj(o)) => match &*o {
                Obj::Sound(s) => Ok((s.clone(), format!("{:?}", notes))),
                o => Err(format!("a {}", o.kind())),
            },
            _ => Err("not a sound".into()),
        };
    }
    last
}

/// upward zero crossings per second between two moments
fn pitch(s: &Sound, from: f64, to: f64) -> f64 {
    let at = |t: f64| (t * RATE as f64) as usize;
    let part = &s.samples[at(from)..at(to)];
    part.windows(2).filter(|w| w[0] < 0 && w[1] >= 0).count() as f64 / (to - from)
}

#[test]
fn a_formula_is_heard_at_its_frequency_and_volume() {
    let (s, _) = run("sound(sin(2*pi*440*t)/2, t, 0, 2)").unwrap();
    assert_eq!(s.samples.len(), 2 * RATE);
    assert!((pitch(&s, 0.5, 1.5) - 440.0).abs() <= 1.0);
    let peak = *s.samples.iter().max().unwrap() as f64 / i16::MAX as f64;
    assert!((peak - 0.5).abs() < 0.001, "{}", peak);
    // it starts and ends in silence, so it does not click
    assert_eq!((s.samples[0], *s.samples.last().unwrap()), (0, 0));
}

#[test]
fn a_loud_wave_is_scaled_to_fit() {
    let (s, notes) = run("sound(3*sin(2*pi*100*t), t, 0, 1)").unwrap();
    assert!(*s.samples.iter().max().unwrap() >= i16::MAX - 2);
    assert!(notes.contains("the wave reaches 3"), "{}", notes);
}

#[test]
fn a_sound_prints_as_the_code_that_makes_it() {
    let code = "f = 220; w(t) := sin(2*pi*f*t); sound(w(t), t, 0, 1/2)";
    let (s, _) = run(code).unwrap();
    let (again, _) = run(&s.code).unwrap();
    assert_eq!(s, again);
    // a value of t in the session is not the time of the sound
    let (s, _) = run("t = 3; sound(sin(2*pi*220*t), t, 0, 1/2)").unwrap();
    assert_eq!(s.samples, again.samples);
    let (s, _) = run("tones([440 0 660], [1/2 1/4 1])").unwrap();
    assert_eq!(s, run(&s.code).unwrap().0);
}

#[test]
fn notes_follow_each_other() {
    let (s, _) = run("tones([440 0 660], [1/2 1/4 1])").unwrap();
    assert_eq!(s.samples.len(), RATE * 7 / 4);
    assert!((pitch(&s, 0.1, 0.4) - 440.0).abs() <= 4.0);
    assert!((pitch(&s, 1.0, 1.5) - 660.0).abs() <= 2.0);
    let rest = &s.samples[RATE * 52 / 100..RATE * 73 / 100];
    assert!(rest.iter().all(|y| *y == 0));
    // one length for all; rounding does not add up over many short notes
    let (s, _) = run("tones(table([300 + n], n, 1, 100), 1/7)").unwrap();
    assert_eq!(
        s.samples.len(),
        (RATE as f64 * 100.0 / 7.0).round() as usize
    );
}

#[test]
fn a_wav_file_has_the_right_header() {
    let (s, _) = run("tones(440, 1)").unwrap();
    let w = s.wav();
    let u32_at = |i: usize| u32::from_le_bytes(w[i..i + 4].try_into().unwrap()) as usize;
    assert_eq!(
        (&w[..4], &w[8..16], &w[36..40]),
        (&b"RIFF"[..], &b"WAVEfmt "[..], &b"data"[..])
    );
    assert_eq!(
        (u32_at(4), u32_at(24), u32_at(40)),
        (w.len() - 8, RATE, w.len() - 44)
    );
    let b = bundle(&Expr::Obj(std::rc::Rc::new(Obj::Sound(s)))).unwrap();
    assert_eq!(b[0], ("text/plain", "tones(440, 1)".to_string()));
    assert_eq!(b[1].0, "audio/wav");
}

#[test]
fn mistakes_are_explained() {
    for (code, says) in [
        ("sound(sin(t), t, 0, 61)", "up to 60 seconds"),
        ("sound(sin(t), t, 1, 0)", "run forward"),
        ("sound(sin(a*t), t, 0, 1)", "not a real number"),
        ("sound(1/t, t, 0, 1)", "not a real number at t = 0"),
        ("sound(sin(t))", "usage"),
        ("tones([440 550], [1 1 1])", "2 frequencies but 3 lengths"),
        ("tones([30000], [1])", "between 0"),
        ("tones([440], [0])", "more than 0 seconds"),
        ("tones([x], [1])", "must be numbers"),
        ("save(3, \"three.wav\")", "only a sound"),
    ] {
        let e = run(code).unwrap_err();
        assert!(e.contains(says), "{}: {}", code, e);
    }
}
