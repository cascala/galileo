//! The problem set in tests/bench/problems.txt (integrals, ODEs, PDEs, sums): every
//! problem must be solved, and each answer is checked numerically by Galileo itself:
//! antiderivatives by differentiating, definite integrals and sums against the exact
//! value, explicit ODE and PDE solutions by putting them back into the equation (with
//! sample values for C1, C2, ... and test functions for F and G). Answers are also read
//! back from their printed form.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

struct Problem {
    kind: String,
    id: String,
    f: Vec<String>,
    dom: (f64, f64),
    lets: Vec<(String, String)>,
    assume: Vec<String>,
}

fn problems(file: &str) -> Vec<Problem> {
    let text = std::fs::read_to_string(format!(
        "{}/tests/bench/{}",
        env!("CARGO_MANIFEST_DIR"),
        file
    ))
    .unwrap();
    let mut out = vec![];
    for line in text.lines() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let mut parts: Vec<String> = line.split(" ; ").map(|s| s.trim().to_string()).collect();
        let (mut dom, mut lets, mut assume) = ((0.3, 0.9), vec![], vec![]);
        while let Some(last) = parts.last() {
            if let Some(d) = last.strip_prefix("dom=") {
                let (a, b) = d.split_once(':').unwrap();
                dom = (a.parse().unwrap(), b.parse().unwrap());
            } else if let Some(l) = last.strip_prefix("let=") {
                for p in l.split(',') {
                    let (a, b) = p.split_once(':').unwrap();
                    lets.push((a.to_string(), b.to_string()));
                }
            } else if let Some(a) = last.strip_prefix("assume=") {
                assume.push(a.to_string());
            } else {
                break;
            }
            parts.pop();
        }
        let kind = parts.remove(0);
        let id = parts.remove(0);
        out.push(Problem {
            kind,
            id,
            f: parts,
            dom,
            lets,
            assume,
        });
    }
    out
}

/// run code; the last value printed, or the error
fn run(s: &mut Session, code: &str) -> Result<String, String> {
    let mut last = Ok(String::new());
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => Ok(show(&v)),
            Ok(_) => continue,
            Err(e) => return Err(e.to_string()),
        };
    }
    last
}

fn number(s: &mut Session, code: &str) -> Result<f64, String> {
    let out = run(s, code)?;
    out.trim()
        .parse::<f64>()
        .map_err(|_| format!("not a number: {} = {}", code, out))
}

fn subs_lets(e: &str, p: &Problem) -> String {
    p.lets.iter().fold(e.to_string(), |acc, (a, v)| {
        format!("subs({}, {}, {})", acc, a, v)
    })
}

fn points(p: &Problem) -> Vec<f64> {
    [0.23, 0.51, 0.87]
        .iter()
        .map(|t| p.dom.0 + (p.dom.1 - p.dom.0) * t)
        .collect()
}

fn session(p: &Problem) -> Session {
    let mut s = Session::tidy();
    run(&mut s, "explain = \"off\"").unwrap();
    for a in &p.assume {
        run(&mut s, &format!("assume({})", a)).unwrap();
    }
    s
}

fn split_eq(eq: &str) -> (String, String) {
    let (a, b) = eq.split_once("==").unwrap();
    (a.trim().to_string(), b.trim().to_string())
}

fn small(v: f64, scale: f64) -> bool {
    let scale = if scale.is_finite() { scale.abs() } else { 1.0 };
    v.is_finite() && v <= 1e-6 * (1.0 + scale)
}

/// sample values for the constants C1 .. C6: positive, then negative ones (logs of real
/// numbers must stay defined)
const CONSTS: [[&str; 6]; 3] = [
    ["0.7", "1.3", "0.9", "1.1", "0.6", "1.7"],
    ["-0.7", "-1.3", "-0.9", "-1.1", "-0.6", "-1.7"],
    ["-7", "-5", "-9", "-11", "-6", "-8"],
];

fn with_consts(e: &str, set: &[&str; 6]) -> String {
    set.iter().enumerate().fold(e.to_string(), |acc, (i, v)| {
        format!("subs({}, C{}, {})", acc, i + 1, v)
    })
}

/// the residual is 0 at every check point where it is a number (and at one at least),
/// for one of the sets of constants
fn residual_ok(t: &mut Session, res: &str, x: &str, p: &Problem) -> Result<bool, String> {
    for set in &CONSTS {
        let mut finite = 0;
        let mut bad = false;
        for v in points(p) {
            let e = format!("subs({}, {}, {})", with_consts(res, set), x, v);
            let r = number(t, &format!("abs(eval({}))", subs_lets(&e, p))).unwrap_or(f64::NAN);
            if r.is_nan() {
                continue;
            }
            finite += 1;
            if !small(r, 1.0) {
                bad = true;
            }
        }
        if finite > 0 && !bad {
            return Ok(true);
        }
    }
    Ok(false)
}

fn check(p: &Problem) -> Result<(), String> {
    let mut s = session(p);
    let f = &p.f;
    match p.kind.as_str() {
        "int" => {
            let big_f = run(&mut s, &format!("integrate({}, {})", f[0], f[1]))?;
            let mut t = session(p);
            run(&mut t, &format!("F = {}", big_f))?;
            for x in points(p) {
                let r = number(
                    &mut t,
                    &format!(
                        "abs(eval({}))",
                        subs_lets(
                            &format!("subs(d(F, {v}) - ({}), {v}, {})", f[0], x, v = f[1]),
                            p
                        )
                    ),
                )?;
                let sc = number(
                    &mut t,
                    &format!(
                        "abs(eval({}))",
                        subs_lets(&format!("subs({}, {}, {})", f[0], f[1], x), p)
                    ),
                )
                .unwrap_or(1.0);
                if !small(r, sc) {
                    return Err(format!("derivative misses by {} at {}", r, x));
                }
            }
        }
        "val" => {
            let v = run(&mut s, &f[0])?;
            // an exact answer has no decimals
            if v.contains('.') && !f[1].contains('.') {
                return Err(format!("numeric answer {}", v));
            }
            let mut t = session(p);
            let r = number(
                &mut t,
                &format!(
                    "abs(eval({}))",
                    subs_lets(&format!("({}) - ({})", v, f[1]), p)
                ),
            )?;
            let sc = number(&mut t, &format!("abs(eval({}))", subs_lets(&f[1], p))).unwrap_or(1.0);
            if !small(r, sc) {
                return Err(format!("{} differs from {} by {}", v, f[1], r));
            }
        }
        "def" | "sum" => {
            let call = if p.kind == "def" {
                format!("integrate({}, {}, {}, {})", f[0], f[1], f[2], f[3])
            } else {
                format!("sum({}, {}, {}, {})", f[0], f[1], f[2], f[3])
            };
            let v = run(&mut s, &call)?;
            // an exact answer has no decimals
            if v.contains('.') && !f[4].contains('.') {
                return Err(format!("numeric answer {}", v));
            }
            let mut t = session(p);
            let mut diff = format!("({}) - ({})", v, f[4]);
            // a symbolic bound n: check at n = 7
            if p.kind == "sum" && (f[3].contains('n') || f[2].contains('n')) {
                diff = format!("subs({}, n, 7)", diff);
            }
            let r = number(&mut t, &format!("abs(eval({}))", subs_lets(&diff, p)))?;
            let sc = number(
                &mut t,
                &format!(
                    "abs(eval({}))",
                    subs_lets(&format!("subs({}, n, 7)", f[4]), p)
                ),
            )
            .unwrap_or(1.0);
            if !small(r, sc) {
                return Err(format!("{} differs from {} by {}", v, f[4], r));
            }
        }
        "ode" | "ivp" | "bvp" => {
            let call = match p.kind.as_str() {
                "ode" => format!("dsolve({}, {}, {})", f[0], f[1], f[2]),
                "ivp" => format!("dsolve({}, {}, {}, {}, {})", f[0], f[1], f[2], f[3], f[4]),
                _ => format!("dsolve({}, {}, {}, {})", f[0], f[1], f[2], f[3]),
            };
            let sol = run(&mut s, &call)?;
            if sol.contains("==") {
                return Ok(()); // an implicit solution
            }
            let (l, r) = split_eq(&f[0]);
            let mut t = session(p);
            run(&mut t, &format!("{} = {}", f[1], sol))?;
            run(&mut t, &format!("res__ = ({}) - ({})", l, r))?;
            if !residual_ok(&mut t, "res__", &f[2], p)? {
                return Err(format!("{} misses the equation", sol));
            }
        }
        "sys" => {
            let call = if f.len() > 3 {
                format!("dsolve({}, {}, {}, {}, {})", f[0], f[1], f[2], f[3], f[4])
            } else {
                format!("dsolve({}, {}, {})", f[0], f[1], f[2])
            };
            let sol = run(&mut s, &call)?;
            let names: Vec<&str> = f[1]
                .trim_matches(|c| c == '[' || c == ']')
                .split(',')
                .map(|v| v.trim())
                .collect();
            let mut t = session(p);
            run(&mut t, &format!("S__ = {}", sol))?;
            for (i, v) in names.iter().enumerate() {
                run(&mut t, &format!("{} = S__({})", v, i + 1))?;
            }
            let eqs: Vec<String> = split_top(f[0].trim_matches(|c| c == '[' || c == ']'));
            for eq in eqs {
                let (l, r) = split_eq(&eq);
                if !residual_ok(&mut t, &format!("(({}) - ({}))", l, r), &f[2], p)? {
                    return Err(format!("{} misses {}", sol, eq));
                }
            }
        }
        "pde" => {
            let call = if f[3] == "[]" {
                format!("dsolve({}, {}, {})", f[0], f[1], f[2])
            } else {
                format!("dsolve({}, {}, {}, {})", f[0], f[1], f[2], f[3])
            };
            let sol = run(&mut s, &call)?;
            if sol.contains("sum(") {
                // a Fourier series: it must read back as a sum
                let mut t = session(p);
                run(&mut t, &format!("{} = {}", f[1], sol))?;
                return Ok(());
            }
            let vars: Vec<&str> = f[2]
                .trim_matches(|c| c == '[' || c == ']')
                .split(',')
                .map(|v| v.trim())
                .collect();
            let (l, r) = split_eq(&f[0]);
            let mut t = session(p);
            if vars.len() > 2 {
                run(&mut t, "F(s, r) := exp(s/3)*cos(r/2)")?;
            } else {
                run(&mut t, "F(s) := exp(s/3)")?;
            }
            run(&mut t, "G(s) := sin(s)")?;
            run(&mut t, &format!("{} = {}", f[1], sol))?;
            for x in points(p) {
                let mut e = format!(
                    "subs(subs(({}) - ({}), {}, {}), {}, {})",
                    l,
                    r,
                    vars[0],
                    x,
                    vars[1],
                    x + 1.0 / 7.0
                );
                if let Some(z) = vars.get(2) {
                    e = format!("subs({}, {}, {})", e, z, x + 3.0 / 11.0);
                }
                let v = number(&mut t, &format!("abs(eval({}))", subs_lets(&e, p)))?;
                if !small(v, 1.0) {
                    return Err(format!("{} misses the equation by {}", sol, v));
                }
            }
        }
        k => return Err(format!("unknown kind {}", k)),
    }
    Ok(())
}

fn split_top(s: &str) -> Vec<String> {
    let mut out = vec![];
    let (mut depth, mut cur) = (0, String::new());
    for c in s.chars() {
        match c {
            '(' | '[' => depth += 1,
            ')' | ']' => depth -= 1,
            ',' if depth == 0 => {
                out.push(cur.trim().to_string());
                cur.clear();
                continue;
            }
            _ => {}
        }
        cur.push(c);
    }
    out.push(cur.trim().to_string());
    out
}

/// check one problem in its own thread, giving up after two minutes
fn check_timed(p: &Problem) -> Result<(), String> {
    let (tx, rx) = std::sync::mpsc::channel();
    let q = Problem {
        kind: p.kind.clone(),
        id: p.id.clone(),
        f: p.f.clone(),
        dom: p.dom,
        lets: p.lets.clone(),
        assume: p.assume.clone(),
    };
    std::thread::Builder::new()
        .stack_size(256 << 20)
        .spawn(move || {
            let _ = tx.send(check(&q));
        })
        .unwrap();
    rx.recv_timeout(std::time::Duration::from_secs(120))
        .unwrap_or_else(|_| Err("timed out".into()))
}

/// check every problem, spread over the machine's cores
fn check_all(ps: &[Problem]) -> Vec<Result<(), String>> {
    let n = std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(4);
    let next = std::sync::atomic::AtomicUsize::new(0);
    let out = std::sync::Mutex::new((0..ps.len()).map(|_| Ok(())).collect::<Vec<_>>());
    std::thread::scope(|sc| {
        for _ in 0..n {
            std::thread::Builder::new()
                .spawn_scoped(sc, || {
                    loop {
                        let i = next.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
                        if i >= ps.len() {
                            break;
                        }
                        let t = std::time::Instant::now();
                        let r = check_timed(&ps[i]);
                        if t.elapsed().as_secs() > 10 {
                            eprintln!("slow: {} took {} s", ps[i].id, t.elapsed().as_secs());
                        }
                        out.lock().unwrap()[i] = r;
                    }
                })
                .unwrap();
        }
    });
    out.into_inner().unwrap()
}

#[test]
fn every_problem_is_solved() {
    let ps = problems("problems.txt");
    assert!(ps.len() >= 400, "{} problems", ps.len());
    let fails: Vec<String> = ps
        .iter()
        .filter_map(|p| {
            check(p)
                .err()
                .map(|e| format!("{} {}: {}", p.kind, p.id, e))
        })
        .collect();
    assert!(
        fails.is_empty(),
        "{} of {} problems fail:\n{}",
        fails.len(),
        ps.len(),
        fails.join("\n")
    );
}

/// The second, harder set (tests/bench/problems2.txt): every problem not listed in
/// tests/bench/open2.txt must be solved, and a listed one that is solved now must be
/// taken off the list.
#[test]
fn second_set_is_solved() {
    let ps = problems("problems2.txt");
    let open_text = std::fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/tests/bench/open2.txt"
    ))
    .unwrap_or_default();
    let open: Vec<&str> = open_text
        .lines()
        .map(|l| l.split('#').next().unwrap().trim())
        .filter(|l| !l.is_empty())
        .collect();
    let results = check_all(&ps);
    let mut fails = vec![];
    let mut solved_open = vec![];
    for (p, r) in ps.iter().zip(results) {
        match r {
            Err(e) if !open.contains(&p.id.as_str()) => {
                fails.push(format!("{} {}: {}", p.kind, p.id, e))
            }
            Ok(()) if open.contains(&p.id.as_str()) => solved_open.push(p.id.clone()),
            _ => {}
        }
    }
    eprintln!(
        "second set: {} of {} solved",
        ps.len() - open.len() + solved_open.len() - fails.len(),
        ps.len()
    );
    assert!(
        fails.is_empty(),
        "{} of {} problems fail:\n{}",
        fails.len(),
        ps.len(),
        fails.join("\n")
    );
    assert!(
        solved_open.is_empty(),
        "solved now, take them off tests/bench/open2.txt: {}",
        solved_open.join(" ")
    );
}

/// The third set (tests/bench/problems3.txt): every problem not listed in
/// tests/bench/open3.txt must be solved, and a listed one that is solved now must be
/// taken off the list.
#[test]
fn third_set_is_solved() {
    let ps = problems("problems3.txt");
    let open_text = std::fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/tests/bench/open3.txt"
    ))
    .unwrap_or_default();
    let open: Vec<&str> = open_text
        .lines()
        .map(|l| l.split('#').next().unwrap().trim())
        .filter(|l| !l.is_empty())
        .collect();
    let results = check_all(&ps);
    let mut fails = vec![];
    let mut solved_open = vec![];
    for (p, r) in ps.iter().zip(results) {
        match r {
            Err(e) if !open.contains(&p.id.as_str()) => {
                fails.push(format!("{} {}: {}", p.kind, p.id, e))
            }
            Ok(()) if open.contains(&p.id.as_str()) => solved_open.push(p.id.clone()),
            _ => {}
        }
    }
    eprintln!(
        "third set: {} of {} solved",
        ps.len() - open.len() + solved_open.len() - fails.len(),
        ps.len()
    );
    assert!(
        fails.is_empty(),
        "{} of {} problems fail:\n{}",
        fails.len(),
        ps.len(),
        fails.join("\n")
    );
    assert!(
        solved_open.is_empty(),
        "solved now, take them off tests/bench/open3.txt: {}",
        solved_open.join(" ")
    );
}
