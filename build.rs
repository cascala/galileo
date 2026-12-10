//! Records the commit and its date for `version`, when they can be found:
//! from GALILEO_COMMIT / GALILEO_COMMIT_DATE (set by the Docker build, which
//! has no .git) or from git. Without either, version shows the crate version only.

use std::process::Command;

fn git(args: &[&str]) -> Option<String> {
    let out = Command::new("git").args(args).output().ok()?;
    if !out.status.success() {
        return None;
    }
    let s = String::from_utf8(out.stdout).ok()?.trim().to_string();
    (!s.is_empty()).then_some(s)
}

fn main() {
    println!("cargo:rerun-if-env-changed=GALILEO_COMMIT");
    println!("cargo:rerun-if-env-changed=GALILEO_COMMIT_DATE");
    println!("cargo:rerun-if-changed=.git/HEAD");
    println!("cargo:rerun-if-changed=.git/packed-refs");
    if let Ok(head) = std::fs::read_to_string(".git/HEAD") {
        if let Some(r) = head.trim().strip_prefix("ref: ") {
            println!("cargo:rerun-if-changed=.git/{}", r);
        }
    }
    let env = |k: &str| std::env::var(k).ok().filter(|v| !v.trim().is_empty());
    let commit = env("GALILEO_COMMIT").or_else(|| git(&["rev-parse", "HEAD"]));
    let date = env("GALILEO_COMMIT_DATE").or_else(|| {
        commit
            .as_ref()
            .and_then(|c| git(&["log", "-1", "--format=%cs", c]))
    });
    let commit: String = commit.unwrap_or_default().chars().take(7).collect();
    println!("cargo:rustc-env=GALILEO_COMMIT={}", commit);
    println!(
        "cargo:rustc-env=GALILEO_COMMIT_DATE={}",
        date.unwrap_or_default()
    );
}
