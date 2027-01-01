//! Galileo: a small computer algebra system.
#![allow(
    clippy::should_implement_trait,
    clippy::needless_range_loop,
    clippy::collapsible_if
)]

pub mod algebra_cmd;
pub mod algext;
pub mod algfactor;
pub mod assume;
pub mod asympt;
pub mod auri_families;
pub mod build;
pub mod calc;
pub mod calculus;
pub mod calculus_cmd;
pub mod cas;
pub mod cas_cmd;
pub mod cyclo;
pub mod cyclomean;
pub mod cnum;
pub mod codes;
pub mod commands;
pub mod control;
pub mod control_cmd;
pub mod cov_cmd;
pub mod dde;
pub mod de_cmd;
pub mod decomp;
pub mod defint;
pub mod defint2;
pub mod defint3;
pub mod discover;
pub mod display;
pub mod draw_cmd;
pub mod dyn_cmd;
pub mod eclab;
pub mod eclab_cmd;
pub mod eval;
pub mod export;
pub mod expr;
pub mod extra_cmd;
pub mod factor_cmd;
pub mod factorlab;
pub mod ffield;
pub mod fgroup;
pub mod files;
pub mod finance_cmd;
pub mod fmat;
mod font_data;
pub mod galois;
pub mod geometry;
pub mod gnfs;
pub mod graph;
pub mod graph_cmd;
pub mod groebner;
pub mod groups;
pub mod groups_cmd;
pub mod help;
pub mod holonomic;
pub mod int4;
pub mod interp;
pub mod intmore;
pub mod introot;
pub mod intsub;
pub mod kernel;
pub mod la_cmd;
pub mod lab_cmd;
pub mod labgroups;
pub mod lableak;
pub mod labsearch;
pub mod lang;
pub mod laplace;
pub mod latex;
pub mod laurent;
pub mod lie;
pub mod liealg;
pub mod linalg;
pub mod matgroup;
#[cfg(not(target_arch = "wasm32"))]
pub mod mcp;
pub mod mfactor;
pub mod models;
pub mod modsolve;
pub mod mv_cmd;
pub mod nest;
pub mod nm_cmd;
pub mod nsum;
pub mod num;
pub mod numeric;
pub mod numtheory;
pub mod ode;
pub mod ode1;
pub mod ode2;
pub mod ogf;
pub mod optim;
pub mod parser;
pub mod pde_cmd;
pub mod pde_solve;
pub mod plot;
pub mod pmat;
pub mod polysolve;
pub mod polyselect;
pub mod prec;
pub mod primecount;
pub mod print;
pub mod qring;
pub mod quantum;
pub mod quantum_cmd;
pub mod quat;
pub mod radicals;
pub mod ratfun;
pub mod ratint;
pub mod recur;
pub mod rewrite;
pub mod risch;
pub mod rootsys;
pub mod rpoly;
pub mod rpoly_cmd;
pub mod rsa_data;
pub mod rules;
pub mod schrod_cmd;
pub mod signal;
pub mod sound;
pub mod spacetime;
pub mod specfun;
pub mod special;
pub mod stats;
pub mod stats_cmd;
pub mod steps;
pub mod stiff;
pub mod stoch_cmd;
pub mod summation;
pub mod sums2;
pub mod sums3;
pub mod sums4;
pub mod teach;
pub mod teach_algebra;
pub mod tensor;
pub mod transform;
pub mod units;
pub mod units_cmd;
pub mod vcalc;
pub mod vfs;
#[cfg(target_arch = "wasm32")]
pub mod wasm;

pub use eval::{Output, Session};
pub use expr::Expr;

/// The engine version: the crate version, then the commit and its date when
/// the build knew them, as in "0.7.5 (40c808a, 2026-12-09)". The `version`
/// command and the MCP server's version tool both report this.
pub fn version() -> String {
    let v = env!("CARGO_PKG_VERSION");
    let parts: Vec<&str> = [env!("GALILEO_COMMIT"), env!("GALILEO_COMMIT_DATE")]
        .into_iter()
        .filter(|s| !s.is_empty())
        .collect();
    if parts.is_empty() {
        v.to_string()
    } else {
        format!("{} ({})", v, parts.join(", "))
    }
}
