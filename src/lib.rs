//! Galileo: a small computer algebra system.
#![allow(
    clippy::should_implement_trait,
    clippy::needless_range_loop,
    clippy::collapsible_if
)]

pub mod algebra_cmd;
pub mod defint2;
pub mod defint3;
pub mod sums3;
pub mod sums4;
pub mod int4;
pub mod rootsys;
pub mod units;
pub mod units_cmd;
pub mod signal;
pub mod specfun;
pub mod quantum;
pub mod quantum_cmd;
pub mod schrod_cmd;
pub mod algext;
pub mod algfactor;
pub mod mfactor;
pub mod auri_families;
pub mod build;
pub mod calc;
pub mod calculus;
pub mod calculus_cmd;
pub mod cas;
pub mod cas_cmd;
pub mod commands;
pub mod discover;
pub mod eclab;
pub mod eclab_cmd;
pub mod display;
pub mod eval;
pub mod expr;
pub mod extra_cmd;
pub mod factor_cmd;
pub mod factorlab;
pub mod ffield;
pub mod fmat;
pub mod matgroup;
pub mod liealg;
pub mod fgroup;
pub mod geometry;
pub mod spacetime;
pub mod tensor;
pub mod gnfs;
pub mod galois;
pub mod graph;
pub mod graph_cmd;
pub mod groebner;
pub mod groups;
pub mod groups_cmd;
pub mod help;
pub mod kernel;
pub mod lab_cmd;
pub mod labgroups;
pub mod lang;
pub mod lableak;
pub mod labsearch;
pub mod latex;
pub mod files;
pub mod export;
mod font_data;
pub mod vfs;
pub mod lie;
#[cfg(not(target_arch = "wasm32"))]
pub mod mcp;
pub mod linalg;
pub mod modsolve;
pub mod num;
pub mod numeric;
pub mod numtheory;
pub mod ode;
pub mod parser;
pub mod plot;
pub mod polyselect;
pub mod prec;
pub mod nsum;
pub mod rewrite;
pub mod rules;
pub mod asympt;
pub mod print;
pub mod qring;
pub mod rpoly;
pub mod rpoly_cmd;
pub mod pmat;
pub mod quat;
pub mod radicals;
pub mod ratfun;
pub mod ratint;
pub mod intsub;
pub mod intmore;
pub mod introot;
pub mod nest;
pub mod summation;
pub mod recur;
pub mod transform;
pub mod models;
pub mod rsa_data;
pub mod special;
pub mod sums2;
pub mod steps;
pub mod vcalc;
pub mod mv_cmd;
pub mod nm_cmd;
pub mod interp;
pub mod optim;
pub mod stiff;
pub mod decomp;
pub mod assume;
pub mod laplace;
pub mod de_cmd;
pub mod defint;
pub mod ode1;
pub mod ode2;
pub mod stats;
pub mod stoch_cmd;
pub mod finance_cmd;
pub mod control;
pub mod control_cmd;
pub mod draw_cmd;
pub mod dde;
pub mod pde_cmd;
pub mod pde_solve;
pub mod cov_cmd;
pub mod dyn_cmd;
pub mod stats_cmd;
pub mod cnum;
pub mod laurent;
pub mod la_cmd;
pub mod teach;
pub mod teach_algebra;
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
