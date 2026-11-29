//! Commands for the calculus sequence: converges, riemannsum, riemannplot

use crate::calculus;
use crate::eval::Session;
use crate::parser::Node;

type R<T> = Result<T, String>;

fn name(n: &Node, what: &str) -> R<String> {
    match n {
        Node::Ident(s) => Ok(s.clone()),
        _ => Err(format!("{} must be a variable name", what)),
    }
}

impl Session {
    pub(crate) fn calculus_call(&mut self, f: &str, args: &[Node]) -> Option<R<crate::expr::Expr>> {
        Some(match f {
            "converges" => self.converges_cmd(args),
            "riemannsum" | "riemannplot" => self.riemann_cmd(f, args),
            _ => return None,
        })
    }

    fn converges_cmd(&mut self, args: &[Node]) -> R<crate::expr::Expr> {
        let [a, n] = args else {
            return Err("usage: converges(a, n): whether the series of the terms a, for n = 1, 2, 3, ..., converges".into());
        };
        let n = name(n, "converges(a, n): n")?;
        let a = self.eval_hidden(a, std::slice::from_ref(&n))?;
        let (yes, why) = calculus::converges(&a, &n)?;
        let md = if self.teaching() {
            format!("{}\n\n**Tests to try, in order.** Do the terms go to 0 (if not, it diverges)? Do they alternate in sign and shrink? Compare the ratio of consecutive terms with 1; compare with 1/{n}^p (converges for p > 1) or with a geometric series; compare with an integral.", why)
        } else {
            why.split("\n\n").next().unwrap_or("").to_string()
        };
        self.note2(crate::teach::plain(&md), md);
        Ok(crate::expr::Expr::Bool(yes))
    }

    fn riemann_cmd(&mut self, f: &str, args: &[Node]) -> R<crate::expr::Expr> {
        let usage = format!("usage: {}(f, x, a, b, n) or {}(f, x, a, b, n, rule) with rule \"left\", \"right\", \"mid\" (the default), \"trap\" or \"simpson\"", f, f);
        if args.len() != 5 && args.len() != 6 {
            return Err(usage);
        }
        let x = name(&args[1], &format!("{}(f, x, ...): x", f))?;
        let fx = self.eval_hidden(&args[0], std::slice::from_ref(&x))?;
        let a = self.eval(&args[2])?;
        let b = self.eval(&args[3])?;
        let n = self
            .eval(&args[4])?
            .num()
            .and_then(|v| v.as_int())
            .filter(|k| (1..=100_000).contains(k))
            .ok_or_else(|| format!("{}: n, the number of pieces, is a whole number from 1 to 100000", f))? as usize;
        let rule = match args.get(5) {
            None => "mid".to_string(),
            Some(Node::Str(s) | Node::Ident(s)) if calculus::RULES.contains(&s.as_str()) => s.clone(),
            Some(_) => return Err(format!("{}: the rule is \"left\", \"right\", \"mid\", \"trap\" or \"simpson\"", f)),
        };
        let r = calculus::riemann(&fx, &x, &a, &b, n, &rule, self.teaching())?;
        self.note2(crate::teach::plain(&r.note), r.note.clone());
        if f == "riemannsum" {
            return Ok(r.value);
        }
        let (af, bf) = (crate::numeric::value(&a), crate::numeric::value(&b));
        Ok(calculus::figure_expr(calculus::riemann_figure(&fx, &x, af, bf, n, &rule)))
    }
}
