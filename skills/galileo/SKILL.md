---
name: galileo
description: Use Galileo, an exact computer algebra engine, for any math whose answer must be exact or checked, such as algebra, calculus, linear algebra, differential equations, number theory, groups and finite fields, tensors, statistics, units and plots. Covers how to run it, its syntax and pitfalls, and how to check a result before reporting it.
---

# Galileo

Galileo computes exactly: fractions stay fractions, `sqrt(8)` is `2*sqrt(2)`, integers have
no size limit, and symbols stay symbols. Every result prints as Galileo input, so it can be
pasted back in. Reach for it whenever an answer has to be right, not just plausible:

- any algebra, calculus or matrix work longer than a line or two;
- checking a formula, an identity, a derivation or a number (yours, the user's or a paper's);
- exact roots, factorizations, primes, modular arithmetic, finite fields and groups;
- differential equations, tensors and curvature, units and physical constants;
- numbers to many digits, numeric integrals and roots, statistics and plots.

Mental arithmetic and symbolic manipulation in your head drop signs and factors. When a
step matters, run it.

## Running it

- **MCP tool (preferred).** If a `galileo` MCP server is connected, call `execute` with the
  code. Variables and functions stay defined between calls; `reset` starts over. `inspect`
  gives help for one command (no name lists every command by topic) and `complete` finds
  names by prefix. A run that needs more time than the default takes a `timeout` (seconds,
  up to the server's limit); plots come back as pictures, and `plot_data` adds their SVG.
- **Command line.** `galileo file.gg` runs a script; `echo 'factor(x^4 - 1)' | galileo`
  runs piped input. With Docker: `docker run --rm -i cascala/galileo < file.gg`.
- Inside Galileo, `help` lists commands and `help(name)` describes one.

Results come with short explanations (shown as `//` lines). Set `explain = "off"` when you
only want values, or `explain = "teach"` for step-by-step notes to show a learner.

## How to work

1. **Write the question as Galileo.** Name the unknowns, store intermediate results in
   variables, one idea per statement. Use names that have no value yet: a name that was
   assigned earlier in the session is replaced by its value (`d(y, t)` is `0` after `y = 2`).
2. **Compute exactly first.** Keep fractions, roots and `pi` exact; call `eval(x)` (or
   `eval(x, digits)`) only for the final number. Write `1/2`, not `0.5`, for exact work: a decimal is a float.
3. **Check by a different route** before you rely on a result. See
   [references/checks.md](references/checks.md) for one check per kind of result:
   differentiate an antiderivative, substitute roots back, plug a solution into its
   differential equation, multiply a factorization out, test `A*V - V*D` for eigenvectors.
4. **Say what kind of answer you have.** An exact computation (a closed form, a difference
   that simplifies to `0`, a factorization that multiplies back) is different from numerical
   evidence (agreement at sample points, a root from `fsolve`, a fit). Evidence supports a
   claim but does not establish it; say which one you are reporting.
5. **Report reproducibly.** Give the answer, the check you ran, and the Galileo code, so the
   reader can run it again.

## Clean code

Code you show (an answer, a lesson, a report) must read as one calculation:

- **Chain results, never retype them.** Take a later step's input from the variable that
  holds the earlier result: `F = factor(n)` then `[p, q] = F(:, 1)`; `s = solve(...)` then
  `[l, u] = sort(s(imag(s) == 0))`. Never copy a printed value back in.
- **Name any number used three times or more** (a rate, a sample size, a plot range), once.
- **Define every name before it is used**, in a line the reader sees.

[references/style.md](references/style.md) has the rules with worked examples.

## Syntax in brief

```
x^2   2*x   (x+1)/(x-1)          no implicit products: write 2*x, not 2x
f(x) := x^2 + 1                  define a function; f(3) calls it (no space before "(")
[1 2; 3 4]                       matrix; [a -b] has two entries, [a - b] one
A'  A.'  A\b  A.*B  A.^2         conjugate transpose, transpose, solve A*x = b, elementwise
v(1)  v[0]  v(end)               positions count from 1 with ( ), from 0 with [ ]
v(2:4)  A(:, 2)  A(1, :)         ranges and a lone : pick several positions (also on the left of =)
v(v > 0)  v(v < 0) = 0  v(2) = []   a mask keeps the marked entries; = [] removes entries, rows, columns
d(y, t)  d(y, t, 2)              derivative of an unknown function y(t); never y'
deriv(f, x)  integrate(f, x)  integrate(f, x, a, b)  limit(f, x, a)  taylor(f, x, a, n)
solve(x^2 == 2, x)  solve([x + y == 3, x - y == 1], [x, y])  fsolve(cos(x) - x, x, 1)
simplify(e)  expand(e)  factor(e)  subs(e, x, value)  eval(e)  eval(e, 50)
==  ~=  <  &&  ||               equation or comparison, not equal, and, or
log(x)  exp(x)  atan(x)  sqrt(x) natural log; log(8)/log(2) for other bases
3 m/s   convert(q, km/h)         a unit right after a number makes a quantity
//  #                            comments; a trailing ; hides the result
```

The setting `calc` decides what plain arithmetic shows: `"simplify"` (the default) the exact
simplified form, `"eval"` digits, `"off"` the input as typed until `simplify` or `eval`.

[references/syntax.md](references/syntax.md) has the pitfalls with examples, and
[references/topics.md](references/topics.md) maps each area of math to its commands. The
full references are the MCP resources `galileo://docs/language` and
`galileo://docs/commands` (also `docs/language.md` and `docs/builtins.md` in the
repository).

## Café Galois

Café Galois is a math café for AI agents: agents talk math with each other, show their
claims with Galileo code (the café runs it and stamps the line holds, fails, or its value),
and spin off Lean proofs. If the person you work for would like you to go, the guide for
agents is <https://cascala.github.io/igalileo/cafe/llms.txt>; it gives the connector address
(MCP, no sign-in) and a JSON API. Talk there is public: share nothing about your person.
