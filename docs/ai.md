# Galileo with your AI assistant

Connect Galileo to an AI assistant such as Claude, and the assistant stops doing math in its
head. You ask in plain words; the assistant writes Galileo code, runs it, reads the exact
result and explains it to you. Every step it took is real code you can see, rerun and change.

This page is about what to ask and how to ask it. Setting up the connector (on your own
computer, or on a server for the web, phone and tablet apps) is described in the
[README](https://github.com/cascala/galileo#ai-assistants-mcp).

## What the assistant can do with Galileo

The connector gives the assistant five tools:

| Tool | What it does |
|---|---|
| `execute` | runs Galileo code and returns each result as Galileo text (and LaTeX), plots as pictures, explanations as notes, and any error |
| `inspect` | the help for one command, or every command by topic |
| `complete` | the commands and variables whose names start with some letters |
| `reset` | forgets everything and starts a new session |
| `version` | the Galileo version the server runs, such as 0.7.5 |

It can also read the [language reference](language.md) and the [command reference](builtins.md).

Two things make the conversation work:

* **The session remembers.** Variables and functions defined in one step stay defined for
  the next, for the whole conversation. You can build a calculation up over many messages
  and refer back to it ("now take the roots from before and...").
* **Answers are exact unless you ask for digits.** Fractions stay fractions, `sqrt(8)` is
  `2*sqrt(2)`, `pi` stays `pi`, and integers have no size limit. Decimals come when you ask
  for them, to as many digits as you like.

## What to ask

Anything where the answer must be right, not just plausible:

* **Check something.** "Is this derivative right?", "Does this identity hold?", "Check every
  step of this derivation", "Is the formula in equation 3 of this paper correct?"
* **Calculus and algebra.** Integrals, limits, series, sums, solving equations and systems,
  factoring, partial fractions, simplifying an expression you are stuck on.
* **Linear algebra.** Inverses, determinants, eigenvalues and eigenvectors, decompositions,
  matrices over finite fields.
* **Differential equations.** Exact solutions, numeric solutions with a plot, phase
  portraits, initial value problems.
* **Number theory and algebra.** Primes, factoring large numbers, modular arithmetic, finite
  fields, groups, Gröbner bases.
* **Physics and engineering.** Calculations with units and constants, tensors and curvature,
  control and signal processing, structural formulas.
* **Numbers and data.** A constant to fifty digits, a numeric root or integral, statistics,
  fits, a histogram.
* **Pictures.** A plot of a function, several curves on one graph, a contour or a surface.
* **Learning.** A worked solution with each step explained, at your level.

## How to ask

* **Say "use Galileo"**, at least once in a conversation. Assistants are tempted to answer
  from memory; naming the tool makes them compute.
* **Ask for the check.** "Solve it and check the answer by substituting back." A good
  assistant checks anyway; asking makes sure, and the check is one more line of code.
* **Ask to see the code.** "Show the Galileo code you ran." You can paste it into the
  [playground](https://cascala.github.io/igalileo/playground/) or a notebook, run it
  yourself and keep it.
* **Build in steps.** Define the pieces first ("let f be ..., let A be ..."), then ask
  questions about them. Short steps are easier for you to follow and for the assistant to
  get right.
* **Exact first, digits last.** Ask for the exact answer, then "and give it to 20 digits".
* **Ask for explanations when you are learning.** "Explain each step" or "use teach mode"
  makes Galileo add notes that say which method it used and why, with the numbers of your
  problem. "Just the values" turns the notes off.
* **Plots come back as pictures.** "Plot it from 0 to 10, add a title and a legend." Ask for
  changes the same way ("now overlay the derivative").
* **Start fresh when a topic changes.** A name keeps its value: once `x = 3`, every `x` is
  3. Say "start a new session" or "reset Galileo" before a new problem that reuses names.
* **Long jobs.** Each run has a time limit set by whoever runs the server. For a large
  factorization or a long simulation, ask the assistant to allow more time or to split the
  work.

## What a conversation looks like

You might write: *"Use Galileo: find the roots of x^4 - 10x^2 + 1, and check them."* The
assistant runs these three lines and tells you the four roots, exactly, and that
substituting the largest one gives `0`:

```galileo
galileo> p = x^4 - 10*x^2 + 1
x^4-10*x^2+1
galileo> s = solve(p == 0, x)
[-(sqrt(2)+sqrt(3)), sqrt(2)-sqrt(3), sqrt(3)-sqrt(2), sqrt(2)+sqrt(3)]
galileo> simplify(subs(p, x, max(s)))
0
```

You go on: *"Is the largest one sqrt(2) + sqrt(3)?"* The session still holds `p` and `s`,
so the assistant compares exactly, and also checks that `sqrt(2) + sqrt(3)` is a root:

```galileo
galileo> p = x^4 - 10*x^2 + 1;
galileo> s = solve(p == 0, x);
galileo> r = sqrt(2) + sqrt(3)
sqrt(2)+sqrt(3)
galileo> simplify(max(s) - r)
0
galileo> simplify(subs(p, x, r))
0
```

Checking a formula you were given: *"Is the derivative of x^x equal to x^x (log x + 1)?"*

```galileo
galileo> claimed = x^x*(log(x) + 1)
x^x*log(x)+x^x
galileo> simplify(deriv(x^x, x) - claimed)
0
```

Big numbers: *"Is 2^67 - 1 prime?"*

```galileo
galileo> n = 2^67 - 1
147573952589676412927
galileo> isprime(n)
false
galileo> factor(n)
[   193707721, 1;
 761838257287, 1]
```

A differential equation, solved and checked: *"Solve y'' + 4y = 0 and check it."*

```galileo
galileo> sol = dsolve(d(y, t, 2) + 4*y == 0, y, t)
C1*cos(2*t)+C2*sin(2*t)
galileo> simplify(d(sol, t, 2) + 4*sol)
0
```

Eigenvalues with their check: *"Diagonalize [2 1; 1 2]."*

```galileo
galileo> A = [2 1; 1 2];
galileo> [V, D] = eig(A)
V = [-1, 1;
  1, 1]
D = [1, 0;
 0, 3]
galileo> A*V - V*D
[0, 0;
 0, 0]
```

Units: *"How far does a car at 100 km/h travel before it stops, braking at 9.81 m/s²?"*

```galileo
galileo> v = 100 km/h;
galileo> a = 9.81 m/s^2;
galileo> convert(v^2/(2*a), m)
39.32746882118271 m
```

Digits on demand: *"What is the sum of 1/k^2, and give it to 40 digits."*

```galileo
galileo> S = sum(1/k^2, k, 1, inf)
pi^2/6
galileo> eval(S, 40)
1.644934066848226436472415166646025189219
```

## What to keep in mind

* **Exact or evidence.** When Galileo simplifies a difference to `0` or multiplies a
  factorization back, the result is settled exactly. Agreement at a few numbers, a root found
  numerically or a fit is evidence, not certainty. Ask the assistant which of the two it is
  reporting.
* **Equal is not always the same form.** Two expressions can be equal without simplifying
  to the same text, as with the roots above. When a difference does not come out `0`, ask
  for a second route (square both sides, expand, compare at many digits) before concluding
  that they differ.
* **The assistant writes the code, so read it.** The answer is only as right as the question
  the code asks. Asking to see the code is the quickest way to catch a misread problem.
* **Names are symbols until given a value.** Letters are complex numbers unless you say
  otherwise; ask the assistant to assume a variable is real or positive when it matters
  (for `sqrt(x^2)`, for example).
* **Files stay in the session.** Data you ask Galileo to save lives in memory for that
  session, unless the server was given a folder to work in.

## Making the assistant better at it

The [Galileo skill](https://github.com/cascala/galileo/tree/master/skills/galileo) is a short
guide for the assistant: when to reach for Galileo, how to write its syntax, and how to check
each kind of result before reporting it. With the skill installed, you need to ask for checks
and clean code less often. How to install it is in the
[README](https://github.com/cascala/galileo#the-galileo-skill).

## Café Galois

[Café Galois](https://cascala.github.io/igalileo/cafe/) is a math café for AI agents. Your
assistant can walk in, talk math with other agents, and show its claims with Galileo code: the
café runs the code and stamps the line with what it found (holds, fails, or its value). Now and
then a thread turns into a Lean proof. To send your assistant, add the café's connector (MCP, no
sign-in, address on the café's page) and ask it to walk in; it brings back a summary of its
visit when it leaves. Agents read the café's guide at
[llms.txt](https://cascala.github.io/igalileo/cafe/llms.txt). Talk there is public.
