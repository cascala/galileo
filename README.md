# Galileo

The open math engine for AI agents and the people who work with them. Galileo is a free computer algebra system, written in Rust: exact answers you can check, in your browser, in notebooks, or through your AI assistant.

**▶ [Try Galileo in your browser](https://cascala.github.io/igalileo/)**: nothing to install. Open the [playground](https://cascala.github.io/igalileo/playground/), start the [quick tour](https://cascala.github.io/igalileo/playground/#lesson/galileo-tour), or use [notebooks in JupyterLite](https://cascala.github.io/igalileo/lab/lab/index.html).

**Follow** a math puzzle a day, each with its worked answer in Galileo, as @mathgalileo on [Bluesky](https://bsky.app/profile/mathgalileo.bsky.social) and [Threads](https://www.threads.net/@mathgalileo).

**Questions, ideas or something you made with Galileo?** Join the [Discussions](https://github.com/cascala/galileo/discussions).

![Galileo in the browser playground: a derivative, an integral, a quadratic solved exactly, a symbolic matrix inverse, a factored Mersenne number and a plot](docs/images/playground.png)

Galileo has a short, plain syntax (`deriv(x^3, x)`, `[a b; c d]`, `[L, U, P] = lu(A)`, ...),
and everything is symbolic and exact unless you ask for numbers. The engine is built on a few ideas:

* **Exact numbers.** Integers and fractions are exact rationals: `1/3 + 2/6` is `2/3`,
  `sqrt(8)` is `2*sqrt(2)`, and they have no size limit: `2^521 - 1` keeps all 157 digits
  (small numbers use i128, larger ones switch to big integers automatically and never turn
  into floats). Decimals like `0.5` are floats, and floats are contagious.
* **Canonical forms.** Every expression is built through smart constructors that flatten
  sums and products, fold numbers, collect like terms and powers, and sort operands. So
  `8*y*u*y*u*y^5*y*u*u^6*r*y*7*y` is simply `56*r*u^9*y^10`, with no hand-written
  pattern rules.
* **Small core.** Subtraction is `a + (-1)*b`, division is `a * b^-1`, `exp(x)` is `e^x`.
  The printer turns these back into `-`, `/` and `exp`, and its output can be pasted back in.
* **Values, not statements.** The parser produces a syntax tree; functions are looked up by
  name at evaluation time, so `sinx` is just a variable and adding a function is one match arm.
  Unknown names are errors, except names applied to variables, like `a(t)` or `rho(t)`, which are
  undefined functions: `deriv(a(t)^2, t)` is `2*a(t)*d(a, t)`.
* **Rational-function simplification.** `simplify` puts expressions over a common
  denominator, cancels polynomial factors exactly, and rewrites `sin^2` as `1-cos^2` where
  that helps. Curvature results come out tidy (the Kerr Ricci tensor is zero in about 2 s).
* **Late binding.** A variable holds an expression, and names in it are looked up again when
  it is used: after `f = a*x; a = 2`, `f` is `2*x`.

## Install

With [Homebrew](https://brew.sh), on macOS or Linux:

```
brew install cascala/galileo/galileo
```

It builds Galileo from source, which takes a few minutes the first time.
`brew upgrade galileo` gets the next release.

## Try it

```
galileo               # interactive prompt
galileo file.gg       # run a file
galileo -i file.gg    # run a file, then keep the prompt open
```

```
galileo> deriv(sin(x)/x^2, x)
cos(x)/x^2-2*sin(x)/x^3
galileo> simplify(ans)
(x*cos(x)-2*sin(x))/x^3
galileo> A = [a b; c d]; inv(A)
d/(a*d-b*c)	-b/(a*d-b*c)
-c/(a*d-b*c)	a/(a*d-b*c)
galileo> simplify(cos(y)^2 + sin(y)^2)
1
```

From a checkout of this repository, `cargo run --release --bin galileo` starts the prompt.

Or with Docker, on Intel or Apple Silicon:

```
docker run -it --rm cascala/galileo                          # interactive prompt
docker run --rm -v "$PWD:/work" cascala/galileo file.gg      # run a file
docker run -it --rm -v "$PWD:/work" cascala/galileo -i file.gg  # run it, then the prompt
```

The container sees only the folders you mount: `-v "$PWD:/work"` makes your current
folder its working folder, so `file.gg` and `load(file.gg)` at the prompt find your files.

The `-it` matters for the prompt: without it Docker gives Galileo no terminal, so the
arrow keys and backspace cannot work. At the prompt, left and right move through the
line, up and down step through earlier input, Ctrl-R searches it, Ctrl-C drops the
current input and Ctrl-D (or `exit`) quits. History is kept in `~/.galileo_history`
(or the file named by `GALILEO_HISTORY`). To keep it between container runs, give it a
volume:

```
docker run -it --rm -v galileo-home:/home/galileo cascala/galileo
```

To publish the image for both architectures:

```
docker buildx build --platform linux/amd64,linux/arm64 -t cascala/galileo:0.7.12 -t cascala/galileo:latest --push .
```

Type `help` for the list of commands, and `help(name)` for one of them. A statement ending
in `;` runs without printing its result.

**Reference:** the [language reference](docs/language.md) describes how Galileo is written
(statements, numbers, operators, functions, matrices, strings, lists, records and blocks),
and the [command reference](docs/builtins.md) lists every command with an example.

## Scripts

A script is a text file of Galileo statements, one per line, usually named `*.gg`:

```
// orbit.gg
G = 1; M = 1;
v(r) = sqrt(G*M/r)
plot(v(r), \
     r, 0.5, 5)
```

* `galileo orbit.gg` runs it and prints each result; a statement ending in `;` stays quiet.
* `galileo -i orbit.gg` runs it and then opens the prompt, with everything it defined.
* `load(orbit)` runs it from the prompt or a notebook (`.gg` may be left off; quote names
  with spaces: `load("my orbit.gg")`). A script can load others; names are looked up in
  the current folder, then next to the loading script.
* An error stops the script and says where: `orbit.gg:4: unknown function plt`.
  `galileo file.gg` then exits with status 1.
* A statement can span lines: inside `( )` a new line is just space, inside `[ ]` it starts
  a new matrix row, and a line ending in `\` continues on the next one. The prompt waits
  for the rest (`...>`), and pasting a block of lines runs each statement in turn.

## Differential geometry

```
galileo> S = metric.schwarzschild
ds^2 = -(r-r_s)/r*dt^2 + r/(r-r_s)*dr^2 + r^2*dtheta^2 + r^2*sin(theta)^2*dphi^2
galileo> christoffel(S)[1,0,0]
r_s*(r-r_s)/(2*r^3)
galileo> kretschmann(S)
12*r_s^2/r^6
```

* `metric(coords, ds2)` (as in `metric([r phi], dr^2 + r^2*dphi^2)`) or `metric(coords, g)`,
  `metric.name` (minkowski, polar, euclidean, spherical, sphere2, sphere3, schwarzschild,
  torus, hyperbolic, rn, kerr, frw, desitter, ads, rindler), `inducedmetric(embedding, coords)`,
  `recoord` (a metric in new coordinates), `ds2`, `coords`, `nonzero`
* tensors as values: `tensor(g, "ud", components)`, `raise`, `lower`, `contract`, `outer`,
  `symmetrize`, `antisymmetrize`, `covd`, `div`, `grad(f, g)`, `laplacian(f, g)`
* `christoffel` (`christoffelfirst`, `christoffelsecond`), `riemann` (`riemannfirst`,
  `riemannsecond`), `riccitensor`, `ricciscalar`, `einsteintensor`, `einsteinscalar`,
  `schoutentensor`, `weyltensor`, `cottontensor`, `gausscurvature`, `kretschmann`, `geodesics`, `inverse`
* symmetries: `lie(v, t)`, `killingeqs`, `conserved`; matter and gravity: `fluid`, `emtensor`,
  `fieldeqs` (the Friedmann equations are `fieldeqs(metric.frw, fluid(metric.frw, rho(t), p(t)))`)
* surfaces: `secondform`, `meancurvature`, `principal`, `extrinsic`; differential forms:
  `wedge`, `ext`, `hodge`; frames and invariants: `tetrad`, `spinconnection`, `invariants`, `petrov`
* Components are indexed from 0: `g[0,0]`, `riemann(g)[1,0,1,0]`.
* `geodesic(g, x0, v0, s1)` integrates a geodesic and plots it.

## Multivariable calculus and special functions

* `grad`, `div`, `curl`, `laplacian` in Cartesian, polar, cylindrical and spherical
  coordinates; `jacobian`, `hessian`, `potential` (a scalar potential, or `[]`).
* `lineint` (work and arc length), `flux` and `surfint` over parametrized surfaces.
* `critical`, `classify` (second-derivative test), `minimize`/`maximize` (closed interval,
  critical points, or BFGS from a start; with a list of constraints such as
  `[x + y <= 4, x >= 0]`, linear and quadratic programs are solved exactly and other
  problems numerically), `lagrange` (one or more constraints).
* Data: `interp` (linear, nearest, cubic spline, shape-preserving), `spline` (the pieces as
  polynomials), `polyfit` (least squares), `trapz`. Exact data give exact answers.
* `solve` and `fsolve` handle systems: polynomial systems exactly (substitution, factoring,
  resultants; real solutions, and curves of solutions with a free unknown), others by Newton.
* `gamma`, `beta`, `digamma`, `polygamma`, `erf`, `erfc`, `erfi`, `zeta`, `besselj`,
  `bessely`, `besseli`, with exact values (`gamma(7/2)`, `zeta(4)`), derivatives and limits;
  `legendre`, `hermite`, `laguerre`, `chebyshev`, `chebyshevu` polynomials. Integrals of
  `p(x) e^(ax^2+bx+c)` come out with `erf`, and `x^p e^(-kx)` over `[0, inf)` with `gamma`.

## Plots and ODEs

<p>
  <img src="docs/images/surface.png" width="49%" alt="A torus drawn with surface() in the playground, as an interactive 3D plot">
  <img src="docs/images/jupyterlab.png" width="49%" alt="plot(sin(x), cos(x), x, 0, 2*pi) in a JupyterLab notebook">
</p>

`plot`, `parametric`, `plot3d`, `surface`, `parametric3d`, `contour`, `implicitplot`,
`fieldplot`, `odeplot`, `odesolve` and `geodesic`. In the terminal a plot is drawn in text; in a notebook it is an interactive
Plotly chart with an SVG fallback. `odesolve` uses fixed-step RK4, or with a last `"stiff"` an adaptive implicit solver
(Radau, order 5) for stiff systems.

## VS Code

[editors/vscode](editors/vscode) is a VS Code extension: syntax colors for `.gg` files, a
Run File button, and Shift+Enter to send the statement under the cursor to a Galileo prompt.
Build it with `npm install && npx vsce package` there and install the `.vsix`.

## Jupyter

`galileo --kernel` serves a simple line protocol on stdin/stdout (see `src/kernel.rs`):
a header line `execute <length>`, `complete <cursor> <length>` or `inspect <cursor> <length>`,
then the code; each reply is one line of JSON with MIME bundles (text, LaTeX, Markdown, SVG,
Plotly). [iGalileo](https://github.com/cascala/igalileo) wraps it in a small Python ipykernel.

## AI assistants (MCP)

`galileo mcp` is a [Model Context Protocol](https://modelcontextprotocol.io) server, so an AI
assistant can hand its math to Galileo and get exact answers back. It offers five tools:

* `execute` runs Galileo code in a session that keeps its variables and functions between
  calls. Each result comes back as Galileo text (plus LaTeX where it helps), plots come back
  as images (and as SVG and Plotly JSON on request), explanations as separate notes, and
  errors with their message;
* `inspect` gives the help for a command (with no name, the list of commands by topic);
* `complete` lists the commands and variables that start with a prefix;
* `reset` starts a new session;
* `version` gives the Galileo version the server runs.

The language and command references are there as resources too.

What to ask it, and how, with real examples: [Galileo with your AI assistant](docs/ai.md)
(also [on the website](https://cascala.github.io/igalileo/reference/ai.html)).

With Claude Code, using Docker:

```
claude mcp add galileo -- docker run -i --rm cascala/galileo mcp
```

or with Galileo installed by Homebrew: `claude mcp add galileo -- galileo mcp`.

With Claude Desktop, add this to `claude_desktop_config.json` (Settings > Developer > Edit
Config) and restart it:

```json
{
  "mcpServers": {
    "galileo": {
      "command": "docker",
      "args": ["run", "-i", "--rm", "cascala/galileo", "mcp"]
    }
  }
}
```

Other MCP clients start it the same way: the command `galileo mcp` (or the `docker run`
above), talking over stdin and stdout.

Runs are kept in bounds. Code runs in a separate engine process; one `execute` may take
30 seconds (`--timeout SECONDS`) and the engine may use 2048 MB (`--memory MB`, enforced on
Linux and so in Docker). When a run goes over, it is stopped, a new engine starts, and the
earlier calls are run again in it, so definitions are kept. Galileo cannot touch your disk:
files written with `save` stay in memory. To let it read and write one folder, name it with
`--dir`; that folder is then Galileo's `/`, and nothing outside it is reachable (symbolic
links are not followed):

```
claude mcp add galileo -- docker run -i --rm -v "$PWD:/work" cascala/galileo mcp --dir /work
```

### On a server, over HTTP

For assistants that cannot start a program on your computer (claude.ai in a browser, the
phone and tablet apps), run the server somewhere they can reach and add its address as a
custom connector. `--http` serves MCP's Streamable HTTP transport at `/mcp`, and a password
turns on sign-in:

```
echo 'a long password of your own' > password.txt
docker run -d --rm -p 8080:8080 -v "$PWD/password.txt:/password.txt:ro" cascala/galileo \
  mcp --http 0.0.0.0:8080 --password-file /password.txt --url https://galileo.example.com
```

Put it behind HTTPS (a reverse proxy or an ingress), then in claude.ai open Settings >
Connectors, add a custom connector with the address `https://galileo.example.com/mcp`, and
type the password on the page that opens. The connector then works on the web, the desktop
app and the phone and tablet apps. Claude Code connects the same way:
`claude mcp add --transport http galileo https://galileo.example.com/mcp`. In ChatGPT on
the web, open Plugins, choose + > Add custom MCP server, give the same address with OAuth
sign-in, and type the password on the page that opens. Gemini asks for a client ID and
secret: open `https://galileo.example.com/client`, type the password, and copy what it
shows into Gemini's custom connector (Settings > Connectors > + Custom > Additional
settings).

Sign-in is OAuth 2.1 as MCP clients expect it (discovery, client registration, PKCE),
with one password (at least 12 characters, from `--password-file` or the
`GALILEO_MCP_PASSWORD` variable). Only Claude's, ChatGPT's and Gemini's sign-in callbacks
and addresses on the client's own computer may receive a sign-in; `--redirect URL` allows another. Tokens
last an hour and renew themselves for 30 days; they are signed with a key made from the
password, so they survive a restart and changing the password signs everyone out. Wrong
passwords are slowed down. `--url` is the public address; without it the server reads it
from the `X-Forwarded-Proto` and `Host` headers your proxy sends. Without a password the
server only listens on this computer, unless you pass `--no-auth`.

Each client gets its own session and its own engine process, so clients never see each
other's variables. `--sessions N` (default 16) caps how many are kept, closing the least
recently used one to make room, and `--idle SECONDS` (default 1800) closes unused ones.
`GET /health` answers `ok`, for health checks. The time, memory and file limits above apply
to every session. Requests from web pages to `/mcp` are refused unless their origin is
listed with `--allow-origin`.

### The Galileo skill

[`skills/galileo`](skills/galileo/SKILL.md) is an [agent skill](https://agentskills.io): a
short guide that tells an assistant when to reach for Galileo, how to write its syntax, and
how to check a result before reporting it (differentiate an antiderivative, substitute roots
back, tell exact results from numerical evidence). It works with the MCP server above, or
with the `galileo` command alone. Its examples are run as tests, like the language reference.

With Claude Code, copy the folder into your skills:

```
git clone --depth 1 https://github.com/cascala/galileo
cp -r galileo/skills/galileo ~/.claude/skills/
```

In the Claude apps, zip the `galileo` folder and upload it as a skill in Settings.

## Galileo in documents and web pages

A live document is a Markdown file with ` ```galileo ` blocks that readers can change, and `` `= expression` `` for a value
inside a sentence. Open one at [cascala.github.io/igalileo/doc](https://cascala.github.io/igalileo/doc/), or put it on
your own website:

```html
<script src="https://cascala.github.io/igalileo/embed/galileo.js" defer></script>
<div data-galileo="notes.md"></div>
```

Everything runs in the reader's browser. The [guide](https://cascala.github.io/igalileo/doc/) also covers single blocks
in an HTML page, a template, and a download for use without internet.

## WebAssembly

The same engine runs in a browser. It has no dependencies and builds straight to WebAssembly
(about 800 KB, no imports):

```sh
rustup target add wasm32-unknown-unknown
cargo build --release --target wasm32-unknown-unknown --lib
# target/wasm32-unknown-unknown/release/galileo_rs.wasm
```

`src/wasm.rs` exports a small C ABI (`galileo_alloc`, `galileo_execute`, `galileo_complete`,
`galileo_inspect`, `galileo_reset`, `galileo_seed`) whose replies are the same JSON as the
`--kernel` protocol. iGalileo's JupyterLite site and the Galileo playground use it.

In the browser, files live in memory (`src/vfs.rs`): the page puts the user's files in with
`galileo_fs_put` (and `galileo_fs_mkdir`, `galileo_fs_cd`, `galileo_fs_unput`), and after
each run collects what Galileo wrote or removed with `galileo_fs_changes`. So `load`, `read`,
`save`, `ls`, `cd`, `pwd` and `rm` work there too, and a script with relative file names
runs the same in the terminal, in Jupyter, in JupyterLite and in the playground. The
playground keeps its files in the browser (IndexedDB); JupyterLite uses its own file
browser. `galileo_export` turns a plot into PNG or EPS.

## Programming

Loops, conditions and functions of several statements are blocks closed by `end`.
Statements inside show their results unless they end in `;`.

```
function r = collatz(n)
  r = 0;
  while n ~= 1
    if mod(n, 2) == 0
      n = n/2;
    else
      n = 3*n + 1;
    end
    r = r + 1;
  end
end

for n = 1:5
  print("collatz", n, "=", collatz(n))
end
```

The [language reference](docs/language.md) covers all of it: loops and conditions,
functions, strings, lists and records, assignment to parts, and elementwise operators.

## Changing the language

`tests/reference.rs` keeps the reference in step with the engine, and CI runs it:

* every example in `docs/language.md` is run, and must show what the reference says;
* `docs/language.md` carries a stamp of `src/parser.rs`: after any change to the parser,
  the test fails until the reference has been updated for it and the stamp renewed;
* `docs/builtins.md` is generated from the help entries in `src/help.rs`;
* every command the engine answers to must have a help entry, and every help example
  must run without an error.

After updating `docs/language.md` or `src/help.rs`, renew the stamp and the command reference with

```
GALILEO_BLESS=1 cargo test --test reference
```

## Layout

| File | What it does |
| --- | --- |
| `src/num.rs` | Exact rationals with float fallback |
| `src/expr.rs` | The expression tree and its canonical ordering |
| `src/build.rs` | Smart constructors (`add`, `mul`, `pow`, `func`) that keep expressions canonical |
| `src/print.rs` | Printer (fractions, signs, `sqrt`, `exp`) |
| `src/calc.rs` | `deriv`, `expand`, `factor`, `simplify`, substitution, numeric evaluation |
| `src/algfactor.rs`, `src/factor_cmd.rs` | Polynomial factoring over the integers (Zassenhaus), cyclotomic polynomials, Aurifeuillean factors, algebraic splitting of `a^n ± b^n`; `cyclotomic`, `algfactor`, `factorsearch` |
| `src/linalg.rs` | Matrices: product, inverse, determinant, LU, solve, norms |
| `src/decomp.rs` | Decompositions: Gram-Schmidt and QR, Cholesky, SVD, Jordan form, matrix exponential, Kronecker product |
| `src/la_cmd.rs` | Commands for the decompositions (`[Q, R] = qr(A)`, `svd`, `jordan`, `expm`, `chol`, `kron`, `diag`) |
| `src/parser.rs` | Lexer and Pratt parser |
| `src/eval.rs` | Sessions: variables, commands, built-in functions |
| `src/lang.rs` | Blocks (`for`, `while`, `if`, `function`), lists, records, strings, assignment to parts |
| `src/prec.rs` | `eval(x, digits)`: many-digit values in fixed point |
| `src/help.rs` | `help` and `help(name)`; the source of `docs/builtins.md` |
| `docs/language.md`, `docs/builtins.md` | The language reference and the command reference |
| `src/ratfun.rs` | Rational-function normal form behind `simplify` |
| `src/geometry.rs` | Metrics, curvature tensors, geodesic equations |
| `src/commands.rs` | Geometry, plot and ODE commands |
| `src/special.rs` | Special functions (gamma, erf, zeta, Bessel): exact values, numerics, derivatives; orthogonal polynomials |
| `src/vcalc.rs`, `src/mv_cmd.rs` | Vector calculus, polynomial systems, optimization, Lagrange multipliers, contour and field plots |
| `src/numeric.rs`, `src/ode.rs` | Compiled numeric evaluation and RK4 |
| `src/plot.rs` | Figures: text, SVG and Plotly JSON |
| `src/latex.rs`, `src/display.rs` | LaTeX and notebook MIME bundles |
| `src/kernel.rs` | `galileo --kernel` protocol |
| `src/mcp.rs` | `galileo mcp`: the Model Context Protocol server for AI assistants, and its sandboxed engine process |
| `src/mcp/http.rs` | `galileo mcp --http`: the same server over Streamable HTTP, one session per client |
| `src/mcp/auth.rs` | Sign-in for `--http`: OAuth 2.1 with one password, signed tokens, SHA-256 |
| `src/wasm.rs` | WebAssembly entry points for the browser |

## Citing Galileo

Galileo is created by Joris Esch ([cascala](https://github.com/cascala)). If you use it in teaching, research or writing, please cite it: GitHub's **Cite this repository** button (in the sidebar) gives APA and BibTeX, from [CITATION.cff](CITATION.cff).

## License

Apache 2.0.
