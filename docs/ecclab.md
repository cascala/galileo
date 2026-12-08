# The ECC lab

A companion to the factoring lab for elliptic curve cryptography: curves
`y^2 = x^3 + a*x + b` over the integers mod a prime `p`, seeded discrete-logarithm
challenges, and the textbook ways to solve them, so that the cost of each method can be
measured on small curves and compared with theory.

The security of elliptic curve cryptography rests on one problem. Given a point `G` and
`Q = k*G` (`G` added to itself `k` times), find `k`. Computing `Q` from `k` takes about
`2*log2(k)` point additions; going back is believed to take about `sqrt(n)` of them,
where `n` is the order of `G`. The lab makes that gap visible.

It comes in two parts:

* `examples/ecclab.gg`, a script in the Galileo language that works today: `load` it and
  use the functions below.
* `src/eclab.rs`, the same engine in Rust (standard library only, primes below 2^62),
  with its own tests. It is not wired to commands yet; see [Next steps](#next-steps).

## Scope

Only textbook methods, on curves far too small to matter (the script is comfortable to
about 24 bits, the Rust engine generates challenges up to 60). There is deliberately no
counterpart to `algosearch`: the lab explains known attacks and does not search for new
ones.

## The script

```
galileo> load(examples/ecclab)
galileo> E = ec(2, 3, 97);
galileo> P = ecpoint(E, 3)
[3, 91]
galileo> N = eccount(E)
100
galileo> ecorder(E, P, N)
5
galileo> ecmul(E, 5, P)
[]
```

A point is a row `[x y]`; the point at infinity, the zero of the group, is `[]`.

| Function | What it gives |
| --- | --- |
| `ec(a, b, p)` | the curve, as a record `{a, b, p}`; an error text for a singular curve or a `p` that is not a prime above 3 |
| `econ(E, P)` | whether `P` is on the curve |
| `ecadd(E, P, Q)`, `ecneg(E, P)`, `ecmul(E, k, P)` | the group law |
| `ecpoint(E, x)` | the point with that `x`, or with the next `x` that has one |
| `ecpoints(E)`, `ecplot(E)` | every point, as rows or drawn (`p` up to 5000) |
| `eccount(E)` | the number of points, infinity included: one `x` at a time below `p = 500`, by baby steps and giant steps in the Hasse interval above |
| `ecorder(E, P, N)` | the order of `P`, given the group order `N` |
| `ecproblem(bits, seed)` | a challenge on a curve of prime order: `{E, G, n, N, bits, k, Q}` with `Q = k*G`; the secret `k` is kept so that an answer can be checked |
| `ecweakproblem(bits, seed)` | the same on a curve whose group order has only prime factors below `sqrt(p)` |
| `eclabrun(method, c)` | runs one method on a challenge: `{k, work, method, bits, solved}` |
| `ecscoreboard(methods, sizes)` | median work of each method at each size and the fitted growth exponent |

`eclabrunl(method, c, limit)` and `ecscoreboardl(methods, sizes, trials, limit)` take the
work limit (default 50000) and the number of challenges per size (default 3).

### Methods

Work is counted in point additions, the same on every computer.

| Method | Idea | Work |
| --- | --- | --- |
| `"naive"` | add `G` until `Q` appears | `k`, about `n/2` |
| `"bsgs"` | baby-step giant-step: a table of `sqrt(n)` multiples of `G`, then steps of `sqrt(n)*G` back from `Q` | about `1.5*sqrt(n)`, and `sqrt(n)` memory |
| `"rho"` | Pollard rho: a pseudo-random walk on `a*G + b*Q` until it meets itself | a few times `sqrt(n)`, no table |
| `"ph"` | Pohlig-Hellman: solve in each prime-power part of `n`, combine by the Chinese remainder theorem | about the square root of the largest prime factor of `n` |

### What the measurements show

Growth of the work with the size of the curve (theory: exponent 1 for stepping, 1/2 for
the square-root methods; `-1` marks a size the method gave up on):

```
galileo> s = ecscoreboard({"naive", "bsgs", "rho"}, 8:4:20)
{methods: {"naive", "bsgs", "rho"}, work: [ 8,   153,   25,   72;
 12,  1484,   82,  165;
 16, 39624,  398,  744;
 20,    -1, 1244, 3678], exponent: [1.0, 0.48, 0.48]}
```

Why real curves have a group order that is prime (or nearly): on a 24-bit curve whose
order is `2^3 * 23^2 * 3413`, Pohlig-Hellman needs 88 additions where baby-step
giant-step needs 6311.

```
galileo> w = ecweakproblem(24, 1);
galileo> eclabrun("ph", w)
{k: 9543377, work: 88, method: "ph", bits: 24, solved: true}
galileo> eclabrun("bsgs", w)
{k: 9543377, work: 6311, method: "bsgs", bits: 24, solved: true}
```

`ecplot(ec(2, 3, 97))` shows what the curve looks like mod `p`: scattered points,
symmetric about `y = p/2`, with nothing left of the smooth curve over the real numbers
(draw that one with `implicitplot(y^2 == x^3 + 2*x + 3, x, -3, 3, y, -5, 5)`).

## The Rust engine

`src/eclab.rs` mirrors `src/factorlab.rs`:

| Item | Role |
| --- | --- |
| `Curve::new(a, b, p)`, `add`, `neg`, `mul`, `on`, `point_at`, `points`, `count`, `order` | curves and points; `Point` is `Option<(u64, u64)>`, `None` for infinity |
| `problem(bits, seed, Kind::Prime \| Kind::Smooth)` | seeded challenges from 6 to 60 bits |
| `dlog_naive`, `dlog_bsgs`, `dlog_rho`, `dlog_ph` | the methods; `None` when they would pass the work limit |
| `run(method, &problem, limit)` | one run: the answer, the point additions spent, whether it checks |
| `scoreboard(methods, sizes, trials, limit)` | median work per size and fitted exponents |
| `work()`, `reset_work()` | the counter of point additions |

Differences from the script: it has its own seeded generator, so the same seed gives
another challenge; it counts every point addition, also those inside `mul`, so work is a
little higher; and `count` also uses the quadratic twist of the curve (Mestre), which
always settles the group order.

`cargo test eclab` runs its tests: known group orders, the fast count against counting
one `x` at a time, every method on challenges from 8 to 28 bits, Pohlig-Hellman on smooth
orders, the growth exponents, and the group law near 2^62.

## Next steps

* Commands on top of `src/eclab.rs` in the style of `src/lab_cmd.rs` (`ec`, `ecadd`,
  `ecmul`, `eccount`, `ecproblem`, `eclabrun`, `ecscoreboard`, a plot of the scoreboard),
  with help entries in `src/help.rs` and the renewed `docs/builtins.md`.
* Once those exist, the script can go, or stay as a worked example of the language.
