# The ECC lab

A companion to the factoring lab for elliptic curve cryptography: curves
`y^2 = x^3 + a*x + b` over the integers mod a prime `p`, seeded discrete-logarithm
challenges, and the textbook ways to solve them, so that the cost of each method can be
measured on small curves and compared with theory.

The security of elliptic curve cryptography rests on one problem. Given a point `G` and
`Q = k*G` (`G` added to itself `k` times), find `k`. Computing `Q` from `k` takes about
`1.5*log2(k)` point additions; going back is believed to take about `sqrt(n)` of them,
where `n` is the order of `G`. The lab makes that gap visible.

The commands are listed under **ECC lab** in `help` and in the
[command reference](builtins.md#ecc-lab). The engine is `src/eclab.rs`, the commands are
`src/eclab_cmd.rs`.

## Scope

Only textbook methods, on curves far too small to matter: challenges go up to 48 bits,
real curves have 256. There is deliberately no counterpart to `algosearch`: the lab
explains known attacks and does not search for new ones.

## A first session

A curve is a record `{a, b, p}`. A point is a row `[x y]`; the point at infinity, the
zero of the group, is `[]`. All of them are plain values that read back as input.

```
galileo> E = ec(2, 3, 97)
{a: 2, b: 3, p: 97}
galileo> P = ecpoint(E, 3)
[3, 91]
galileo> ecadd(E, P, P)
[80, 87]
galileo> ecmul(E, 5, P)
[]
galileo> eccount(E)
100
galileo> ecorder(E, P)
5
galileo> ecplot(E)
```

`ecplot` shows what the curve looks like mod `p`: scattered points, symmetric about
`y = p/2`, with nothing left of the smooth curve over the real numbers (draw that one with
`implicitplot(y^2 == x^3 + 2*x + 3, x, -3, 3, y, -5, 5)`).

## Commands

| Command | What it gives |
| --- | --- |
| `ec(a, b, p)` | the curve; an error for a singular curve or a `p` that is not a prime above 3 and below 2^62 |
| `econ(E, P)` | whether `P` is on the curve |
| `ecadd(E, P, Q)`, `ecneg(E, P)`, `ecmul(E, k, P)` | the group law; `k` may be negative |
| `ecpoint(E, x)` | the point with that `x`, or with the next `x` that has one |
| `ecpoints(E)`, `ecplot(E)` | every point but infinity, as rows or drawn (`p` up to 5000) |
| `eccount(E)` | the number of points, infinity included |
| `ecorder(E, P)` | the order of `P` |
| `ecproblem(bits, seed)` | a challenge on a curve with a prime number of points: `{E, G, n, N, bits, k, Q}` with `Q = k*G`; the secret `k` is kept so that an answer can be checked |
| `ecweakproblem(bits, seed)` | the same on a curve whose number of points has only prime factors below `sqrt(p)` |
| `eclabrun(method, c, limit)` | runs one method on a challenge: `{k, work, method, bits, solved}` |
| `ecscoreboard(methods, bits, trials, limit)` | median work of each method at each size and the fitted growth exponent |
| `ecscoreplot(s)` | the scoreboard drawn: log2 of the work against the bits |

## Methods

Work is counted in point additions, the same on every computer. A method that would need
more than `limit` of them (default 2000000) gives up with `k = -1`.

| Method | Idea | Work |
| --- | --- | --- |
| `"naive"` | add `G` until `Q` appears | `k`, about `n/2` |
| `"bsgs"` | baby-step giant-step: a table of `sqrt(n)` multiples of `G`, then steps of `sqrt(n)*G` back from `Q` | about `1.5*sqrt(n)`, and `sqrt(n)` points of memory |
| `"rho"` | Pollard's rho: a pseudo-random walk on `a*G + b*Q` until it meets itself | a few times `sqrt(n)`, no table |
| `"ph"` | Pohlig-Hellman: solve in each prime-power part of `n`, combine by the Chinese remainder theorem | about the square root of the largest prime factor of `n` |

## Explanations

Every command explains its result, and `explain = "teach"` walks through the method with
the numbers of the run:

```
galileo> explain = "teach";
galileo> E = ec(2, 3, 97);
galileo> ecadd(E, [3 91], [80 87])
[80, 10]
// The line through P and Q has slope s = (y2 - y1)/(x2 - x1) = (87 - 91)/(80 - 3) = 93/77
// mod 97. Dividing mod p is multiplying by the inverse: 77*63 = 1 mod 97, so
// s = 93*63 = 39 mod 97. The line meets the curve in a third point with
// x3 = s^2 - x1 - x2 = 39^2 - 3 - 80 = 80 mod 97; mirroring it in the x-axis gives
// y3 = s*(x1 - x3) - y1 = 10 mod 97. So P + Q = [80, 10].
```

`ec`, `ecadd`, `ecmul`, `eccount`, `ecorder`, `ecproblem`, `ecweakproblem`, `eclabrun` and
`ecscoreboard` have teaching notes of their own; the other commands show their help.

## Experiments

### The gap between the two directions

```
galileo> c = ecproblem(20, 1)
{E: {a: 679446, b: 23605, p: 874229}, G: [228834, 867387], n: 874403, N: 874403, bits: 20, k: 305127, Q: [839556, 185493]}
galileo> eclabrun("naive", c)
{k: 305127, work: 305127, method: "naive", bits: 20, solved: true}
galileo> eclabrun("bsgs", c)
{k: 305127, work: 1261, method: "bsgs", bits: 20, solved: true}
galileo> eclabrun("rho", c)
{k: 305127, work: 796, method: "rho", bits: 20, solved: true}
```

Computing `Q = k*G` took about 30 additions. Stepping back took 305127; the square-root
methods about a thousand, close to `sqrt(n) = 935`.

### How the work grows

```
galileo> s = ecscoreboard(["naive" "bsgs" "rho"], 8:4:28)
{methods: {"naive", "bsgs", "rho"}, work: [ 8,     78,    18,    43;
 12,    639,    67,   157;
 16,   9901,   240,   295;
 20, 305127,  1261,  1855;
 24,     -1,  4989, 18721;
 28,     -1, 23872, 96703], exponent: [0.99, 0.52, 0.56]}
galileo> ecscoreplot(s)
```

Stepping has exponent 1: one more bit doubles the work, and it gives up at 24 bits. The
square-root methods have exponent 1/2: two more bits double the work. That is why a
256-bit curve gives 128 bits of security, and why nothing here scales: at 256 bits
`sqrt(n)` is 2^128 additions.

### Why the number of points must be prime

```
galileo> w = ecweakproblem(32, 1);
galileo> factor(w.n)
[  2, 3;
   3, 1;
   5, 1;
  13, 1;
  41, 1;
  61, 1;
 193, 1]
galileo> eclabrun("ph", w)
{k: 96228891, work: 699, method: "ph", bits: 32, solved: true}
galileo> eclabrun("bsgs", w)
{k: 96228891, work: 30947, method: "bsgs", bits: 32, solved: true}
```

On a curve whose order is a product of small primes, Pohlig-Hellman splits the problem
into one small problem per prime factor: 699 additions where baby-step giant-step needs
30947. The cost follows the largest prime factor (193 here), not `n`. Real curves are
chosen with a prime, or nearly prime, number of points.

## The engine

`src/eclab.rs` mirrors `src/factorlab.rs` and uses only the standard library, for primes
below 2^62:

| Item | Role |
| --- | --- |
| `Curve::new(a, b, p)`, `add`, `neg`, `mul`, `on`, `point_at`, `points`, `count`, `order` | curves and points; `Point` is `Option<(u64, u64)>`, `None` for infinity |
| `problem(bits, seed, Kind::Prime \| Kind::Smooth)` | seeded challenges |
| `dlog_naive`, `dlog_bsgs`, `dlog_rho`, `dlog_ph` | the methods; `None` when they would pass the work limit |
| `run(method, &problem, limit)` | one run: the answer, the point additions spent, whether it checks |
| `scoreboard(methods, sizes, trials, limit)` | median work per size and fitted exponents |
| `work()`, `reset_work()` | the counter of point additions |

`count` goes one `x` at a time below `p = 500`. Above, baby steps and giant steps find the
multiples of the orders of a few points inside the Hasse interval, on the curve and on its
quadratic twist, until one group order is left (Shanks, Mestre).

Tests: `cargo test eclab` (the engine and the commands in `src/`) and
`cargo test --test ecclab` (values, errors, seeds, every method, the scoreboard's
exponents, plots, brief and teach notes, help).
