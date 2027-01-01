# Commands by area

The main commands for each area, with a short example. `help(name)` (or the MCP `inspect`
tool) gives the usage of any of them; the full list is in the command reference. The
examples run as tests, with `explain = "off"`.

## Algebra

`simplify`, `expand`, `factor`, `subs`, `solve`, `fsolve`, `coeff`, `polydiv`, `partfrac`,
`trigexpand`, `gcd`, `groebner`, `assume`.

```galileo
galileo> solve(x^3 - 3*x + 1, x)
[2*cos(10*pi/9), 2*cos(4*pi/9), 2*cos(2*pi/9)]
galileo> partfrac(1/(x^2 - 1), x)
1/(2*(x-1))-1/(2*(x+1))
galileo> groebner([x^2 + y^2 - 1, x - y], [x y])
[x-y, y^2-1/2]
```

## Calculus

`d`, `deriv`, `integrate`, `nintegrate`, `limit`, `taylor`, `sum`, `prod`; several
variables: `grad`, `div`, `curl`, `jacobian`, `hessian`, `critical`, `minimize`, `lagrange`,
`lineint`, `flux`.

```galileo
galileo> integrate(exp(-x^2), x, -inf, inf)
sqrt(pi)
galileo> limit(sin(x)/x, x, 0)
1
galileo> taylor(exp(x), x, 0, 4)
x^4/24+x^3/6+x^2/2+x+1
galileo> sum(1/k^2, k, 1, inf)
pi^2/6
galileo> jacobian([x*y, x + y], [x y])
[y, x;
 1, 1]
```

## Linear algebra

`inv`, `det`, `rank`, `rref`, `null`, `eig`, `eigvec`, `svd`, `qr`, `lu`, `chol`, `jordan`,
`expm`, `norm`, `trace`, `kron`, `A\b`. Over a finite field: `F = gf(q)`, then `F(A)`.

```galileo
galileo> A = [1 2 3; 4 5 6; 7 8 9];
galileo> rank(A)
2
galileo> null(A)
[ 1;
 -2;
  1]
galileo> [1 2; 3 4] \ [5; 6]
[ -4;
 9/2]
galileo> inv(gf(17, [1 2; 3 4]))
gf(17, [15, 1;
        10, 8])
```

## Differential equations

`dsolve` (exact), `odesolve` and `odeplot` (numeric; a last `"stiff"` for stiff systems), `seriessolve`, `laplace`, `ilaplace`;
partial differential equations: `heat`, `wave`, `poisson`; variations: `eulerlagrange`.

```galileo
galileo> dsolve(d(y, t) == -k*y, y, t)
exp(-k*t)*C1
galileo> ilaplace(1/(s^2 + 1), s, t)
sin(t)
galileo> eulerlagrange(d(q, t)^2/2 - q^2/2, q, t)
d(q, t, 2) == -q
```

## Number theory

`isprime`, `nextprime`, `primes`, `ifactor`, `divisors`, `mod`, `powmod`, `modinv`, `crt`,
`multorder`, `gcd`, `lcm`; polynomial roots mod n: `solve(f, x, n)`.

```galileo
galileo> ifactor(2^64 + 1)
[        274177, 1;
 67280421310721, 1]
galileo> powmod(3, 10^20, 1000007)
537680
galileo> crt([2 3], [3 5])
8
galileo> solve(x^2 - 2, x, 7)
[3, 4]
```

Cyclotomic polynomials: `cyclotomic(n)` is the polynomial itself. For its coefficients use the
commands that never build it, which reach much larger n: `cyclocoeff(n, k)` (the coefficient of
x^k; k may be a row such as `0:20`), `cyclowitness(n)` (the first coefficient other than -1, 0, 1
as `[k, a]`, or `[]` when the polynomial is flat), `cycloheight(n)` (the largest absolute value),
`cyclovalues(n)` (rows `[value, count]`), `cycloclass(M, u)` (the height of the polynomial of M*t
for every prime t > M with t = u mod M), `cycloinv(n)` (the inverse polynomial
(x^n - 1)/cyclotomic(n)), `cyclomean(k)` (the mean coefficient of x^k over all n; wrap it in
`eval` for large k) and `cyclomoment(k, j)` (the mean of its j-th power, such as the mean square).

```galileo
galileo> n = 3*5*7;
galileo> cyclowitness(n)
[7, -2]
galileo> cyclocoeff(n, 7)
-2
galileo> cyclovalues(n)
[-2,  2;
 -1, 13;
  0, 16;
  1, 18]
galileo> cycloheight(n*11*13)
23
galileo> cycloclass(n, 2)
3
```

## Groups, rings and fields

`sym`, `perm`, `group`, `order`, `subgroup`, `cosets`, `isabelian`, `isomorphic`, `gf`,
`zmod`, `gl`, `numfield`, `galois`, `quat`, `su`, `gellmann`, `cartan`, `rep`.

```galileo
galileo> order(sym(4))
24
galileo> isabelian(sym(3))
false
```

Mod n, name the ring once and wrap whole expressions in it: `R = zmod(97); R(expr)`. Numbers
become ring elements, a division multiplies by an inverse (an error names the shared factor
when there is none), exponents stay whole numbers, and letters make polynomials over the
ring (`subs`, `solve`, `factor`, `gcd`, `polydiv`). Values carry their ring, so later
arithmetic stays in it. `crt`, `zmod(m)(x)` and `hensel` move between rings.

```galileo
galileo> R = zmod(97);
galileo> R(29/12)
zmod(97, 59)
galileo> R((x + 50)^2)
zmod(97, x^2+3*x+75)
```

## Differential geometry

`metric(coords, ds2)`, the built-in metrics `metric.polar`, `metric.sphere2`,
`metric.schwarzschild`, `metric.kerr`, `metric.rn`, `metric.frw`, `metric.desitter` and
others, `recoord` (new coordinates), `ds2`, `coords`, `christoffel`, `riemann`, `riccitensor`,
`einsteintensor`, `weyltensor`, `cottontensor`, `gausscurvature`, `kretschmann`, `geodesics`, `nonzero`.
A tensor is a value that knows its metric and index positions: `tensor(g, "ud", components)`,
`raise`, `lower`, `contract`, `outer`, `covd`, `div`, `grad(f, g)`, `laplacian(f, g)`.
Symmetries: `lie(v, t)`, `killingeqs`, `conserved`. Matter and gravity: `fluid`, `emtensor`,
`fieldeqs` (a row of equations, `[]` when the metric solves them). Surfaces: `secondform`,
`meancurvature`, `principal`, `extrinsic`. Forms: `wedge`, `ext`, `hodge`. Frames and
invariants: `tetrad`, `spinconnection`, `invariants`, `petrov`. An unknown function is a
name applied to variables, as in `a(t)` or `rho(t)`.
`nonzero(t)` lists the non-zero components as rows of index names and value, so
`nonzero(a - b)` giving `[]` shows two tensors are equal.

```galileo
galileo> g = metric([r phi], dr^2 + r^2*dphi^2)
metric([r, phi], dr^2 + r^2*dphi^2)
galileo> nonzero(christoffel(g))
[  r, phi, phi,  -r;
 phi,   r, phi, 1/r;
 phi, phi,   r, 1/r]
galileo> v = tensor(g, "u", [1, 1/r])
tensor(metric([r, phi], dr^2 + r^2*dphi^2), "u", [1, 1/r])
galileo> div(v)
1/r
galileo> S = metric.sphere2;
galileo> nonzero(contract(riemann(S), 0, 2) - riccitensor(S))
[]
galileo> gausscurvature(metric.sphere2)
1/r^2
galileo> kretschmann(metric.schwarzschild)
12*r_s^2/r^6
galileo> F = metric.frw;
galileo> fieldeqs(F, fluid(F, rho(t), p(t)))
[-3*(k+d(a, t)^2)/a(t)^2 == -8*pi*rho(t), -(k+2*a(t)*d(a, t, 2)+d(a, t)^2)/a(t)^2 == 8*pi*p(t)]
galileo> fieldeqs(metric.kerr)
[]
galileo> conserved(metric.schwarzschild)
[d(t, s)*(r_s-r)/r, r^2*sin(theta)^2*d(phi, s)]
galileo> nonzero(lie(tensor(S, "u", [0 1]), S))
[]
galileo> principal([u*cos(v) u*sin(v) v], [u v])
[-1/(u^2+1), 1/(u^2+1)]
galileo> petrov(metric.kerr)
"D"
```

## Statistics and random processes

`mean`, `median`, `std`, `var`, `cov`, `tally`, `hist`, `ci`, `normpdf`, `seed`, `rand`,
`randchain`, `sde`; data from files with `read("data.csv")`; fitting a law to data:
`discover`, `check`. For a sequence of exact numbers `discover` finds the recurrence, and
`ogf` the generating function (also of an array, in two or three variables); both need
more terms than the answer has coefficients, so give 10 or more, and 50 for a hard one.

```galileo
galileo> mean([1 2 3 4])
5/2
galileo> std([1 2 3 4])
sqrt(5/3)
galileo> best(discover([0 1; 1 -3; 2 9; 3 -27; 4 81; 5 -243], [n a]))
(-3)^n
galileo> ogf([1 1 2 5 14 42 132 429 1430], x)
(1-sqrt(1-4*x))/(2*x)
galileo> ogf([1 0 0 0 0; 1 1 0 0 0; 1 2 1 0 0; 1 3 3 1 0; 1 4 6 4 1], [x y])
1/(1-x*y-x)
```

## Numerical methods

Data: `interp` (linear, nearest, spline, monotone), `spline` (pieces as polynomials),
`polyfit` (least squares), `trapz`. Optimization with constraints: `minimize` and `maximize`
with a list of relations; linear and quadratic programs are solved exactly.

```galileo
galileo> spline([0 1 2], [0 1 0], 1/2)
11/16
galileo> polyfit([0 1 2 3], [1 3 7 13], 2)
x^2+x+1
galileo> maximize(3*x + 2*y, [x y], [x + y <= 4, x + 3*y <= 6, x >= 0, y >= 0])
[4, 0]
```

## Units and constants

Quantities such as `9.81 m/s^2`, `convert`, `value`, `dimension`, and `const.c`,
`const.G`, `const.h`, `const.kB` and others.

```galileo
galileo> convert(2 kg*3 m/s^2, N)
6 N
galileo> dimension(const.G)
"length^3/(mass*time^2)"
```

## Plots and files

`plot`, `parametric`, `polarplot`, `surface`, `contour`, `implicitplot`, `fieldplot`,
`scatter`, `hist`; `save(p, "plot.png")` (or `.svg`, `.eps`), `save(x, "data.csv")`,
`read`, `latex`. Through MCP, a plot comes back as an image.

```galileo
galileo> latex(x^2/3)
"\frac{x^{2}}{3}"
```

## Special functions and signals

`gamma`, `erf`, `zeta`, `polylog`, `besselj`, `legendre`; `fft`, `freqs`, `fourier`,
`heaviside`. `sound(f, t, from, to)` turns a wave into sound and `tones(freqs, lengths)` plays
notes; `save(s, "tone.wav")` writes the file.

```galileo
galileo> gamma(1/2)
sqrt(pi)
galileo> fft([1 0 0 0])
[1.0, 1.0, 1.0, 1.0]
```
