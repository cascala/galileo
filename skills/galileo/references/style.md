# Writing clean Galileo

Galileo code is read by people: in a lesson, a worked answer, a report or a reply. Write it
so that each line follows from the lines before it, and nothing is copied by hand. The
examples are transcripts (`explain = "off"`) and run as tests.

## The rules

1. **Chain results; never retype one.** When a later step needs a value that an earlier
   command produced, take it from the variable that holds it: index it, filter it, sort it.
   Copying a printed number back in by hand hides where it came from, breaks when the input
   changes, and is where typos creep in.
2. **Name every number used three times or more.** A parameter, a sample size, a plot range
   or a rate that appears three times gets a name, defined once, used everywhere
   (`r = 0.05`, `xmax = 1.2`). Change it once and the whole calculation follows.
3. **Define every name before its first use**, in a line the reader can see. No hidden
   setup and no "magic" variables.
4. **One idea per line, with a name that says what it holds**: `roots`, `area`, `phi`,
   not `tmp`. Keep short conventional names where the math has them (`p`, `q`, `n`, `A`).
5. **Exact until the end.** Fractions and roots stay exact (`1/10`, not `0.1`); call `eval`
   only for the final number.

## Pick results out of a list or a matrix

`solve` returns a row of roots, possibly complex. Keep the real ones with a mask, sort
them from low to high, and unpack the ends into names with `[l, u] = ...`:

```galileo
galileo> s = solve(x^4 == x, x)
[0, 1, (-1-sqrt(3)*i)/2, (-1+sqrt(3)*i)/2]
galileo> [l, u] = sort(s(imag(s) == 0))
l = 0
u = 1
galileo> integrate(sqrt(x) - x^2, x, l, u)
1/3
```

Unpacking works on any row, column or list (`[vl, vg] = sol`), on the columns of a matrix
of solutions, on `[m, k] = max(v)` (the largest value and its position) and on a fit, at
once or later from its variable (`f = fit(y ~ x, d)`, then `[b0, b1] = f`). A mask that
keeps one entry gives that entry itself, so `s(s > 0)` is the one positive root.

`factor(n)` returns rows `[prime, exponent]`, so the primes are column 1:

```galileo
galileo> n = nextprime(10^9)*nextprime(2*10^9)
2000000025000000077
galileo> F = factor(n)
[1000000007, 1;
 2000000011, 1]
galileo> [p, q] = F(:, 1)
p = 1000000007
q = 2000000011
galileo> phi = (p - 1)*(q - 1)
2000000022000000060
```

Not this, which retypes the factors and breaks as soon as `n` changes:

```
phi = (1000000007 - 1)*(2000000011 - 1)
```

The same goes for other results: `v = eig(A)` then `v(1)`, `S = summary(x)` then `S(3)` for
the median, a fit's coefficients unpacked from its variable, a chosen generator from `primroot(p)`
rather than the number it printed.

## Name repeated numbers

```galileo
galileo> r = 1/20
1/20
galileo> years = 10
10
galileo> P = 1000
1000
galileo> eval(P*(1 + r)^years, 8)
1628.8946
galileo> eval(P*(1 + r/12)^(12*years), 8)
1647.0095
```

A plot that uses the same range in two plots and its window gets the range as a name,
`xmax = 6/5`, then `plot(sqrt(x), x, 0, xmax)` and `window(p, 0, xmax, 0, xmax)`.
