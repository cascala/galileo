# Galileo syntax: the pitfalls

Each example is a transcript: `galileo>` is the input, the lines after it are what Galileo
shows (with `explain = "off"`). All of them run as tests.

## Products and calls

Products need `*`, and a call has no space before `(`.

```galileo
galileo> 2*x + 3*x
5*x
galileo> 2x
Error: parse error: unexpected 'x'
    2x
     ^
A product needs *: write 2*x.
galileo> sin (x)
Error: parse error: unexpected '('
    sin (x)
        ^
A call has no space before its '(': write sin(...).
```

## Names that already have a value

A name with a value is replaced by it everywhere, also inside `d(...)`, `solve` and
`integrate`. Pick a fresh name, or start a new session (`reset` in MCP, `clear` at the prompt).

```galileo
galileo> y = 2;
galileo> d(y, t)
0
galileo> z = 3; z + 7
10
```

## Derivatives

`d(y, t)` is the derivative of an unknown function `y` of `t`; `d(expr, x, k)` is the k-th
derivative of an expression. The prime `'` is always the conjugate transpose, never a
derivative. `deriv(f, x)` takes exactly two arguments.

```galileo
galileo> d(x^3, x, 2)
6*x
galileo> deriv(u(t)^2, t)
2*u(t)*d(u, t)
galileo> deriv(x^3, x, 2)
Error: deriv takes 2 arguments
```

## Equations and comparisons

`==` between expressions is an equation: it stays as written until a command such as
`solve` uses it. Between numbers it decides. `~=` (or `!=`) is not equal. `solve` returns
all solutions as a row; a system gives one row per solution.

```galileo
galileo> x^2 == 4
x^2 == 4
galileo> solve(x^2 == 4, x)
[2, -2]
galileo> solve([x + y == 3, x - y == 1], [x, y])
[2, 1]
galileo> 1/3 == 0.333
false
```

## Exact numbers, decimals and digits

Whole numbers, fractions, roots and constants stay exact. A decimal such as `0.1` is a
64-bit float, so `0.1 + 0.2 == 0.3` is false while `1/10 + 2/10 == 3/10` is true; write
fractions for exact work. `eval` gives digits: about 16 by default, or as many as you ask for.

```galileo
galileo> 1/10 + 2/10 == 3/10
true
galileo> 0.1 + 0.2 == 0.3
false
galileo> 2^(1/2)
sqrt(2)
galileo> eval(2^0.5)
1.4142135623730951
galileo> eval(pi, 30)
3.14159265358979323846264338328
```

## Function names

`log` is the natural logarithm and takes one argument; inverse trig functions are `asin`,
`acos`, `atan` (and `atan2(y, x)`).

```galileo
galileo> log(e)
1
galileo> log(8)/log(2)
3
galileo> atan(1)
pi/4
galileo> ln(2)
Error: unknown function ln
```

## Matrices and indexing

Spaces or commas separate entries, `;` separates rows, and `[a -b]` has two entries while
`[a - b]` has one. `v(k)` counts from 1, `v[k]` from 0. `A'` conjugates complex entries,
`A.'` does not.

```galileo
galileo> [1 -2]
[1, -2]
galileo> [1 - 2]
-1
galileo> v = [10 20 30];
galileo> v(1)
10
galileo> v[0]
10
galileo> [1 2*i]'
[   1;
 -2*i]
galileo> f = ifactor(2^67 - 1)
[   193707721, 1;
 761838257287, 1]
galileo> f(2, 1)
761838257287
```

## Commands keep their own form

Plain arithmetic is simplified, but a command's result comes in that command's form. In
particular `subs` returns the substituted expression as it stands: wrap it in `simplify`
to get the value.

```galileo
galileo> subs(x^2 - 2*x - 1, x, 1 + sqrt(2))
(sqrt(2)+1)^2-2*(sqrt(2)+1)-1
galileo> simplify(subs(x^2 - 2*x - 1, x, 1 + sqrt(2)))
0
galileo> factor(x^2 + 2*x + 1)
(x+1)^2
```

## Units

A unit right after a number (or a matrix, or `)`) makes a quantity. Compound units are
written without spaces (`kg*m/s^2`). Adding different dimensions is an error, which makes
units a cheap check on a physics formula.

```galileo
galileo> convert(60 mi/h, m/s)
26.8224 m/s
galileo> 3 m + 2 s
Error: can't add 3 m and 2 s: length and time are different dimensions
```

The unit belongs to the number just before it, so `981/100 m/s^2` is `981` divided by
`100 m/s^2`. Put a fraction in parentheses, or use a decimal for measured data:

```galileo
galileo> 981/100 m/s^2
(981/100) s^2/m
galileo> (981/100) m/s^2
(981/100) m/s^2
```

## Plots are values

A plot is a value like a number: store it, overlay plots with `show`, and add a title,
axis labels or legend names with `title`, `labels` and `legend`. These return a new plot
and leave the old one as it was, so assign the result (or nest the calls). There are no
title or legend options inside `plot(...)`. `legend` takes one name per curve, in the
order the curves were drawn.

```galileo
galileo> p = plot(sin(x), x, 0, pi);
galileo> q = plot(cos(x), x, 0, pi);
galileo> both = legend(show(p, q), "sine", "cosine");
galileo> both = title(labels(both, "x", "y"), "Two waves");
galileo> plot(sin(x), x, 0, pi, "title", "A sine")
Error: usage: plot(f, x), plot(f1, f2, ..., x, from, to), or plot(xs, ys) for two lists
```

An expression stored while the plot variable had a value was worked out at that value:
after `s = 9/10`, `r = 1 + sqrt(1 - s^2)` is a number and plots as a flat line. Write the
formula inside the `plot` call, define a function `r(s) := ...`, or use a fresh name.

## Systems that are too large to solve exactly

`solve` on a polynomial system eliminates unknowns one at a time. When that grows too large
it says so instead of running for minutes; then solve numerically from a guess with
`fsolve`, and check the numbers against a closed form if you know one.
