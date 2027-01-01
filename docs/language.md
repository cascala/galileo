<!-- syntax stamp: 305f527437d4111d -->

# The Galileo language

This is the reference for the language Galileo reads: at the `galileo>` prompt, in `.gg`
scripts, in Jupyter notebooks and in the browser playground. Every command is listed,
with its usage and an example, in the [command reference](builtins.md); inside Galileo,
`help` lists them and `help(name)` describes one.

The examples below are transcripts. A line starting with `galileo>` is what you type,
a line starting with `...>` continues it, and the lines after it are what Galileo shows.
They are shown with `explain = "off"`, so without the short explanations that some
commands add.

## Statements and results

Each line is a statement, and Galileo shows its result. A `;` at the end of a statement
hides the result, and `;` also separates statements on one line. `ans` is the last result
that was not assigned to a name.

Arithmetic is worked out exactly, in the form `simplify` gives; `eval` gives digits. The
setting `calc` changes this: see [Simplify and eval](#simplify-and-eval).

```galileo
galileo> 2 + 3
5
galileo> ans * 10
50
galileo> a = 7; b = a^2
49
```

`//` starts a comment that runs to the end of the line.

```galileo
galileo> 6*7   // the answer
42
```

A statement can span lines. Inside `( )` a new line is just space, inside `[ ]` it starts
a new matrix row, and a line ending in `\` continues on the next one. The prompt waits for
the rest, and so do blocks (`for`, `while`, `if`, `function`) until their `end`.

```galileo
galileo> 1 + 2 + \
...> 3
6
galileo> max(4,
...> 9)
9
```

### Syntax errors

A statement Galileo cannot read is a syntax error. The error shows the line with a `^`
under the place where reading stopped, and for common slips it says what to write
instead: `k += 2` (write `k = k + 2`), a line that ends in `:` (a range with no end; end a
statement with `;`), `2x` (write `2*x`), `x**2` (write `x^2`), `'text'` (strings use
double quotes), `#` or `%` comments (write `//`), a block closed with `endfor` (write
`end`). A bracket that is never closed is shown where it opens. When a notebook cell or
several lines are run at once, the error names the line, and every statement that
cannot be read is listed, not only the first.

```galileo
galileo> k += 2
Error: parse error: unexpected '='
    k += 2
       ^
Galileo has no +=; write k = k + 2
galileo> k = 1:
Error: parse error: unexpected end of the line
    k = 1:
          ^
The line ends in ':', which starts a range (first:last, as in 1:10) with no end. To end a statement, use ';'.
```

## Numbers

Whole numbers and fractions are exact, with no size limit. Roots and constants stay
symbolic until you ask for a number with `eval`.

```galileo
galileo> 1/3 + 2/6
2/3
galileo> 2^100
1267650600228229401496703205376
galileo> sqrt(8)
2*sqrt(2)
galileo> eval(5/4)
1.25
```

Whole numbers can also be typed in hexadecimal (`0xff`), binary (`0b100`) or octal (`0o17`).
They are the same exact whole numbers as in decimal, and results print in decimal. `_` may
separate the digits after the prefix, as in `0b1111_0000`. `base(n, b)` writes a whole number in
any base from 2 to 36, as a string. A name never starts with a digit, so `0xff` is
always a number, and a product needs its `*`: `2*x`, not `2x`.

```galileo
galileo> 0xff + 0b100
259
galileo> base(259, 16)
"0x103"
galileo> base(259, 2)
"0b100000011"
```

A number with a decimal point, like `0.5` or `1e-3`, is a float: a 64-bit binary
number with about 16 significant digits, as on a calculator. Arithmetic and functions of
floats give floats at once: `sin(0.5)` is `0.479425538604203` and `sqrt(0.5)` is
`0.7071067811865476`. A float is the nearest binary number to what you typed, so `0.1` is
not exactly one tenth and `0.1 + 0.2 == 0.3` is false, although both sides print as `0.3`.
For exact work, write fractions: `1/10 + 2/10 == 3/10` is true. Floats are contagious:
anything combined with a float is a float, so `0.5 + 1/4` is `0.75`.

`eval` turns exact values into digits: `eval(x)` gives 64-bit floats, about 16 digits,
and `eval(x, digits)` gives as many significant digits as you ask for, up to 100000.
With fewer digits than a float holds (16 or fewer), only the display is rounded: the value
keeps float precision, so `eval(2/3, 3)` shows `0.667` but `eval(2/3, 3)*1000000` is
`666666.6666666666`. Use `round(x, n)` to change the value itself. With 17 digits or more the
value is a many-digit decimal, and arithmetic with it keeps the smaller digit count.

Arithmetic on floats runs as usual, and a float absorbs the exact constants it meets:
`eval(0.3)*sqrt(7)` and `eval(0.5) + pi` are floats, while `eval(0.3)*x` keeps the symbol.

```galileo
galileo> 0.5 + 1/4
0.75
galileo> 0.1 + 0.2 == 0.3
false
galileo> 1/10 + 2/10 == 3/10
true
galileo> sin(0.5)
0.479425538604203
galileo> exp(0.9)
2.45960311115695
galileo> eval(pi, 30)
3.14159265358979323846264338328
galileo> eval(2/3, 3)
0.667
galileo> eval(2/3, 3)*1000000
666666.6666666666
galileo> eval(0.3)*sqrt(7)
0.7937253933193772
```

The constants are `pi`, `e`, and `i` (or `j`) for the imaginary unit. `true` and `false`
are the two booleans, and `inf` stands for infinity in limits and integrals.

A stored expression takes `e` as Euler's number when it is stored: after `r = -k*e*s`,
the `e` in `r` is 2.718... for good. Naming `e` as an unknown later, as in
`odesolve(r, [s e], ...)`, is then an error that says so. Give such an unknown another
name, such as `E` or `e1`. Typed directly in the command, `e` can be an unknown:
`solve(e + 2 == 5, e)` is `3`.

```galileo
galileo> (2 + 3*i)*(2 - 3*i)
13
galileo> i^2
-1
```

## Simplify and eval

`simplify` and `eval` decide what a result looks like. `simplify(x)` writes `x` in one fixed
form, and `eval(x)` gives its digits.

The fixed form is a fraction N/D of polynomials in the symbols, constants and functions of
`x`. Its terms are multiplied out and collected, and common factors of N and D are
cancelled. Square roots move out of denominators. `sin(a)^2 + cos(a)^2 = 1` is used in
whichever direction gives the shorter form. Two ways of writing the same value give the
same form, and simplifying a second time changes nothing. `factor`, `expand` and `apart`
give other forms on request.

```galileo
galileo> simplify((x^2 - 1)/(x - 1))
x+1
galileo> simplify((x+1)^2)
x^2+2*x+1
galileo> simplify(1 - cos(x)^2)
sin(x)^2
galileo> simplify(1/sqrt(2))
sqrt(2)/2
```

The setting `calc` chooses what Galileo does with what you type:

- `calc = "simplify"`, the default: arithmetic is worked out exactly and shown in the
  form `simplify` gives, so `1/3 + 2/6` shows `2/3` and `(x+1)^2` shows `x^2+2*x+1`.
  Commands give their own forms: `factor(x^2 + 2*x + 1)` is `(x+1)^2`.
- `calc = "eval"`: results with fractions, roots or constants come out in digits, as on a
  calculator. Whole numbers stay whole. A result with letters is a formula, and stays
  exact as with `calc = "simplify"`: `x/2 + 2` shows `x/2+2`, `sqrt(2)*x` stays `sqrt(2)*x`.
- `calc = "off"`: what you type stays as you typed it until you call `simplify` or `eval`.

`clear` keeps the setting.

```galileo
galileo> 1/3 + 2/6
2/3
galileo> 0.1*x + 0.2*x
0.3*x
galileo> sqrt(1/2)
sqrt(2)/2
galileo> calc = "eval";
galileo> 1/3 + 2/6
0.6666666666666666
galileo> sqrt(0.5)
0.7071067811865476
galileo> 2 + 3
5
galileo> x/2 + (x + 4)/2
x+2
galileo> sqrt(2)*x
sqrt(2)*x
galileo> calc = "off";
galileo> 1/3 + 2/6
1/3+2/6
galileo> simplify(1/3 + 2/6)
2/3
galileo> eval(1/3 + 2/6)
0.6666666666666666
galileo> calc = "simplify";
```

With `calc = "off"`, some things still run:

- Variables are replaced by their values.
- Commands such as `inv`, `factor`, `diff` and `solve` simplify their input and give their
  result.
- Comparisons and conditions decide: `0.1*x + 0.2*x == 0.3*x` is `true`.
- Arithmetic on floats runs.
- Loops and function bodies compute as with `calc = "simplify"`.
- Joining strings and functions of vectors and matrices (such as `abs([3 -4])`) run.

## Names and variables

`name = value` stores a value. Names start with a letter or `_`, and may contain letters,
digits and `_`. A name that has no value is a symbol, so expressions stay symbolic.

```galileo
galileo> p = (x + 1)^2
x^2+2*x+1
galileo> expand(p)
x^2+2*x+1
```

Names in a stored expression are looked up again each time it is used (late binding):

```galileo
galileo> f = a2*x;
galileo> a2 = 3;
galileo> f
3*x
```

`who` lists the variables you defined, and `clear` removes them all; `clear(a2, f)` removes
only the names given, so they are plain symbols again.

```galileo
galileo> a2 = 3;
galileo> clear(a2)
galileo> a2 + 1
a2+1
```

A symbol stands for any complex number, so simplification only uses rules that hold for
every complex value. `sqrt(x^2)` stays as typed: it is `x` for `x = 3`, but `3` for
`x = -3` and `-i` for `x = i`. Likewise `log(exp(x))` stays, since `log(exp(2*pi*i))` is
`0`. `assume` tells Galileo more about a symbol, and the rules that need it apply:

- `assume(x, real)`: `sqrt(x^2)` is `abs(x)`, `log(exp(x))` is `x`, `log(x^2)` is
  `2*log(abs(x))`.
- `assume(x > 0)` (or `positive`): `sqrt(x^2)` is `x`, `log(x^3)` is `3*log(x)`.
- `assume(x < 0)` (or `negative`): `sqrt(x^2)` is `-x`.
- `assume(n, integer)`: `n` is real too, and `sin(n*pi)` is `0`.
- `assume(u < 1)`, `assume(0 < u, u < 1)`: a range, which also decides the sign of a whole
  expression. With `0 < u < 1` and `0 < v < 1`, `1 - u^2` and `1 - u*v` are positive, so
  they come out of a square root and a root of their product splits in two.
- `assume(v < c)`: a bound against another expression, kept as the relation `c - v > 0`,
  which decides the sign of `c - v` and of `(c - v)/c`.

Each argument of `assume` is its own fact, so several can be given at once:
`assume(a > 0, u < 1, n, integer)` is read left to right.

`forget(x)` removes what was assumed about `x`, and `forget()` removes everything.

```galileo
galileo> sqrt(x^2)
sqrt(x^2)
galileo> assume(x, real);
galileo> sqrt(4*x^2)
2*abs(x)
galileo> log(exp(x))
x
galileo> forget(x);
galileo> assume(x < 0);
galileo> sqrt(x^2)
-x
galileo> forget();
galileo> assume(0 < u, u < 1, 0 < v, v < 1);
galileo> sqrt((1 - u^2)*(1 - v^2))
sqrt(1-u^2)*sqrt(1-v^2)
galileo> simplify(sqrt((1 - u*v)^2))
1-u*v
galileo> forget();
```

A name that is not a command, used as a function of variables (`y(t)`, `rho(t)`,
`mass(r)`), is an undefined function. A one-letter name, or a letter followed by digits or
`_` and more (`f2`, `v_r`), is one with any arguments, as in `f(0)`. A longer name with
only numbers as arguments is an error, and so is a command name with one letter added or
dropped, such as `sinx`, since both are usually slips.

## Derivatives

`d(y, t)` is the derivative of the function `y` at `t`, and `d(y, t, 2)` the second
derivative. When `y` has no value it is an unknown function and the derivative stays
symbolic, so it can be stored and used later, for example in `dsolve` or `eulerlagrange`.
`d(expr, x)` and `d(expr, x, k)` differentiate any expression, like `deriv`.

```galileo
galileo> d(x^3, x, 2)
6*x
galileo> deriv(y(t)^2, t)
2*y(t)*d(y, t)
galileo> T = d(y, t)^2/2;
galileo> eulerlagrange(T - y^2/2, y, t)
d(y, t, 2) == -y
galileo> d(rho(t)*t, t)
t*d(rho, t)+rho(t)
galileo> sinx(1)
Error: unknown function sinx (did you mean sin?)
galileo> foo(1)
Error: unknown function foo
```

An unknown function of several variables is written with its arguments, `h(x, y)`, and
its mixed derivatives do not depend on the order:

```galileo
galileo> d(d(h(x, y), x), y) - d(d(h(x, y), y), x)
0
```

The prime is never a derivative: `y'` is the transpose of `y` (see below), and `y'(t)`
is an error that suggests `d(y, t)`.

Steps and impulses, `heaviside(x - a)` and `dirac(x - a)`, follow the rules used for beams
and switched signals. A product with an impulse is sifted, `h(x)*dirac(x - a)` is
`h(a)*dirac(x - a)`; a polynomial times a step is kept in powers of `(x - a)` (Macaulay
form); antiderivatives come in the same form, and `dsolve` takes conditions at both ends
of an interval:

```galileo
galileo> d(heaviside(x - 2)*(x - 2)^3/6, x)
heaviside(x-2)*(x-2)^2/2
galileo> x^2*dirac(x - 2)
4*dirac(x-2)
galileo> integrate(5*dirac(x - 2) + 3*heaviside(x - 1)*(x - 1)^2, x)
5*heaviside(x-2)+heaviside(x-1)*(x-1)^3
galileo> dsolve(d(y, x, 4) == -heaviside(x - 2), y, x, [y(0) == 0, d(y, 0, 2) == 0, y(6) == 0, d(y, 6, 2) == 0])
2*x^3/9-56*x/9-heaviside(x-2)*(x-2)^4/24
```

`dsolve` also solves partial differential equations: give the unknown and the list of its
variables, `dsolve(pde, u, [x, t])`, and optionally a list of conditions, `u(x, 0) == f`
for a value and `d(u, x)(0, t) == 0` for a slope. First-order equations are solved along
their characteristics, with an arbitrary function `F` when no condition fixes it; the wave
equation gives right and left moving waves; heat, wave and Laplace equations on an
interval are solved by separation of variables, as a finite sum of modes when the start is
one and otherwise as a Fourier series that stays a `sum` over `n`:

```galileo
galileo> dsolve(d(u, t) + 2*d(u, x) == 0, u, [x, t])
F(x-2*t)
galileo> dsolve(d(u, t) + 2*d(u, x) == 0, u, [x, t], [u(x, 0) == exp(-x^2)])
exp(-(x-2*t)^2)
galileo> dsolve(d(u, t, 2) == 4*d(u, x, 2), u, [x, t])
F(x-2*t)+G(2*t+x)
galileo> dsolve(d(u, t) == d(u, x, 2), u, [x, t], [u(0, t) == 0, u(pi, t) == 0, u(x, 0) == sin(x) + 3*sin(2*x)])
exp(-t)*sin(x)+3*exp(-4*t)*sin(2*x)
galileo> dsolve(d(u, t) == d(u, x, 2), u, [x, t], [u(0, t) == 0, u(1, t) == 0, u(x, 0) == 1])
sum(exp(-pi^2*n^2*t)*sin(pi*n*x)*(2-2*(-1)^n)/(pi*n), n, 1, inf)
```

A series that has letters in its term and no closed form also stays as `sum(...)`, so it
can be differentiated, substituted into or evaluated later:

```galileo
galileo> sum(x^k/k^3, k, 1, inf)
polylog(3, x)
galileo> f = sum(x^k/(k^2 + 1), k, 1, inf)
sum(x^k/(k^2+1), k, 1, inf)
galileo> d(f, x)
sum(k*x^(k-1)/(k^2+1), k, 1, inf)
galileo> eval(subs(f, x, 1/2))
0.3180574806536253
```

`rootsum(p, t, f)` is the sum of `f` over the roots `t` of the polynomial `p`. It is
written out when the roots have a closed form, or when `f` is a polynomial or a fraction of
polynomials in `t` with exact numbers (then the sum comes from the coefficients of `p`,
without the roots), and kept as typed otherwise. Rational integrals
whose denominator has roots with no radical form, such as `x^5 + x + 3`, come out with it;
it differentiates term by term and `eval` gives its number:

```galileo
galileo> rootsum(t^2 - 2, t, 1/(1 + t))
-2
galileo> rootsum(t^5 + t + 3, t, t^2)
0
galileo> rootsum(t^5 + t + 3, t, 1/(1 + t))
-6
galileo> F = integrate(1/(x^5 + x + 3), x)
rootsum(t^5+t+3, t, log(x-t)*(320*t^4/253381-1200*t^3/253381+4500*t^2/253381-16875*t/253381+256/253381))
galileo> eval(subs(F, x, 1) - subs(F, x, 0))
0.27774098455169705
```

With lists, `rootsum([f, g], [x, y], h)` adds `h` over the common roots of a system, as
many equations as unknowns, each root counted as often as it repeats. A linear equation is
solved and put into the others; without one, and with rational coefficients, the sum is
the trace of multiplication by `h` modulo the equations (computed with a Gröbner basis).
Where a line meets an elliptic curve, the three x add up to the slope squared:

```galileo
galileo> rootsum([x^2 + y^2 - 5, x - y + 1], [x, y], x*y)
4
galileo> rootsum([y^2 - x^3 - a*x - b, y - m*x - c], [x, y], x)
m^2
galileo> rootsum([x^2 + y^2 - 5, x*y - 2], [x, y], 1/(x + 3))
39/20
```

## Operators

From loosest to tightest binding:

| Operators | Meaning |
|---|---|
| `a:b`, `a:step:b` | range |
| `y ~ x1 + x2` | model formula, for `fit` and `anova` |
| `\|\|` | or |
| `&&` | and |
| `==` `~=` `!=` `<` `>` `<=` `>=` `.==` `.~=` | comparison; `==` between expressions is an equation; `.==` and `.~=` compare entry by entry |
| `+` `-` | sum, difference |
| `*` `/` `\` `.*` `./` | product, quotient, left division (`A\b` solves `A*x = b`), elementwise product and quotient |
| unary `-` `+` `!` | negation, not |
| `^` `.^` | power and elementwise power, right associative |
| `f(args)` `A[i]` `A'` `A.'` | call, index from 0, conjugate transpose, transpose |

So `-x^2` is `-(x^2)`, `2^3^2` is `2^9`, and `2^-1` is allowed.

```galileo
galileo> 2^3^2
512
galileo> -2^2
-4
galileo> 2^-1
1/2
galileo> 3 > 2 && 1 == 1
true
```

A matrix compared with a number gives 0 or 1 for each entry, for all six comparisons, and so
does a list compared with one value (a column of words read from a file, say). Two matrices
compared with `==` are equal or not as a whole; `.==` and `.~=` compare them entry with entry:

```galileo
galileo> [1 3 2 3] == 3
[0, 1, 0, 1]
galileo> [1 2 3] > 1
[0, 1, 1]
galileo> {"Adelie", "Gentoo", "Adelie"} == "Adelie"
[1, 0, 1]
galileo> [1 2] == [1 2]
true
galileo> [1 2 3] .== [1 5 3]
[1, 0, 1]
```

`NaN` (not a number) marks a missing value, as `read` makes of an empty or `NA` cell in a column
of numbers. It is equal to nothing, not even itself, so `isnan` is the way to find it:

```galileo
galileo> NaN == NaN
false
galileo> isnan([2.5, NaN, 4])
[0, 1, 0]
```

The forms that have no value, `0/0`, `inf - inf`, `inf/inf` and `0*inf`, give `NaN` too, so a ratio
with a zero start shows up as missing instead of passing for a number. Any other number divided
by zero is an error.

```galileo
galileo> x = [0 1 2]; x ./ x
[NaN, 1, 1]
galileo> inf - inf
NaN
```

A decimal computation that grows past the largest float (about `1.8e308`) gives `Inf` (or `-Inf`),
the float infinity, which reads back as itself:

```galileo
galileo> 1e308*10
Inf
galileo> Inf > 1e308
true
```

A comparison with a variable that has no value waits for one: it stays as written, and so do
`if(condition, a, b)`, `max` and `min` around it, until numbers come in. That is how a
piecewise function is plotted or put in the right-hand side of an ODE:

```galileo
galileo> g(x) := if(x < 1, x, 2 - x);
galileo> g(t)
if(t < 1, t, 2-t)
galileo> g(1.5)
0.5
galileo> f = max(x, 0);
galileo> subs(f, x, -2)
0
```

With more than two cases, `piecewise(c1, a1, c2, a2, ..., otherwise)` gives the value of the
first condition that holds, and the last value when none does. It is `if` nested, and prints
that way; `deriv` works branch by branch:

```galileo
galileo> h(x) := piecewise(x < 0, -x, x < 1, x^2, 1);
galileo> [h(-2), h(1/2), h(3)]
[2, 1/4, 1]
galileo> deriv(h(x), x)
if(x < 0, -1, if(x < 1, 2*x, 0))
```

In arithmetic, `true` counts as 1 and `false` as 0, just as comparisons of vectors give 1 and
0 entry by entry. So a condition can switch a term on and off, and adding conditions counts
how often they hold:

```galileo
galileo> (3 < 4)*(2 < 5)
1
galileo> p = 17; t = 21;
galileo> (t <= p)*min(t, p - t) + (t > p)*min(t - p, 2*p - t)
4
galileo> sum(mod(k, 3) == 0, k, 1, 30)
10
```

Comparisons between expressions that are not numbers are also how constraints are written
for `minimize` and `maximize`; a chain such as `0 <= x <= 1` stands for both comparisons:

```galileo
galileo> maximize(3*x + 2*y, [x y], [x + y <= 4, x + 3*y <= 6, x >= 0, y >= 0])
[4, 0]
galileo> minimize(x, x, [0 <= x <= 1])
0
```

A formula `y ~ x1 + x2` names a model: the response on the left, the terms on the right.
It has no value of its own; `fit` and `anova` take it, with the data as a record of columns:

```galileo
galileo> d = {x: [1 2 3 4], y: [3 5 7 9]};
galileo> fit(y ~ x, d)
2*x+1
```

`solve` clears fractions: it multiplies out the denominators, solves what is left, and drops
any root that would make a denominator zero:

```galileo
galileo> solve(x == 1 + 1/x, x)
[(1-sqrt(5))/2, (sqrt(5)+1)/2]
galileo> solve(x^2/(x - 1) == 1/(x - 1), x)
-1
```

`solve` answers with the set of solutions, so a root that repeats appears once; the note
says how often it repeats. Where each root is wanted as often as it repeats, as for the
poles of a transfer function, `polyroots` lists them that way, and `eig` lists eigenvalues
with their multiplicity:

```galileo
galileo> solve(s^2 + 12*s + 36 == 0, s)
-6
galileo> polyroots([1 12 36])
[-6.0, -6.0]
galileo> eig([2 0; 0 2])
[2, 2]
```

`solve` also takes one comparison and gives the set where it holds, as intervals
`[from, to]`, one per row:

```galileo
galileo> solve(x^2 - 4 > 0, x)
[-inf,  -2;
    2, inf]
```

With a list of equations and a list of unknowns, `solve` solves a system and gives one
solution per row. Complex solutions are listed too, as for one equation:

```galileo
galileo> solve([x^2 + y^2 == 1, y == x], [x, y])
[-sqrt(2)/2, -sqrt(2)/2;
  sqrt(2)/2,  sqrt(2)/2]
galileo> solve([x^2 + y^2 == 1, x == 2], [x, y])
[2, -sqrt(3)*i;
 2,  sqrt(3)*i]
galileo> solve([x + y + z == 0, x*y + y*z + z*x == 0, x*y*z == 1], [x, y, z])
[-1/2-sqrt(3)*i/2, -1/2+sqrt(3)*i/2,                1;
 -1/2-sqrt(3)*i/2,                1, -1/2+sqrt(3)*i/2;
 -1/2+sqrt(3)*i/2, -1/2-sqrt(3)*i/2,                1;
 -1/2+sqrt(3)*i/2,                1, -1/2-sqrt(3)*i/2;
                1, -1/2-sqrt(3)*i/2, -1/2+sqrt(3)*i/2;
                1, -1/2+sqrt(3)*i/2, -1/2-sqrt(3)*i/2]
```

When every unknown is assumed real, only the real solutions are listed:

```galileo
galileo> assume(x, real); assume(y, real);
galileo> solve([x^2 + y^2 == 2, x*y == 1 + x], [x, y])
[ -1.3864709139683513, 0.27874433576265645;
 -0.42578666631844453, -1.3485939769943456]
galileo> forget(x); forget(y);
```

A system of polynomials with rational coefficients is solved through a Gröbner basis
(see `groebner`). The basis counts the solutions, with multiplicity, before any is
computed, so the note can say that the list is complete (here: the system has 4 solutions,
2 of them real). A basis `[1]` proves that the equations contradict each other, so there is
no solution at all, real or complex. Coordinates come out exact when they have a short
radical form; otherwise they are decimals, refined by Newton's method on the equations:

```galileo
galileo> solve([x*y == 1, x^2 - y^2 == 1, x + y == 3], [x, y])
Error: solve: no solution: the equations contradict each other (their Gröbner basis is [1]), so they have no common solution, real or complex
```

Systems with parameters, such as `solve([x^2 + y^2 == r^2, y == 2*x], [x, y])`, and systems
with infinitely many solutions are solved by elimination instead: substitution, factoring
and resultants, with every candidate checked in the equations. A row that still contains an
unknown is then a whole family of solutions.

## Calling and defining functions

A function call is a name followed directly by `(`, with no space: `sin(x)`. The
[command reference](builtins.md) lists all built-in functions. A few commands also work
without parentheses: `help`, `help name`, `who`, `whos`, `clear`, `ls`, `pwd`, `cd folder`
and `exit` (or `quit`). The arguments of `load(...)`, `help(...)` and `cd(...)` are
taken as text, so they need no quotes.

A dotted name such as `const.c` or `metric.polar` is a built-in value: a physical
constant (see [Units](#units)) or a ready-made metric. A few commands are dotted too: `lie.su(n)`, `lie.so(n)`
and `lie.sl(n)` give bases of the Lie algebras, so that `sl(n, q)` names only the matrix
group. A metric prints as the call that
builds it, so its output reads back as the same metric. It is built from its coordinates
and its line element, written with the differentials `d` + coordinate name:

```galileo
galileo> metric.polar
metric.polar
galileo> g = metric([r phi], dr^2 + r^2*dphi^2)
metric([r, phi], dr^2 + r^2*dphi^2)
galileo> christoffel(g)[1, 0, 1]
1/r
galileo> geodesics(g)
[d(r, s, 2) == r*d(phi, s)^2, d(phi, s, 2) == -2*d(phi, s)*d(r, s)/r]
```

`f(x) := expression` (or `f(x) = expression`) defines a function in one line.

```galileo
galileo> g(x) := x^2 + 1
g(x) := x^2+1
galileo> g(3)
10
galileo> deriv(g(t), t)
2*t
```

Longer functions are blocks closed by `end`. What they assign is their own; they read the
variables of the session that they name (and that the functions they call name). A function
`function name(a, b)` returns with `return value`; a function written as
`function out = name(a, b)` returns the value of `out` when it ends.

```galileo
galileo> function r = steps(n)
...>   r = 0;
...>   while n ~= 1
...>     if mod(n, 2) == 0
...>       n = n/2;
...>     else
...>       n = 3*n + 1;
...>     end
...>     r = r + 1;
...>   end
...> end
galileo> steps(27)
111
```

A function that fails on a row or a column is applied entry by entry, giving one result
per entry: with `g(x) := x^2 + 1` above, `g([1 2 3])` is `[2, 5, 10]`. A square matrix
stays a matrix: `g([1 1; 0 1])` squares the matrix.

```galileo
galileo> g(x) := x^2 + 1
g(x) := x^2+1
galileo> g([1 2 3])
[2, 5, 10]
```

## Matrices and vectors

Square brackets build a matrix: spaces or commas separate entries, and `;` or a new line
separates rows. Inside brackets, `[a -b]` has two entries while `[a - b]` and `[a-b]`
have one.

```galileo
galileo> A = [1 2; 3 4]
[1, 2;
 3, 4]
galileo> A'
[1, 3;
 2, 4]
galileo> [1 2*i]'
[   1;
 -2*i]
galileo> [1 2*i].'
[  1;
 2*i]
galileo> det(A)
-2
galileo> A \ [5; 6]
[ -4;
 9/2]
```

`a:b` and `a:step:b` are ranges, which make row vectors.

```galileo
galileo> 1:5
[1, 2, 3, 4, 5]
galileo> 10:-3:1
[10, 7, 4, 1]
```

`*`, `/` and `^` are the matrix operations; `.*`, `./` and `.^` work entry by entry.

```galileo
galileo> [1 2 3] .* [4 5 6]
[4, 10, 18]
galileo> [1 2 3].^2
[1, 4, 9]
```

`x(k)` counts positions from 1 and `x[k]` from 0; `end` inside the parentheses is the last
position. Assigning to a part changes it, and a vector grows when you assign past its end.

```galileo
galileo> v = [10 20 30];
galileo> v(1)
10
galileo> v[1]
20
galileo> v(end + 1) = 40
[10, 20, 30, 40]
```

A position can also be a range or a vector of positions, which picks several at once. A lone
`:` stands for every position, so `A(:, j)` is column `j` and `A(i, :)` is row `i`. One
position of a matrix picks rows, and `A(:)` stacks every entry into one column, read row by
row.

```galileo
galileo> v = [10 20 30 40 50];
galileo> v(2:4)
[20, 30, 40]
galileo> v(end-1:end)
[40, 50]
galileo> v([1 3 5])
[10, 30, 50]
galileo> A = [1 2 3; 4 5 6; 7 8 9];
galileo> A(:, 2)
[2;
 5;
 8]
galileo> A(2, :)
[4, 5, 6]
galileo> A(1:2, 2:3)
[2, 3;
 5, 6]
galileo> A[0, 1:2]
[2, 3]
```

A matrix can be built from blocks: an entry that is itself a matrix is put in place, and the
empty matrix `[]` drops out, so a table can grow row by row from nothing. Rows of different
lengths are an error only when every entry is a plain number; with a variable among them the
sizes are checked once the values are known. A single number counts as a 1 by 1 matrix, so
`v = [5]; v(1)` is 5.

```galileo
galileo> pts = [];
galileo> pts = [pts; 1 2];
galileo> pts = [pts; 3 4]
[1, 2;
 3, 4]
galileo> v = [5];
galileo> v(1)
5
```

The value of a call or of parentheses is indexed the same way, from 1, without naming it
first: `eig(A)(2)`, `(A*b)(end)`.

```galileo
galileo> eig([2 1; 1 2])(2)
3
galileo> ([1 2; 3 4]*[1; 1])(end)
7
```

Ranges work the same way for strings and lists: with `s = "galileo"`, `s(1:4)` is
`"gali"`, and a field of a record indexes like its value: `s.u(end)`. Comparisons such as
`v > 25` work entry by entry and give 1 or 0 (an entry with letters stays a relation, so
`[x1; x2] >= 0` is the list of constraints `[x1 >= 0; x2 >= 0]`). Such a mask, as long as the vector (1 or 0, or
`true`/`false`), keeps the entries marked 1; `find` turns it into positions. For a matrix,
a mask of the same shape picks the marked entries, row by row. A full-length vector of 1s
is read as a mask too, so it keeps every entry. A mask that marks one entry gives that
entry itself, a number rather than a vector of one, so `s(s > 0)` is the positive root.
Likewise a variable that holds one value can be indexed as a vector of one: `r(1)` and
`r(end)` are `r`.

```galileo
galileo> v = [10 20 30 40 50];
galileo> v(v > 25)
[30, 40, 50]
galileo> find(v > 25)
[3, 4, 5]
galileo> v([true false true false false])
[10, 30]
galileo> A = [1 2 3; 4 5 6; 7 8 9];
galileo> A(A > 4)
[5, 6, 7, 8, 9]
galileo> v(v > 45)
50
```

Assigning to several positions takes one value for all of them, or as many values as there
are positions (a matrix of the same shape for a block):

```galileo
galileo> v = [10 20 30 40 50];
galileo> v(2:3) = 0
[10, 0, 0, 40, 50]
galileo> A = [1 2 3; 4 5 6; 7 8 9];
galileo> A(:, 1) = [0; 0; 0]
[0, 2, 3;
 0, 5, 6;
 0, 8, 9]
galileo> A(2:3, 2:3) = [1 0; 0 1]
[0, 2, 3;
 0, 1, 0;
 0, 0, 1]
```

A mask works on the left too, and assigning `[]` removes positions: entries of a vector or
list, rows with `A(i, :) = []` and columns with `A(:, j) = []`.

```galileo
galileo> v = [10 20 30 40 50];
galileo> v(v > 25) = 0
[10, 20, 0, 0, 0]
galileo> v(2) = []
[10, 0, 0, 0]
galileo> A = [1 2 3; 4 5 6; 7 8 9];
galileo> A(:, 2) = []
[1, 3;
 4, 6;
 7, 9]
galileo> A(1, :) = []
[4, 6;
 7, 9]
```

`[a, b] = ...` hands out several values: the entries of a row, a column or a list, one per
name; the columns of a matrix with more rows (such as several solutions of a system); the
results of `lu`, `eig`, `qr`, `svd` and `jordan`; the value and the position of the largest
(or smallest) entry with `[m, k] = max(v)`; and the coefficients of a fit, `[a, b] = fit(...)`, or later from the variable that holds
the fitted formula, `f = fit(...); [a, b] = f` (by name when the names are the fit's
parameters, else in the order of its table).

```galileo
galileo> s = solve(x^4 == x, x);
galileo> [l, u] = sort(s(imag(s) == 0))
l = 0
u = 1
galileo> [m, k] = max([3 7 2])
m = 7
k = 2
galileo> [Q, R] = qr([3 0; 4 5]);
galileo> R
[5, 4;
 0, 3]
```

A matrix over a finite field or ring holds elements of it. `F(A)` turns a matrix of whole
numbers into one over `F`, and it prints as `gf(q, [..])` (or `zmod(n, [..])`), which reads
back as the same matrix. Arithmetic and the matrix commands then work in that field
instead of over the rationals:

```galileo
galileo> F = gf(17);
galileo> A = F([1 2; 3 4])
gf(17, [1, 2;
        3, 4])
galileo> inv(A)
gf(17, [15, 1;
        10, 8])
galileo> rank(gf(2, [1 1 0; 0 1 1; 1 0 1]))
2
galileo> solve([x + y == 1, x == 1], [x, y], gf(2))
gf(2, [1, 0])
```

## Rings and fields

`zmod(n)`, `gf(q)`, `quotientring(f, x, n)` and `numfield(f)` are rings as values. The
wrap form `R(expr)` works out a whole typed expression inside the ring `R`: every number
becomes an element of `R`, `+ - *` are the ring's operations, and a division multiplies by
an inverse. Exponents, positions and counts are never reduced: they say how many times, so
they stay whole numbers, and `R(3^96)` is found by repeated squaring. Names that hold
values are worked out first and then brought into the ring.

```galileo
galileo> R = zmod(97);
galileo> R(29/12)
zmod(97, 59)
galileo> R(3^96)
zmod(97, 1)
galileo> x = 3; y = 6;
galileo> R((3*x^2 + 2)/(2*y))
zmod(97, 59)
```

A letter that holds no value makes a polynomial over the ring, with every coefficient
reduced; it prints as `zmod(n, p)`, which reads back. Once a value is in a ring, arithmetic
with plain numbers and letters stays there (contagion), while two different rings never
mix. `subs`, `degree`, `d`, `coeff`, `gcd`, `factor` (over a prime field), `solve`,
`polydiv` and `lift` work on these polynomials.

```galileo
galileo> R = zmod(97);
galileo> f = R((x + 50)^2)
zmod(97, x^2+3*x+75)
galileo> f == zmod(97, x^2 + 3*x + 75)
true
galileo> R(5)*x + 1
zmod(97, 5*x+1)
galileo> solve(f, x)
zmod(97, [47])
galileo> E = R(y^2 - x^3 - 2*x - 3);
galileo> subs(E, [x y], [3 6])
zmod(97, 0)
```

Matrices hold polynomials over a ring as well; `det`, `trace`, `charpoly`, powers and
`subs` work on them, and `inv` when the determinant is a unit:

```galileo
galileo> F = zmod(7);
galileo> A = F([x 1; 2 x^2])
zmod(7, [x,   1;
         2, x^2])
galileo> det(A)
zmod(7, x^3+5)
galileo> inv(F([1 x; 0 1]))
zmod(7, [1, 6*x;
         0,   1])
```

When the modulus is composite, a division by a zero divisor is an error that names the
shared factor; matrices over `zmod(n)` invert when their determinant is a unit. `crt` joins
elements of rings with coprime moduli, `zmod(m)(x)` reduces an element of `zmod(n)` when
`m` divides `n`, and `hensel` lifts a simple root mod `p` to a root mod `p^k`. A quotient ring
takes its coefficients mod any `n`.

```galileo
galileo> zmod(91)(1/7)
Error: zmod(91, 7) has no inverse in zmod(91) (it shares the factor 7 with 91)
galileo> A = zmod(91, [1 2; 3 4]);
galileo> inv(A)
zmod(91, [89,  1;
          47, 45])
galileo> crt(zmod(3, 2), zmod(5, 3))
zmod(15, 8)
galileo> zmod(5)(zmod(15, 8))
zmod(5, 3)
galileo> hensel(x^2 + 1, zmod(5, 2), 4)
zmod(625, 182)
galileo> Q = quotientring(x^2 + 1, x, 15);
galileo> Q((x + 1)^3)
quotientring(x^2+1, x, 15, 2*x+13)
```

### Linear codes

A matrix over `gf(q)` whose rows are independent is the generator of a linear code: its
codewords are all combinations of the rows. `mindist(G)` is the minimum distance (the fewest
nonzero entries of a nonzero codeword), `weightdist(G)` counts the codewords of each weight
from 0 to the length, and `dual(G)` generates the dual code. `circulant(v)` builds the
square matrix of cyclic shifts of `v`, the block of double circulant and quasi-cyclic codes.

```galileo
galileo> B = gf(2, [1 0 0 0 0 1 1; 0 1 0 0 1 0 1; 0 0 1 0 1 1 0; 0 0 0 1 1 1 1]);
galileo> mindist(B)
3
galileo> weightdist(B)
[1, 0, 0, 7, 7, 0, 0, 1]
galileo> weightdist(dual(B))
[1, 0, 0, 0, 7, 0, 0, 0]
galileo> F = gf(3);
galileo> G = [F(eye(6)) circulant(F([0 1 1 2 1 2]))];
galileo> mindist(G)
5
```

## Strings

Strings are written in double quotes. `+` joins a string with anything.

```galileo
galileo> s = "x = " + 3
"x = 3"
galileo> uppercase("galileo")
"GALILEO"
galileo> format("{} + {} = {}", 1, 2, 3)
"1 + 2 = 3"
```

The other string commands are `str`, `num`, `split`, `join`, `replace`, `contains`,
`lowercase`, `trim` and `length`; `print(a, b, ...)` shows values as text.

## Lists and records

A list holds values of any kind: `{1, "a", [1 2]}`. A record has named fields:
`{mass: 3, name: "ball"}`. `p.field` reads a field, and `p.field = v` makes or changes one.

```galileo
galileo> L = {1, "a", [1 2]};
galileo> L(2)
"a"
galileo> ball = {mass: 3, name: "ball"};
galileo> ball.mass
3
galileo> ball.speed = 2;
galileo> fields(ball)
{"mass", "name", "speed"}
galileo> sq(k) := k^2;
galileo> map(sq, {1, 2, 3})
{1, 4, 9}
```

`append`, `concat`, `reverse`, `map(f, L)` and `filter(f, L)` work on lists (`f` is the
name of a function), and `fields` and `has` on records.

## Units

A number followed by a unit is a quantity: `3 m/s`, `9.81 m/s^2`, `2 kg*m/s^2`,
`1.5 kW*h`. A unit can also follow a matrix or parentheses: `[1 2 3] m`, `(a + b) kg`.
Compound units are written without spaces around `*` and `/` (`kg*m/s^2`); with spaces,
`3 m * g` multiplies `3 m` by the variable `g`. Unit names mean units only right after a
number, a matrix or `)`, so `m` and `s` stay free as variable names. Inside `[ ]`, where a
space separates entries, put quantities in parentheses: `[(1 m) (2 s)]`.

Quantities multiply and divide like any product, and units that cancel give a number.
A sum converts to the units of its first term, and adding different dimensions is an
error. `convert(q, km/h)` changes units, `convert(q)` gives SI base units, and `value(q, km/h)`
is the bare number (for plots and tables).

```galileo
galileo> v = 3 m/s;
galileo> v*(2 s)
6 m
galileo> 1 km + 300 m
1.3 km
galileo> convert(2 kg*3 m/s^2, N)
6 N
galileo> convert(100 km/h, m/s)
27.7777777777778 m/s
galileo> (3 km)/(1500 m)
2
galileo> sin(30 deg)
1/2
galileo> sqrt(16 m^2)
4 m
galileo> 3 m > 200 cm
true
galileo> [1 2 3] m
[1, 2, 3] m
```

The units are the SI ones, with the prefixes T, G, M, k, m, u (micro), n, p and f (and c for
cm): m, g, s, A, K, mol, N, J, W, Wh, Pa, Hz, C, V, ohm, S (siemens), F, H, T, Wb, eV, L,
cal and bar, with VA and var for apparent and reactive power, and the molar concentration M (1 M = 1 mol/L, so mM, uM, nM), the dalton Da (atomic mass unit, kDa for proteins); also min, h, day, yr, atm, lb, ft, inch, mi, mph, AU, ly, the tonne t,
the pound-force lbf, kip (1000 lbf), psi and ksi, and the angles rad and deg.

A length, force or pressure that comes out with a mix of units is given in one simple unit:
a length in mm, m or km, a force or pressure in the force or pressure unit already in the
product (kN stays kN), or else with the prefix that puts the number between 1 and 1000.
A time made of other units (J/W, C/A) is given in seconds.
An equation with quantities and unknowns stays an equation, and `solve` works in SI base
units and gives the answer in a simple unit:

```galileo
galileo> w = 12 kN/m; L = 6 m; E = 210 GPa; I = 8000 cm^4;
galileo> 5*w*L^4/(384*E*I)
12.0535714285714 mm
galileo> (w*L^2/8)*(0.15 m)/I
101.25 MPa
galileo> solve(P*L^3/(48*E*I) == 10 mm, P)
37.3333333333333 kN
galileo> convert(1 ksi, MPa)
6.89475729316836 MPa
```
In chemistry, a concentration times a volume comes out as an amount in mol (or mmol,
umol, nmol), and a rate constant times concentrations as a rate in s^-1 (or per the
time unit in the product). A concentration that comes out of a mix of other units is
given in M, mM, uM or nM:

```galileo
galileo> c = 0.1 M;
galileo> c*(25 mL)
2.5 mmol
galileo> k = 0.5 L/(mol*s);
galileo> k*c
0.05 s^-1
```

`const.c`, `const.G`, `const.g`, `const.h`, `const.hbar`, `const.k` (or `const.kB`), `const.NA`, `const.R`,
`const.e`, `const.me`, `const.mp`, `const.u` (atomic mass unit), `const.eps0`, `const.mu0`, `const.sigma`, `const.Mearth`,
`const.Rearth`, `const.Msun`, `const.Rsun` and `const.Mmoon` are physical constants with
their units, and `dimension(q)` names the dimension of a quantity.

A quantity can be complex, as phasors in circuits are. `conj`, `real`, `imag` and `abs` keep
the units, and `arg` gives the angle without them:

```galileo
galileo> Z = (3 + 4*i) ohm;
galileo> I = (230 V)/Z;
galileo> convert(I, A)
(27.6-36.8*i) A
galileo> abs(Z)
5 ohm
galileo> convert((230 V)*conj(I), kVA)
(6.348+8.464*i) kVA
```

```galileo
galileo> const.c
299792458 m/s
galileo> dimension(const.G)
"length^3/(mass*time^2)"
galileo> h = 10 m;
galileo> convert(sqrt(2*h/const.g))
1.4280869812290344 s
```

## Control flow

`if`, `for` and `while` are blocks closed by `end`. Statements inside show their results
unless they end in `;`. On one line, separate the parts with commas.

```galileo
galileo> for k = 1:3
...>   k^2
...> end
1
4
9
galileo> s = 0; for x in [2 3 5], s = s + x; end; s
10
galileo> n = 7;
galileo> if mod(n, 2) == 0, "even", else, "odd", end
"odd"
```

* `for k = range ... end` or `for x in values ... end` walks a range, a vector, the rows of
  a matrix, a list or a string.
* `while condition ... end` repeats while the condition holds.
* `if c1 ... elseif c2 ... else ... end` picks a branch. `if(c, a, b)` is a function that
  gives `a` or `b`.
* `break` leaves a loop and `continue` starts its next turn.

`plot`, `fsolve` and other commands that take an expression in a variable first work the
expression out as a formula in that variable. A `function` whose loop runs on that variable
can build a formula that doubles in size every round, as `x = x + 0.1*cos(x*t)` does when
`t` has no value. Such a loop stops once a formula passes 20000 terms. `plot`, `fsolve` and
`table` then run the function at each point instead, and other commands give an error that
says so.

## Explanations

Results are always plain Galileo values, which can be pasted back in. Many commands also
add a short explanation, shown apart from the result (as `//` comments at the prompt).
`explain` sets how much they say, as one of three levels: `explain = "brief"` (the
default) gives the short ones, `explain = "teach"` makes them longer for learning, and
`explain = "off"` turns them off. Any other value is an error. The environment variable
`GALILEO_EXPLAIN` sets the starting level, with the same names: `off`, `brief` or `teach`.

With `explain = "teach"`, the commands show the steps a person would take, with the
numbers of the problem: `d` and `deriv` go through the rules (sum, product, quotient, power,
chain rule) one at a time, `integrate` names its method (substitution, by parts, partial
fractions, ...) and checks the answer by differentiating, `limit` says whether it plugs in,
cancels a common factor or uses l'Hôpital's rule, and `solve` shows the formula or, for an
inequality, the sign table.

The algebra, series and matrix commands do the same: `simplify` shows the numerator and the
denominator it cancelled and checks both forms at a sample value, `expand` gives Pascal's row
for a binomial power, `factor` lists the rational roots and multiplies the factors back,
`taylor` tabulates the derivatives and the coefficients f⁽ᵏ⁾(a)/k!, `sum` writes down the
g with g(k) − g(k−1) equal to the term it was given, so the telescoping is there to see, and
checks the closed form against the first few terms (a sum between two numbers lists its
terms instead),
`dsolve` explains the characteristic equation and puts the answer back into the equation,
`det` walks the cofactors, `inv` gives the rule and multiplies A by the answer, `rref` counts
the pivots and `eig` shows det(A − λI), its roots, and the trace and determinant as a check.

```galileo
galileo> explain = true
Error: explain is a level: use explain = "brief" (the levels are "off", "brief" and "teach")
```

## Scripts

A script is a text file of statements, usually named `*.gg`. `load(file)` runs one as if
it were typed in (`.gg` may be left off, and a name with spaces is quoted:
`load("my file.gg")`). From a shell, `galileo file.gg` runs a script and
`galileo -i file.gg` runs it and keeps the prompt open. An error stops the script and
names the file and line: `file.gg:12: ...`.

## Files

`read` and `save` move data in and out. `save(x, "file")` picks the format from the
extension: `.csv` or `.tsv` for tables, `.png`, `.svg` or `.eps` for plots, `.wav` for a sound,
`.tex` for LaTeX, `.gg` for Galileo that `load` reads back, and `.txt` for text. It replaces a file
of the same name and returns the name. `read("file.csv")` gives a record of columns when
the first row holds names, and a matrix when it does not.

```galileo
galileo> d = {t: [0 1 2], y: [1 4 9]};
galileo> save(d, "squares.csv")
"squares.csv"
galileo> e = read("squares.csv");
galileo> e.y
[1, 4, 9]
galileo> save([1 2; 3 4], "m.csv");
galileo> read("m.csv")
[1, 2;
 3, 4]
galileo> latex(x^2/3)
"\frac{x^{2}}{3}"
```

`ls` lists the current folder as a list of names (folders end in `/`), `pwd` names it,
`cd folder` changes it and `rm(file)` removes a file. A name with spaces is quoted:
`rm("old data.csv")`.

```galileo
galileo> rm(m.csv)
galileo> ls
{"squares.csv"}
```

The same commands work in the terminal, in Jupyter, in JupyterLite and in the playground,
so a script that uses names relative to its folder runs unchanged in all of them. In the
browser, files live in the browser: the playground's file panel has a `+` button to add
files and buttons to download, rename and delete them, and JupyterLite's file browser does
the same for its files.

## Changes from the Scala version

* `'` is always the (conjugate) transpose and `.'` the plain transpose; derivatives are written `d(y, t)`, never `y'`.
* Inside a matrix, `[a -b]` has two entries; `[a - b]` and `[a-b]` have one.
* `exit` is not available in a notebook.
