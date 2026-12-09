# Checking a result

Check every result that matters by a route different from the one that produced it. The
examples are transcripts (`explain = "off"`) and run as tests.

| Result | Check |
|---|---|
| antiderivative `F` of `f` | `simplify(deriv(F, x) - f)` is `0` |
| roots of `p` | `simplify(subs(p, x, r))` is `0` for each root `r` |
| solution of a system | substitute every unknown and compare both sides |
| solution `s` of an ODE | put `s` into the equation and simplify |
| factorization | multiply the factors back |
| inverse `B` of `A` | `A*B` is the identity |
| eigenvalues `D`, eigenvectors `V` | `A*V - V*D` is zero; `det(A)` is the product and `trace(A)` the sum of the eigenvalues |
| identity `lhs = rhs` | `simplify(lhs - rhs)` is `0`; if not, try `expand`, `trigexpand`, then numbers |
| numeric root or value | put it back in, and compare with a second method or more digits |
| physics formula | units: adding different dimensions is an error |

## Calculus

```galileo
galileo> F = integrate(x*exp(x), x)
exp(x)*(x-1)
galileo> simplify(deriv(F, x) - x*exp(x))
0
galileo> s = dsolve(d(y, t, 2) + y == 0, y, t)
C1*cos(t)+C2*sin(t)
galileo> simplify(d(s, t, 2) + s)
0
```

A definite integral can be checked against `nintegrate`:

```galileo
galileo> integrate(1/(1 + x^2), x, 0, 1)
pi/4
galileo> eval(pi/4) - nintegrate(1/(1 + x^2), x, 0, 1)
0.0
```

## Roots and systems

```galileo
galileo> r = solve(x^2 - 2*x - 1, x)
[1-sqrt(2), sqrt(2)+1]
galileo> simplify(subs(x^2 - 2*x - 1, x, r(1)))
0
galileo> simplify(subs(x^2 - 2*x - 1, x, r(2)))
0
galileo> c = fsolve(cos(x) - x, x, 1)
0.7390851332151607
galileo> eval(cos(c) - c)
0.0
```

## Factorizations and primes

```galileo
galileo> factor(x^4 - 1)
(x-1)*(x+1)*(x^2+1)
galileo> expand((x - 1)*(x + 1)*(x^2 + 1))
x^4-1
galileo> f = ifactor(2^67 - 1);
galileo> f(1, 1)*f(2, 1) == 2^67 - 1
true
galileo> isprime(f(1, 1)) && isprime(f(2, 1))
true
```

`isprime` is certain below 3.3e24; above that it is a strong probable-prime test, which is
evidence rather than a certificate.

## Matrices

```galileo
galileo> A = [4 1; 2 3];
galileo> B = inv(A)
[3/10, -1/10;
 -1/5,   2/5]
galileo> A*B
[1, 0;
 0, 1]
galileo> [V, D] = eig(A);
galileo> A*V - V*D
[0, 0;
 0, 0]
galileo> det(A) - prod(eig(A))
0
```

## Identities

`simplify` brings both sides to one fixed form, so a difference of `0` settles an identity.
A difference that does not simplify to `0` does not prove the identity false: some
identities need `expand`, `trigexpand` or an assumption first.

```galileo
galileo> lhs = sin(3*x); rhs = 3*sin(x) - 4*sin(x)^3;
galileo> simplify(lhs - rhs)
4*sin(x)^3-3*sin(x)+sin(3*x)
galileo> simplify(trigexpand(lhs - rhs))
0
```

Nested roots are not always brought to one form either. A root that can be written without
nesting is denested (`sqrt(5 + 2*sqrt(6))` gives `sqrt(2) + sqrt(3)`), but
`sqrt(1 + sqrt(2))` cannot, and another way of writing it may stay different. Compare
squares (and signs) instead:

```galileo
galileo> r = sqrt(1 + sqrt(2));
galileo> q = sqrt(2 + 2*sqrt(2))/sqrt(2);
galileo> simplify(r - q)
sqrt(sqrt(2)+1)-sqrt(2)*sqrt(2*(sqrt(2)+1))/2
galileo> simplify(r^2 - q^2)
0
```

When no exact route works, test the claim at a few unremarkable points. Agreement to about
16 digits is evidence; one clear disagreement disproves it. Here `sqrt(x^2) = x` fails for
negative `x`, and holds once `x > 0` is assumed:

```galileo
galileo> w = sqrt(x^2) - x;
galileo> eval(subs(w, x, 0.731))
0.0
galileo> eval(subs(w, x, -2))
4.0
galileo> assume(x > 0);
galileo> sqrt(x^2) - x
0
```
