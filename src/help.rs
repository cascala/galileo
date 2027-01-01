//! Built-in documentation: `help` lists commands by topic, `help(name)` describes one.

pub struct Entry {
    pub name: &'static str,
    pub topic: &'static str,
    pub usage: &'static str,
    pub description: &'static str,
    pub example: &'static str,
}

macro_rules! e {
    ($n:expr, $t:expr, $u:expr, $d:expr, $x:expr) => {
        Entry {
            name: $n,
            topic: $t,
            usage: $u,
            description: $d,
            example: $x,
        }
    };
}

pub const ENTRIES: &[Entry] = &[
    e!(
        "version",
        "Basics",
        "version or version()",
        "The engine version as a string, with the commit and its date when the build recorded them, as in \"0.7.6 (1a2b3c4, 2026-12-09)\".",
        "version"
    ),
    e!(
        "help",
        "Basics",
        "help or help(name)",
        "Lists all commands, or describes one command.",
        "help(deriv)"
    ),
    e!(
        "explain",
        "Basics",
        "explain = \"brief\", explain = \"teach\", explain = \"off\"",
        "Results are always plain Galileo values; explain sets how much commands add to them, as one of three levels. explain = \"brief\" (the default) adds a short explanation, shown apart from the result (as // comments in plain text). explain = \"teach\" gives longer explanations for learning: they walk through the method step by step with the numbers of this run, say why each step is needed and what to notice (d, deriv, integrate, limit, solve, converges, riemannsum, simplify, expand, factor, taylor, sum, dsolve, det, inv, rref, eig, gnfs, nfspoly and polyselect so far; other commands give their full help text). explain = \"off\" turns explanations off for the session. Any other value, true and false included, is an error. The environment variable GALILEO_EXPLAIN sets the starting level: off, brief or teach. A trailing ; hides both.",
        "explain = \"off\""
    ),
    e!(
        "calc",
        "Basics",
        "calc = \"simplify\", calc = \"eval\", calc = \"off\"",
        "How results of what you type are shown. calc = \"simplify\" (the default) works arithmetic out exactly, in the form simplify gives: x = 3; x + 7 is 10 and 1/3 + 2/6 is 2/3. calc = \"eval\" gives results with fractions, roots or constants in digits, like a calculator: 1/3 + 2/6 is 0.6666666666666666; a result with letters is a formula and stays exact, as with calc = \"simplify\" (x/2 + 2 stays x/2+2). calc = \"off\" keeps what you type as typed (1/3 + 2/6 shows 1/3+2/6) until you call simplify or eval; variables, commands such as solve and factor, comparisons, float arithmetic, loops and functions still compute. clear keeps the setting.",
        "calc = \"off\""
    ),
    e!(
        "who",
        "Basics",
        "who",
        "Lists the variables you defined, with their types (whos does the same).",
        "who"
    ),
    e!(
        "clear",
        "Basics",
        "clear, clear(x, f)",
        "clear removes all variables and functions you defined; the calc and explain settings stay. clear(x, f) removes only the variables and functions named, so x is a plain symbol again.",
        "x = 3; clear(x); x + 1"
    ),
    e!(
        "eval",
        "Basics",
        "eval(expr), eval(expr, digits)",
        "Evaluates an expression numerically, for example a fraction or a constant like pi. eval(expr, digits) gives that many significant digits (up to 100000): eval(pi, 50). With 16 digits or fewer only the display is rounded: the value keeps float precision, so eval(2/3, 3)*1000000 is 666666.6666666666 (round(x, n) changes the value). With 17 or more the result is a decimal that keeps its digits through + - * / with exact numbers and with other such decimals (the smaller digit count wins); with an ordinary decimal, or inside a function like sin, it becomes an ordinary decimal (about 16 digits). A decimal typed with more than 17 digits keeps them all. Works for numbers, pi, e, + - * / ^, sqrt, exp, log, the trigonometric and hyperbolic functions and their inverses, entry by entry for matrices. A complex number gets each part to that many digits: eval(exp(i*pi/7), 10). eval(sum(f, k, a, inf), digits) gives a series with no closed form to that many digits (see sum).",
        "eval(sqrt(2), 40)"
    ),
    e!(
        "info",
        "Basics",
        "info(expr)",
        "Shows the internal structure of an expression.",
        "info(x^2+1)"
    ),
    e!(
        "load",
        "Basics",
        "load(file), load(RSA)",
        "Runs the Galileo statements in a file and shows their results, as if they were typed in (a statement ending in ; stays quiet). Quote a name with spaces, load(\"my file.gg\"); .gg may be left off. A file can load others, found next to it. An error stops the file and says where: file.gg:12: ... In the browser, load reads the files of the playground's file panel or of JupyterLite's file browser. In Docker, mount the folder first: docker run -it --rm -v \"$PWD:/work\" cascala/galileo. load(RSA) instead defines the RSA Factoring Challenge numbers: RSA100, RSA110, ... RSA617 by decimal digits and RSA576, RSA640, RSA704, RSA768, RSA896, RSA1024, RSA1536, RSA2048 by bits, with the two primes of each factored one as RSA100p and RSA100q and so on. Factors are included up to RSA250, plus RSA270 and RSA896 (RSA-896, factored in September 2026, is the largest so far); RSA260 was factored in September 2026 too, but its factors are not included yet.",
        "load(RSA)"
    ),
    e!(
        "read",
        "Files",
        "read(\"file\")",
        "Reads a file from the current folder. A .csv or .tsv table whose first row has names gives a record of columns: d = read(\"data.csv\"), then d.time and d.temp are its columns (vectors of numbers, or lists of strings for text). Names are made fit to type: \"temp (C)\" becomes temp_C. Without a header row the table is a matrix. The separator (comma, semicolon or tab) is found from the first line; quoted cells may hold commas; an empty cell is NaN. Any other file comes back as one string. In the browser, add files with the + button of the playground's file panel, or the upload button of JupyterLite's file browser.",
        "save([1 2; 3 4], \"m.csv\"); read(\"m.csv\")"
    ),
    e!(
        "save",
        "Files",
        "save(x, \"file\"), save(\"file.gg\")",
        "Writes x to a file, in the format its extension names, replacing a file of that name: .csv or .tsv for tables (a matrix row by row, a record as named columns, a list as one column), .png, .svg or .eps for a plot, 3D plot or graph (PNG at twice the size on screen; EPS keeps lines and text sharp at any size, with see-through colors mixed with white), .wav for a sound, .tex for LaTeX (as display math \\[ ... \\]), .gg for Galileo that load reads back (x = value), and .txt for text. save(\"file.gg\") writes all your variables and f(x) := ... functions. Returns the file name. In the browser the file shows up in the playground's file panel, or in JupyterLite's file browser, where it can be downloaded.",
        "save(plot(sin(x), x, 0, 2*pi), \"sine.png\")"
    ),
    e!(
        "ls",
        "Files",
        "ls, ls(\"folder\")",
        "The names of the files in the current folder (or another one), as a list of strings; folder names end in /. pwd gives the current folder, cd folder (or cd(\"folder\")) changes it, and cd .. goes up.",
        "ls"
    ),
    e!(
        "pwd",
        "Files",
        "pwd",
        "The current folder, as a string. Files named without a folder are read and written there.",
        "pwd"
    ),
    e!(
        "rm",
        "Files",
        "rm(file)",
        "Removes a file (not a folder): rm(old.csv), or rm(\"my file.csv\") with quotes for a name with spaces.",
        "save(1, \"tmp.txt\"); rm(tmp.txt)"
    ),
    e!(
        "latex",
        "Files",
        "latex(x)",
        "The LaTeX of a value, as a string: an expression, a matrix (as a pmatrix), a list or a record. save(x, \"file.tex\") writes it to a file.",
        "latex(x^2/3 + sqrt(y))"
    ),
    e!(
        "sin",
        "Functions",
        "sin(x), cos(x), tan(x), sec(x), csc(x), cot(x)",
        "Trigonometric functions, in radians. Exact at multiples of pi/12 (15 degrees). sec, csc and cot are 1/cos, 1/sin and 1/tan, and are written that way.",
        "sin(pi/6)"
    ),
    e!(
        "asin",
        "Functions",
        "asin(x), acos(x), atan(x)",
        "Inverse trigonometric functions.",
        "asin(1)"
    ),
    e!(
        "exp",
        "Functions",
        "exp(x)",
        "Exponential function.",
        "exp(1)"
    ),
    e!(
        "log",
        "Functions",
        "log(x), log(x, b), log10(x), log2(x)",
        "Natural logarithm; log(x, b) is the logarithm to base b, log10 and log2 to bases 10 and 2. A logarithm that is a whole number comes out exact: log10(1000) is 3; otherwise log(x, b) is log(x)/log(b).",
        "log10(1000)"
    ),
    e!(
        "sqrt",
        "Functions",
        "sqrt(x)",
        "Square root; sqrt(-1) is the imaginary unit i.",
        "sqrt(16)"
    ),
    e!(
        "abs",
        "Functions",
        "abs(x)",
        "Absolute value; for a complex number a + b*i the modulus sqrt(a^2 + b^2).",
        "abs(-3)"
    ),
    e!(
        "sinh",
        "Functions",
        "sinh(x), cosh(x), tanh(x), asinh(x), acosh(x), atanh(x), sech(x), csch(x), coth(x)",
        "Hyperbolic functions and their inverses. sech, csch and coth are 1/cosh, 1/sinh and 1/tanh, and are written that way.",
        "deriv(tanh(x), x)"
    ),
    e!(
        "atan2",
        "Functions",
        "atan2(y, x)",
        "Angle of the point (x, y), in (-pi, pi].",
        "atan2(1.0, -1.0)"
    ),
    e!(
        "functions",
        "Functions",
        "a(t), rho(t), f(x, y)",
        "A call to a name that is not a command, with variables as arguments, is an undefined function: a(t), rho(t), mass(r). A one-letter name (optionally with digits or a subscript, like a_1) is one with any arguments, as in f(0); a longer name with only numbers, or a command name with one letter added or dropped (sinx), is an error. deriv uses the chain rule: deriv(a(t)^2, t) is 2*a(t)*d(a, t), where d(a, t) is the derivative of a at t. Partial derivatives of functions of several variables are written d(f(x, y), x).",
        "deriv(a(t)^2, t)"
    ),
    e!(
        "max",
        "Functions",
        "max(a, b, ...), min(a, b, ...)",
        "Largest or smallest of numbers (matrix entries count individually). With a variable among the arguments, max(x, 0) waits: it stays as it is until numbers come in, so plot(max(sin(x), 0), x, 0, 10) and right-hand sides of odeplot and odedata can use it. argmax gives the position.",
        "max(1, 2/3, pi)"
    ),
    e!(
        "simplify",
        "Algebra",
        "simplify(expr), simplify(expr, [r1, r2])",
        "simplify(expr) writes expr in one fixed form: a fraction N/D of multiplied-out polynomials (in the symbols, constants and functions of expr) with common factors cancelled, square roots moved out of denominators, and sin^2 + cos^2 = 1 used in whichever direction is shorter. Two ways of writing the same value give the same form, and a second simplify changes nothing. With calc = \"simplify\" (the default) every result of arithmetic is put in this form; see calc. simplify(expr, [r1, r2]) also uses your own rules (see rule) and keeps their result when it is shorter.",
        "simplify(sin(y)^2 + cos(y)^2)"
    ),
    e!(
        "expand",
        "Algebra",
        "expand(expr)",
        "Multiplies out products and powers.",
        "expand((a+b)^2)"
    ),
    e!(
        "factor",
        "Algebra",
        "factor(expr), factor(expr, field)",
        "Factors a polynomial with rational coefficients over the integers, in any variables: (a*x + b)*(c*x + d) comes back from its expanded form. factor(expr, n) factors modulo a prime n (factor(x^4 + 1, 17)); factor(expr, sqrt(d)) over the numbers a + b*sqrt(d), with i for the Gaussian numbers (factor(x^2 + y^2, i)); these two take one variable, or a homogeneous polynomial in two. Irreducible factors of any degree are found (Zassenhaus: factor mod a prime, lift, recombine); x^n - 1 and x^n + 1 split into cyclotomic polynomials. Other expressions get their common factors pulled out. A whole number of any size is factored into primes, given as rows [prime, exponent]: factor(360) is [2, 3; 3, 2; 5, 1], and the explanation shows 2^3 * 3^2 * 5 (trial division, Pollard p - 1 and rho). A number a^n + b^n or a^n - b^n (typed that way, or recognized as b^n + 1 or b^n - 1) is first cut into its algebraic pieces, values of cyclotomic polynomials split again by Aurifeuillean factors, and then each piece is factored. A piece that does not split in about a second gets a row of its own with the whole composite number; the explanation calls it C followed by its number of digits.",
        "factor(x^4 + 4)"
    ),
    e!(
        "subs",
        "Algebra",
        "subs(expr, x, value), subs(expr, [x, y], [a, b])",
        "Replaces the variable x by a value. x can also be an expression that occurs in expr, such as a derivative: subs(m*d(x, t)^2/2, d(x, t), v) gives m*v^2/2. With a list of variables and a list of values, all are replaced at once, so subs(x - y, [x, y], [y, x]) gives y-x.",
        "subs(x^2 + 1, x, 3)"
    ),
    e!(
        "solve",
        "Algebra",
        "solve(f, x), solve(f, x, N), solve([f1 f2], [x y]) or solve([f1 f2], [x y], F)",
        "Solves f = 0 (or an equation lhs == rhs) for x and returns all solutions in a row. An equation in one of sin(x), cos(x), tan(x) gives the solutions with 0 <= x < 2*pi. Polynomials are solved exactly up to degree 4: rational roots first, then the quadratic formula, Cardano's formula for cubics (written with cos when all three roots are real) and Ferrari's method for quartics, also with symbolic coefficients. Higher degrees are factored over the rationals and the pieces of degree 4 or less are solved exactly; numeric (complex) roots otherwise. explain = \"teach\" walks through the formula with the numbers of the equation. Rational functions work too. An inequality, solve(x^2 - 4 > 0, x) with <, >, <= or >=, gives the set where it holds for a polynomial or a quotient of polynomials, as rows [from, to] of intervals (-inf and inf for unbounded ones; [] when no number works); the note says which ends are included, and explain = \"teach\" shows the sign table. solve(f, x, N) gives the roots of a polynomial in Z/N (integers mod N): roots mod each prime with gcd(f, x^p - x), lifted to prime powers (Hensel) and combined (Chinese remainder theorem). With a list of equations and unknowns, solves a linear system, or a polynomial system, giving every solution one per row, complex ones included (only real ones when every unknown is assumed real, assume(x, real)). A polynomial system with rational coefficients goes through a Gröbner basis: it proves there is no solution when the basis is [1], counts the solutions with multiplicity so the list is known to be complete, and gives each solution exactly when its coordinates have a radical form (from factors of degree 4 or less) and as decimals refined by Newton's method otherwise. Systems with parameters, other coefficients or infinitely many solutions are solved by elimination (substitution, factoring and resultants), with every candidate checked in the equations; a row that still contains an unknown is a family of solutions. With a finite field F = gf(q) (or zmod(n), or a prime p) as last argument, the equations are solved in F: linear systems by elimination (free unknowns stay as symbols), one polynomial by its roots in F, other systems by trying every point. Equations with quantities, solve(P*L^3/(48*E*I) == 10 mm, P), are solved in SI base units and the answer comes in a simple unit (here kN). One solution is still a row of one, and solve(...)(1) is that number. The answer is the set of solutions, so a repeated root is listed once (solve(s^2 + 12*s + 36 == 0, s) is -6) and the note says how often it repeats; polyroots lists a root as often as it repeats, and eig lists eigenvalues with multiplicity. For other equations use fsolve.",
        "solve(x^3 - 3*x + 1, x)"
    ),
    e!(
        "fsolve",
        "Algebra",
        "fsolve(f, x, guess) or fsolve([f1 f2], [x y], [x0 y0])",
        "A numeric solution of f = 0 near the guess (Newton's method). For a system, damped Newton's method (Levenberg-Marquardt) with the Jacobian: it works with more or fewer equations than unknowns and with a singular Jacobian, and when the guess leads nowhere it restarts from points scattered around the guess (the note says so). Another guess can give another solution.",
        "fsolve(cos(x) - x, x, 1)"
    ),
    e!(
        "coeff",
        "Algebra",
        "coeff(p, x, n), degree(p, x)",
        "Coefficient of x^n in the polynomial p, and the degree of p in x. x may also be an expression: coeff(3*cos(phi) + 2, cos(phi), 1) is 3, and coeff(law, x^(3/2), 1) takes the constant out of a formula such as best(d) gives. Both go through the terms of p, so the degree may be as high as you like: degree(x^200000 + x + 1, x) is 200000, and a polynomial of 100,000 terms takes a moment.",
        "coeff((x+1)^3, x, 2)"
    ),
    e!(
        "numer",
        "Algebra",
        "numer(f), denom(f)",
        "Numerator and denominator after bringing f over a common denominator.",
        "denom(1/x + 1/y)"
    ),
    e!(
        "factorial",
        "Functions",
        "factorial(n), binomial(n, k)",
        "n! and the binomial coefficient n choose k, exact. For a symbol, factorial(n) stays as it is, and simplify cancels ratios: factorial(n + 2)/factorial(n) becomes n^2 + 3*n + 2, the same for gamma. binomial(n, k) with a whole k and a symbol n is the polynomial n (n - 1) ... (n - k + 1)/k!, so binomial(n, 2) is n*(n - 1)/2; with a symbolic k it stays binomial(n, k) and works out once n and k are numbers.",
        "simplify(factorial(n + 2)/factorial(n))"
    ),
    e!(
        "floor",
        "Functions",
        "floor(x), ceil(x), round(x), round(x, d)",
        "Round down, up, or to the nearest whole number; round(x, d) keeps d decimals. Matrices are rounded entry by entry, and a complex number part by part: round(2.46 - 1.73*i, 1) is 2.5 - 1.7*i. floor and ceil of a letter stay as typed until the letter has a value, and integrate splits the interval at the jumps: integrate(floor(x), x, 0, 7/2) is 9/2.",
        "round(2.5)"
    ),
    e!(
        "mod",
        "Functions",
        "mod(a, b), gcd(a, b), lcm(a, b), gcd(f, g, p), bezout(a, b)",
        "Remainder of a / b (with the sign of b), greatest common divisor, least common multiple. bezout(a, b) gives [g, s, t] with g = gcd(a, b) = s*a + t*b (the extended Euclidean algorithm). gcd of two polynomials in one variable gives their monic greatest common divisor over the rationals (Euclid's algorithm), or modulo a prime p with gcd(f, g, p).",
        "mod(17, 5)"
    ),
    e!(
        "complexity",
        "Algebra",
        "complexity(expr)",
        "Size of an expression (number of nodes).",
        "complexity(a*b + a*c)"
    ),
    e!(
        "and",
        "Algebra",
        "and(a, b), or(a, b), xor(a, b), not(a); also a && b, a || b, !a",
        "Logic on true, false and numbers (nonzero is true).",
        "and(true, false)"
    ),
    e!(
        "d",
        "Calculus",
        "d(y, t), d(y, t, k), d(expr, x), d(expr, x, k)",
        "The derivative. d(y, t) is the derivative of the function y at t, and d(y, t, 2) the second derivative: y may be unknown (it then stays symbolic, so T = d(y, t)^2/2 can be stored and used later in dsolve or eulerlagrange), a function you defined (d(f, 2) is f'(2)), or a variable holding an expression. d(expr, x, k) differentiates any expression k times with respect to x, like deriv. The prime ' is never a derivative: A' is the transpose.",
        "d(y, t, 2) + y"
    ),
    e!(
        "deriv",
        "Calculus",
        "deriv(expr, x)",
        "Derivative of expr with respect to the variable given (other letters count as constants: a partial derivative). explain = \"teach\" (here and for d) goes through the rules one by one, outside in: sum, constant factor, product, quotient, power, chain rule, with this expression's pieces.",
        "deriv(x^3 - 2*x, x)"
    ),
    e!(
        "integrate",
        "Calculus",
        "integrate(f, x) or integrate(f, x, a, b)",
        "Antiderivative of f with respect to x (without the constant; log(x) stands for log|x|), or the definite integral from a to b. Integrands built from x, constants, exp, log, the trigonometric and hyperbolic functions, atan and atanh go through the Risch algorithm, which finds an elementary antiderivative or proves that none exists: then the answer uses a special function when one fits (erf, expint, sinint, ...), with a note saying no elementary antiderivative exists, and otherwise integrate stops with that message (integrate(exp(x)*log(x), x)). It handles every rational function with rational coefficients (Hermite reduction, then partial fractions over the irreducible factors; factors of degree 3 and 4 by their roots in radicals), powers of logarithms by parts, rational functions of sin and cos (u = sin, cos, tan or tan(x/2)) and of e^x, and square roots of quadratics by trigonometric or hyperbolic substitution. explain = \"teach\" names the method a person would use (term by term, the table, substitution, by parts, partial fractions, trig identities, trigonometric substitution), carries it out with this integrand, checks the answer by differentiating it and, for a definite integral, applies the fundamental theorem of calculus. a and b can be inf or -inf; over the whole line it also does a polynomial times e^(quadratic) and, by residues, a rational function times cos(kx) or sin(kx). Step functions of linear arguments integrate in Macaulay form, a polynomial times heaviside(x - a) in powers of (x - a): integrate(heaviside(x - 2)*(x - 2), x) is heaviside(x - 2)*(x - 2)^2/2, dirac(x - a) gives heaviside(x - a), and abs and sign are split the same way. If no formula is found, a definite integral with numeric limits is computed numerically. Integrals nest: in integrate(integrate(f, y, c, d), x, a, b) the inner integral knows x is real (and its sign) on [a, b]; over a box with f a function of differences x − u, y − v, ... (the 1/r integrals over segments, rectangles and bars of partial inductances and potential coefficients) the closed form is a sum over the corners; with number limits and no closed form the nest is computed by adaptive Gauss-Kronrod quadrature. int is the same.",
        "integrate(x*exp(x), x)"
    ),
    e!(
        "fourier",
        "Calculus",
        "fourier(f, t, w), ifourier(F, w, t)",
        "The Fourier transform F(w) = ∫ f(t) e^(−i w t) dt over the whole line (w the angular frequency) and its inverse f(t) = (1/2π) ∫ F(w) e^(i w t) dw. Found with the rules of a course: linearity, t^n f ↦ i^n times the nth derivative of F, e^(i b t) f ↦ F(w − b) (sines and cosines are written as exponentials), Gaussians e^(−a t^2) times polynomials, heaviside(t) f(t) through the Laplace transform at s = i w, e^(−a|t|), dirac(t − a), constants (2π dirac(w)), 1/t^n (with sign(w)) and rational functions by residues. A parameter such as a is taken positive where the integral needs it. The Fourier series is fourierseries.",
        "fourier(exp(-t^2), t, w)"
    ),
    e!(
        "ztrans",
        "Calculus",
        "ztrans(f, n, z), iztrans(F, z, n)",
        "The one-sided z-transform F(z) = Σ f(n) z^(−n) over n = 0, 1, 2, ... and its inverse. ztrans knows polynomials times powers b^n, sines and cosines of n (and their powers), b^n/factorial(n), the delayed step heaviside(n - k) (z^(1-k)/(z - 1)) and the shift rule for an unknown sequence: y(n + 1) becomes z Y(z) - z y(0), y(n - 1) becomes Y(z)/z (y zero before n = 0), so a difference equation turns into algebra; iztrans takes a rational F(z) and sums the residues of F(z) z^(n−1) (a complex pair of poles gives powers times cos and sin). When the formula does not give f(0), the note says what f(0) is.",
        "ztrans(2^n, n, z)"
    ),
    e!(
        "conv",
        "Calculus",
        "conv(a, b), conv(f, g, t), deconv(c, b)",
        "conv(a, b) is the convolution of two vectors, the coefficients of the product of the polynomials they hold: conv([1, 2], [1, 3]) is [1, 5, 6]. conv(f, g, t) is the convolution ∫ f(u) g(t − u) du from 0 to t of two signals that start at t = 0 (its Laplace transform is F(s) G(s); steps and pulses made of heaviside go through that transform). deconv(c, b) divides: it gives the list {q, r} with c = conv(b, q) + r.",
        "conv([1, 2, 3], [1, 1])"
    ),
    e!(
        "ogf",
        "Calculus",
        "ogf(s, x), ogf(A, [x y]) or ogf({A0, A1, ...}, [x y z])",
        "The ordinary generating function of a list of exact terms s = [a(0) a(1) a(2) ...]: the function whose power series is a(0) + a(1) x + a(2) x^2 + .... For a matrix, a(n, k) in row n+1 and column k+1 is the coefficient of x^n y^k; a list of matrices adds a third variable, x^n y^k z^m for row k+1, column m+1 of matrix n+1. ogf looks for a rational function, then for one with a square root (a quadratic equation for the function), then, in one variable, for exp, a power, elliptick or a hypergeometric function (hyp2f1, hyp1f1, hyp0f1). If there is none it gives an equation for the function, called y: a polynomial equation of degree 3 or 4, or a linear differential equation with polynomial coefficients. The answer agrees exactly with every term given and with at least 3 more than were needed to find it, which is evidence but not a proof: the more terms, the safer, and a longer list also finds larger answers.",
        "ogf([1 1 2 5 14 42 132 429 1430], x)"
    ),
    e!(
        "rsolve",
        "Calculus",
        "rsolve(eq, a, n), rsolve(eq, a, n, [a(0), a(1), ...]) or rsolve(eq, a, n, n0, [a(n0), a(n0+1), ...])",
        "Solves a recurrence for a(n), written with a(n), a(n+1), a(n-1), ...: linear with constant coefficients of any order (the roots of the characteristic polynomial; a repeated root r gives n^j r^n, a complex pair gives powers times cos and sin), with a right-hand side made of polynomials times powers such as 2^n (undetermined coefficients), and first-order a(n+1) = r(n) a(n) with a rational r(n), written with factorials. Without start values the answer has constants C1, C2, ...; the answer is checked against the recurrence.",
        "rsolve(a(n+2) == a(n+1) + a(n), a, n, [0, 1])"
    ),
    e!(
        "converges",
        "Calculus",
        "converges(a, n)",
        "Whether the series of the terms a, for n = 1, 2, 3, ..., converges: true or false, and the note names the test that decides it. The tests, in order: the divergence test (terms that do not go to 0), the alternating series test (signs that alternate, sizes that shrink to 0: absolute or conditional convergence), the ratio test, comparison with 1/n^p (converges when p > 1), and the integral test. An error says when none of them decides.",
        "converges((-1)^n/n, n)"
    ),
    e!(
        "riemannsum",
        "Calculus",
        "riemannsum(f, x, a, b, n) or riemannsum(f, x, a, b, n, rule)",
        "Approximates the integral of f from a to b with n pieces of width (b - a)/n. The rule is \"left\", \"right\", \"mid\" (the default; rectangles with the height of f at the left end, right end or middle of each piece), \"trap\" (trapezoids) or \"simpson\" (parabolas through pairs of pieces; n even). The result is exact for a polynomial or rational f with exact ends, a decimal otherwise; the note compares it with the integral. riemannplot draws the shapes.",
        "riemannsum(x^2, x, 0, 1, 4, \"left\")"
    ),
    e!(
        "riemannplot",
        "Calculus",
        "riemannplot(f, x, a, b, n) or riemannplot(f, x, a, b, n, rule)",
        "Draws f from a to b with the rectangles, trapezoids or parabolas of a Riemann sum (rules as in riemannsum); the note gives the sum and the integral.",
        "riemannplot(sin(x), x, 0, pi, 6, \"trap\")"
    ),
    e!(
        "nintegrate",
        "Calculus",
        "nintegrate(f, x, a, b)",
        "Numeric definite integral (adaptive Gauss-Kronrod); a and b can be inf or -inf. Nested, nintegrate(nintegrate(f, y, c, d), x, a, b) integrates numerically over a region (inner limits may depend on outer variables), with no closed form tried.",
        "nintegrate(exp(-x^2), x, -inf, inf)"
    ),
    e!(
        "limit",
        "Calculus",
        "limit(f, x, a) or limit(f, x, a, left), limit(f, x, a, right)",
        "Limit of f as x approaches a, from both sides or one side. a can be inf or -inf. Uses l'Hopital's rule for 0/0 and inf/inf. explain = \"teach\" says how a person would find it: plugging in, factoring and cancelling, comparing the highest powers, or l'Hopital's rule.",
        "limit(sin(x)/x, x, 0)"
    ),
    e!(
        "taylor",
        "Calculus",
        "taylor(f, x, a, n) or taylor(f, x, n)",
        "Taylor polynomial of f around x = a (default 0) up to the term (x-a)^n. series is the same. Around a = inf it is the expansion for large x in powers of 1/x up to 1/x^n: taylor(1/(1+x), x, inf, 3) = 1/x - 1/x^2 + 1/x^3. A function that grows like a product of gamma functions, exponentials and powers comes out as a prefactor times a series 1 + c1/x + ...: taylor(gamma(x), x, inf, 3) is Stirling's series sqrt(2)*sqrt(pi)*exp(-x)*x^(x-1/2)*(1 + 1/(12*x) + 1/(288*x^2) - 139/(51840*x^3)). Works for gamma, factorial and binomial of a*x + b, log(gamma(x)), digamma, polygamma, harmonic (taylor(harmonic(n), n, inf, 4) = log(n) + eulergamma + 1/(2*n) - 1/(12*n^2) + 1/(120*n^4)), logarithms, exp of a polynomial, powers and rational and algebraic functions; such a series usually diverges, its first terms are the best approximation for large x.",
        "taylor(exp(x), x, 0, 4)"
    ),
    e!(
        "sum",
        "Calculus",
        "sum(f, k, a, b), prod(f, k, a, b), sum(A)",
        "Sum or product of f for k = a, a+1, ..., b; sum(A) adds the entries of a matrix. With a symbolic or infinite upper limit, sum finds closed forms for polynomials (sum(k^2, k, 1, n)), geometric series, 1/k^2, 1/k^4, 1/k^6 and e^x as a series, and, by Gosper's algorithm, every sum of a hypergeometric term (products and quotients of polynomials, powers c^k, factorials and binomials) that has a closed form of that kind: sum(1/(k*(k+1)), k, 1, n) = n/(n + 1), sum(k*2^k, k, 0, n), sum(k*factorial(k), k, 1, n). When Gosper finds none, there is none of that kind (1 + 1/2 + ... + 1/n, which comes out as harmonic(n), is the classic case). The binomial theorem gives the sums over k from 0 to n of binomial(n, k) times a polynomial in k and a power z^k, and of binomial(n, k)^2. From k = a to inf, a rational function of k, or (-1)^k times one, is summed through partial fractions and the Hurwitz zeta function: sum(1/(2*k+1)^2, k, 0, inf) = pi^2/8, sum((-1)^k/(2*k+1)^3, k, 0, inf) = pi^3/32, sum(1/(k^2+1), k, 1, inf) = pi/(2*tanh(pi)) - 1/2; odd zeta values stay as zeta(3), and a value that is not elementary stays as a polygamma value. Power series come out in closed form too: polylog(s, z) for z^k/k^s, log, atanh and atan series, harmonic(k) z^k, central binomials (asin), polynomials times z^k/k!, Fourier series of cos(k x)/k^m and sin(k x)/k^m (for real x between 0 and 2 pi) and telescoping sums f(k+1) - f(k), with roots and logarithms. A series with letters and no closed form stays as sum(...). z^k/(2k)! and z^k/(2k+1)! sum to cos, cosh, sin and sinh. When no closed form is found for an infinite sum, the error gives the value of the series, and eval(sum(...)) or calc = \"eval\" returns it as a number; eval(sum(...), 30) gives 30 digits in milliseconds, by accelerating the series (Richardson extrapolation of the partial sums, the Cohen–Villegas–Zagier method for alternating terms) instead of adding millions of terms. Exact sums run up to 100000 terms; with calc = \"eval\", inside eval(...) (from 1000 terms on) or with a decimal in the term (1.0/k^2) they run in floating point, up to 50 million terms. eval(sum(...), digits) of a long finite sum of a convergent series takes the series from a minus the series past b. prod(f, k, a, inf) is an infinite product: a quotient of polynomials in k comes out through gamma values (prod(1 - 1/k^2, k, 2, inf) = 1/2, prod(1 + 1/k^2, k, 1, inf) = sinh(pi)/pi, the Wallis product prod(4*k^2/(4*k^2 - 1), k, 1, inf) = pi/2), and prod(cos(x/2^k), k, 1, inf) = sin(x)/x.",
        "sum(1/k^2, k, 1, 10)"
    ),
    e!(
        "inv",
        "Matrices",
        "inv(A)",
        "Inverse of a matrix; works with symbolic entries. Matrices are written [a b; c d]. To solve A x = b use A\\b, which also gives the least squares solution when A has more rows than columns. Over a finite field, F = gf(17); inv(F(A)) is exact in F (and in zmod(n) when det(A) is a unit there).",
        "A = [a b; c d]; inv(A)"
    ),
    e!(
        "det",
        "Matrices",
        "det(A), det(g)",
        "Determinant. For a metric g, the determinant of its components g_ab.",
        "det([a b; c d])"
    ),
    e!(
        "qr",
        "Matrices",
        "[Q, R] = qr(A)",
        "QR factorization A = Q*R: Gram-Schmidt on the columns of A gives Q with orthonormal columns (Q^T*Q = I), and R is upper triangular with R[i, j] = q_i . a_j. Exact (with square roots) for exact entries; for floats (with at least as many rows as columns) Householder reflections, which keep Q orthogonal to rounding level even when the columns are nearly parallel, with R's diagonal positive as Gram-Schmidt gives it. The columns of A must be independent. Least squares A x = b becomes R x = Q^T b.",
        "[Q, R] = qr([1 1; 1 0; 0 1])"
    ),
    e!(
        "gramschmidt",
        "Matrices",
        "gramschmidt(A)",
        "Orthonormal basis of the column space of A (Gram-Schmidt), as the columns of a matrix; dependent columns are skipped. Also orth(A).",
        "gramschmidt([1 1; 1 0; 0 1])"
    ),
    e!(
        "chol",
        "Matrices",
        "chol(A)",
        "Cholesky factorization of a symmetric positive definite matrix: the lower triangular L with A = L*L^T and a positive diagonal. Gives an error, naming the first pivot that is not positive, when A is not positive definite: this is the quickest test.",
        "chol([4 2; 2 3])"
    ),
    e!(
        "posdef",
        "Matrices",
        "posdef(A)",
        "true when A is symmetric positive definite (x^T*A*x > 0 for every x not 0), tested by elimination: every pivot must be positive. The note lists the pivots. Also isposdef(A).",
        "posdef([2 -1; -1 2])"
    ),
    e!(
        "cond",
        "Matrices",
        "cond(A)",
        "Condition number: the largest singular value divided by the smallest (inf when the smallest is exactly 0). Solving A x = b can magnify relative errors in b by this factor, so in floats expect to lose about log10(cond(A)) of the 16 digits. For a matrix with more rows than columns (a least-squares problem) it uses its column count of singular values. For floats it is the ratio of the values as computed, so a nearly singular float matrix gives a huge number (about 1e16 or more) rather than inf.",
        "cond([1 1; 1 1.0001])"
    ),
    e!(
        "svd",
        "Matrices",
        "svd(A) or [U, S, V] = svd(A)",
        "Singular value decomposition A = U*S*V^T: U and V orthogonal, S diagonal with the singular values s1 >= s2 >= ... >= 0 (square roots of the eigenvalues of A^T*A). svd(A) gives the singular values. Exact for a small matrix of exact numbers (up to 6 rows and columns) whose A^T*A has rational eigenvalues; numeric (one-sided Jacobi) for decimals, floats and larger matrices. cond(A) is s1/sn. The number of nonzero singular values is the rank, and keeping the k largest gives the best rank-k approximation.",
        "[U, S, V] = svd([3 0; 4 5])"
    ),
    e!(
        "jordan",
        "Matrices",
        "jordan(A) or [P, J] = jordan(A)",
        "Jordan form A = P*J*P^-1: J is block diagonal with eigenvalues on the diagonal and 1s just above it inside a block. All blocks 1x1 means A is diagonalizable. The columns of P are eigenvectors and generalized eigenvectors. Needs exact eigenvalues.",
        "[P, J] = jordan([2 1; 0 2])"
    ),
    e!(
        "expm",
        "Matrices",
        "expm(A) or expm(A, t)",
        "Matrix exponential e^A = I + A + A^2/2! + ..., or e^(A t) with a symbol t: exact from the Jordan form (complex eigenvalues a +- bi give e^(a t) cos(b t) and e^(a t) sin(b t)); when the eigenvalues have no exact form, from the inverse Laplace transform of (s I - A)^-1 with numeric poles. With a number or a variable that has a value as the second argument, e^(A T) at that time (expm(A, 0.1), T = 0.1; expm(A, T)). Numeric for decimal entries, complex ones included (expm(-i*H, 0.5)). x(t) = expm(A, t)*x0 solves d(x, t) = A x with x(0) = x0.",
        "expm([0 -1; 1 0], t)"
    ),
    e!(
        "kron",
        "Matrices",
        "kron(A, B), kron(A, B, C, ...)",
        "Kronecker (tensor) product: each entry a_ij of A becomes the block a_ij*B. With more arguments, the product of all of them in order (kets of several qubits, operators on several particles).",
        "kron([1 2; 3 4], eye(2))"
    ),
    e!(
        "diag",
        "Matrices",
        "diag(v) or diag(A)",
        "diag of a vector is the diagonal matrix with those entries; diag of a matrix is the row of its diagonal entries.",
        "diag([1 2 3])"
    ),
    e!(
        "lu",
        "Matrices",
        "[L, U, P] = lu(A)",
        "LU factorization with pivoting, P*A = L*U (also [L, U] = lu(A) with A = L*U).",
        "[L, U, P] = lu([1 2; 3 4])"
    ),
    e!(
        "transpose",
        "Matrices",
        "A', A.' or transpose(A)",
        "Transpose of a matrix. A' is the conjugate transpose: a number is conjugated and a letter becomes conj(x), since a letter is complex unless assumed real (use A.' or transpose(A), which only swap rows and columns, when the entries are real). For a derivative use d(y, t).",
        "[1 2; 3 4]'"
    ),
    e!(
        "backslash",
        "Matrices",
        "A \\ b",
        "Solves the linear system A*x = b for the column x.",
        "[2 1; 1 3] \\ [3; 5]"
    ),
    e!(
        "trace",
        "Matrices",
        "trace(A), size(A), size(A, k)",
        "Sum of the diagonal entries; size gives [rows columns], size(A, 1) the rows and size(A, 2) the columns.",
        "trace([1 2; 3 4])"
    ),
    e!(
        "eig",
        "Matrices",
        "eig(A), eig(K, M), charpoly(A, x)",
        "Eigenvalues of a square matrix (exact when the characteristic polynomial factors or has degree 2, numeric otherwise), and the characteristic polynomial det(A - x*I). An eigenvalue that repeats is listed as often as it repeats (eig([2 0; 0 2]) is [2, 2]). A symmetric matrix of numbers with a decimal entry, or with 5 or more rows, is diagonalized numerically by Jacobi rotations: eigenvalues in increasing order, unit eigenvectors from [V, D] = eig(A). Any other matrix of floats (from eval, say), or of 5 or more rows, gets numeric eigenvalues from the shifted QR algorithm: real ones first, then complex pairs. eig(K, M) solves the generalized problem K v = λ M v (vibration modes with stiffness K and mass M, ω = sqrt(λ)): numerically with a Cholesky factor of M for matrices of numbers with decimals or 3 or more rows (symmetric K, positive definite M; M⁻¹ K otherwise), and exactly from det(K - λ M) = 0 for 2 × 2 or symbolic ones.",
        "eig([2 1; 1 2])"
    ),
    e!(
        "dot",
        "Matrices",
        "dot(u, v), cross(u, v)",
        "Dot product of two vectors, and cross product of two vectors of length 3.",
        "cross([1 0 0], [0 1 0])"
    ),
    e!(
        "norm",
        "Matrices",
        "norm(A), norm(A, 1), norm(A, inf), norm(A, fro)",
        "Matrix norms: 2-norm (largest singular value, the default), 1-norm (largest column sum), inf-norm (largest row sum), Frobenius. For a row or column the 2-norm is its length, exact: norm([1 1]) is sqrt(2), and norm([a b]) is sqrt(abs(a)^2+abs(b)^2), which reads as sqrt(a^2+b^2) once assume(a, real), assume(b, real) say the entries are real.",
        "norm([1 -2; 3 4], 1)"
    ),
    e!(
        "eye",
        "Matrices",
        "eye(n) or eye(n, m)",
        "Identity matrix.",
        "eye(3)"
    ),
    e!(
        "ones",
        "Matrices",
        "ones(n) or ones(n, m), zeros(n) or zeros(n, m)",
        "Matrix of ones or zeros.",
        "ones(2, 3)"
    ),
    e!(
        "rand",
        "Matrices",
        "rand(n) or rand(n, m)",
        "Random matrix with entries uniform in [0, 1).",
        "rand(2)"
    ),
    e!(
        "range",
        "Matrices",
        "a:b or a:step:b",
        "Row vector from a to b. Exact for exact numbers.",
        "0:1/4:1"
    ),
    e!(
        "linspace",
        "Matrices",
        "linspace(a, b) or linspace(a, b, n)",
        "Row vector of n evenly spaced values from a to b (default 100).",
        "linspace(0, 1, 5)"
    ),
    e!(
        "logspace",
        "Matrices",
        "logspace(a, b) or logspace(a, b, n)",
        "Row vector of n values from 10^a to 10^b (default 50).",
        "logspace(0, 2, 3)"
    ),
    e!(
        "index",
        "Matrices",
        "A[i], A[i, j], A[0:2, :], g[a, b], christoffel(g)[a, b, c]",
        "Indexing starts at 0. Works on matrices, metrics and tensor components. A position can also be a range or a vector of positions, and a lone : takes them all, as with A(i, j) (see indexing).",
        "christoffel(metric.polar)[1, 0, 1]"
    ),
    e!(
        "odesolve",
        "Calculus",
        "odesolve(rhs, unknowns, t, start, t0, t1 (, steps)) or odesolve(rhs, unknowns, t, start, t0, t1, \"stiff\")",
        "Solves the system of first-order equations dy/dt = rhs numerically (Runge-Kutta) from t = t0 to t = t1 and returns the unknowns at t1: a number for one unknown, a row otherwise. The arguments are the same as the first six of odeplot; see help(odeplot). Add \"stiff\" for stiff equations, where some parts change much faster than others (chemical kinetics, circuits, d(y, t) = -1000*(y - cos(t))): fixed Runge-Kutta steps then need to be tiny, while the stiff solver takes implicit Radau steps (order 5) with Newton's method on the exact Jacobian and chooses step sizes to keep the error near 10^-8 relative. Delay equations: a right-hand side may read an unknown at an earlier time, as in d(y, t) = -y(t - 1) written odesolve([-y(t - 1)], [y], t, [1], 0, 3); the delay may depend on t and on the current state (y(t) is the current value). The start values are then the history before t0: a number is held constant, an expression in t such as cos(t) gives the past. Solved by the method of steps with Runge-Kutta, reading delayed values from the history or the solution so far by cubic interpolation; the stiff solver doesn't take delays.",
        "odesolve([v, -x], [x v], t, [1 0], 0, pi)"
    ),
    e!(
        "odeplot",
        "Calculus",
        "odeplot(rhs, unknowns, t, start, t0, t1, [X Y] (, steps)), a last \"stiff\" for stiff equations",
        "Solves dy/dt = rhs numerically and plots the solution. The arguments: (1) rhs, a row with the right-hand side of each equation, dy1/dt, dy2/dt, ...; (2) unknowns, the names y1, y2, ... in the same order; (3) t, the name of the independent variable; (4) start, the values of y1, y2, ... at t0 (for a delay equation, the history before t0, see help(odesolve)); (5, 6) t0 and t1, where the solution starts and stops; (7) [X Y], what to draw: two expressions in t and the unknowns for the horizontal and vertical axes ([t y1] plots y1 against t, [y1 y2] is a phase portrait, [r*cos(phi) r*sin(phi)] turns polar coordinates into a picture), or three for a 3D curve; (8) optionally the number of Runge-Kutta steps (default 20000), or \"stiff\" for the stiff solver (see help(odesolve)). The equations must be first order: write d(y, t, 2) = f as two equations, d(y, t) = w and d(w, t) = f, with unknowns [y w].",
        "odeplot([v, -x], [x v], t, [1 0], 0, 2*pi, [t x])"
    ),
    e!(
        "plot",
        "Plotting",
        "plot(f1, f2, ..., x, from, to) or plot(f, x)",
        "Plots one or more expressions of x. The range defaults to -10 .. 10.",
        "plot(sin(x), cos(x), x, 0, 2*pi)"
    ),
    e!(
        "animate",
        "Plotting",
        "animate(f, x, a, b, t, t0, t1[, frames]), animate(fx, fy, t, t0, t1[, frames]), animate(xs, ys), animate(X, Y)",
        "An animated plot with a play button and a time slider: the curve y = f(x, t) as t runs from t0 to t1 (a wave), a point moving along (fx(t), fy(t)) with its path, or a point moving through data such as a numeric solution. 60 frames unless given. With matrices X and Y of the same size, one row per point and one column per moment, the points are joined in order at each moment and the last one leaves a trail: the rods of a pendulum or the arms of a linkage (put the fixed pivot in as a row of zeros). On paper (SVG) later frames are drawn faintly under the first. Combine with show, label with legend, labels and title.",
        "animate(sin(x - t), x, 0, 10, t, 0, 2*pi)"
    ),
    e!(
        "parametric",
        "Plotting",
        "parametric(fx, fy, t, from, to)",
        "Plots the curve (fx(t), fy(t)), with equal scales on both axes.",
        "parametric(cos(3*t), sin(2*t), t, 0, 2*pi)"
    ),
    e!(
        "plot3d",
        "Plotting",
        "plot3d(f, x, a, b, y, c, d)",
        "Plots the surface z = f(x, y) over a <= x <= b, c <= y <= d.",
        "plot3d(sin(x)*cos(y), x, -pi, pi, y, -pi, pi)"
    ),
    e!(
        "surface",
        "Plotting",
        "surface(fx, fy, fz, u, a, b, v, c, d)",
        "Plots a parametric surface.",
        "surface(sin(u)*cos(v), sin(u)*sin(v), cos(u), u, 0, pi, v, 0, 2*pi)"
    ),
    e!(
        "parametric3d",
        "Plotting",
        "parametric3d(fx, fy, fz, t, from, to)",
        "Plots a curve in space.",
        "parametric3d(cos(t), sin(t), t/(2*pi), t, 0, 6*pi)"
    ),
    e!(
        "polarplot",
        "Plotting",
        "polarplot(r, phi, from, to)",
        "Plots the curve at distance r(phi) from the origin, for angles phi from..to.",
        "polarplot(1 + cos(phi), phi, 0, 2*pi)"
    ),
    e!(
        "window",
        "Plotting",
        "window(p, x0, x1, y0, y1)",
        "A copy of the 2D plot p that shows exactly x0..x1 across and y0..y1 up; curves leaving the window are cut off.",
        "window(plot(1/(1 - x), x, 0, 2), 0, 2, -10, 10)"
    ),
    e!(
        "sketch",
        "Plotting",
        "sketch(p)",
        "A copy of the 2D plot p as a drawing: the same scale across and up, so shapes keep their proportions, and no axes, ticks or grid. For geometry pictures built from polyline, scatter, arrow and text.",
        "sketch(show(polyline([0 4 0 0], [0 0 3 0]), text([2 -0.3], \"4\")))"
    ),
    e!(
        "show",
        "Plotting",
        "show(p1, p2, ...)",
        "Overlays plots: all 2D, or all 3D. Plots are values, so p = plot(...) stores one.",
        "show(plot(sin(x), x, 0, pi), plot(cos(x), x, 0, pi))"
    ),
    e!(
        "title",
        "Plotting",
        "title(p, \"text\"), xlabel(p, \"text\"), ylabel(p, \"text\"), zlabel(p, \"text\"), labels(p, \"x\", \"y\" (, \"z\"))",
        "A copy of plot p with a title or axis labels. Plots are values and p itself is not changed, so assign the copy (p = title(p, \"text\")) or nest the calls: title(legend(show(p1, p2), \"a\", \"b\"), \"text\"). There are no title or legend options inside plot(...).",
        "p = plot(sin(t), t, 0, 10); p = title(p, \"A sine\"); labels(p, \"time t\", \"position\")"
    ),
    e!(
        "legend",
        "Plotting",
        "legend(p, \"first\", \"second\", ...)",
        "A copy of plot p with new names for its curves in the legend, one name per curve in the order they were drawn; p itself is not changed, so assign the copy (p = legend(p, ...)). For a contour plot one name labels all levels: legend(contour(...), \"V\") shows V = 1, V = 2, ...",
        "legend(show(plot(sin(x), x, 0, pi), plot(cos(x), x, 0, pi)), \"sine\", \"cosine\")"
    ),
    e!(
        "lineplot",
        "Plotting",
        "lineplot(xs, ys), lineplot(data, [x y]), lineplot(data, [names...], [X Y])",
        "Like scatter, but the points are joined by a line in order of x: for samples of a signal or the rows of a simulation.",
        "lineplot([0 1 2 3], [0 1 4 9])"
    ),
    e!(
        "polyline",
        "Plotting",
        "polyline(xs, ys), polyline(P)",
        "The points joined by straight lines in the order given, P with one row [x y] per point: outlines, shapes and paths that turn back, which lineplot (sorted by x) cannot draw. Combine with other plots, arrow and text using show.",
        "show(polyline([0 4 4 0 0], [0 0 3 3 0]), text([2 1.5], \"4 by 3\"))"
    ),
    e!(
        "arrow",
        "Plotting",
        "arrow([x0 y0], [x1 y1]), arrow([x0 y0], [x1 y1], \"label\")",
        "An arrow from the first point to the second, with an optional label beside it, to add to a plot with show: a force on a sketch, a step of an iteration.",
        "show(plot(x^2, x, -2, 2), arrow([1 3], [1.7 3], \"y = x^2\"))"
    ),
    e!(
        "text",
        "Plotting",
        "text([x y], \"words\")",
        "Words centred at the point (x, y), to add to a plot with show.",
        "show(plot(sin(x), x, 0, 2*pi), text([pi/2 1.1], \"top\"))"
    ),
    e!(
        "structplot",
        "Plotting",
        "structplot(xy, bars), structplot(xy, bars, held, F), structplot(xy, bars, held, F, u)",
        "A drawing of a truss or frame: xy has one row [x y] per node, bars one row [a b] per bar (node numbers). held lists the degrees of freedom that supports hold, numbered 2n - 1 across and 2n up at node n: a node held both ways gets a pin, one held only up a roller. F (the loads) and u (the displacements) have one entry per degree of freedom: loads are drawn as arrows labelled with their size, and u as the deformed shape, its movements enlarged by the factor in the legend. Use [] for an argument that is not needed.",
        "structplot([0 0; 4 0; 2 2], [1 2; 2 3; 3 1], [1 2 4], [0 0 0 0 0 -10])"
    ),
    e!(
        "logx",
        "Plotting",
        "logx(p), logy(p)",
        "A copy of the 2D plot p with a logarithmic x axis (logx) or y axis (logy): equal steps along the axis are equal factors, and the ticks show powers of 10. Points where the value is not positive are left out. A curve plotted over a range that spans decades is best sampled with logspace and lineplot.",
        "logy(plot(exp(x), x, 0, 10))"
    ),
    e!(
        "define",
        "Basics",
        "f(x) := expr, f(x, y) := expr (or f(x) = expr)",
        "Defines your own function. Call it like a built-in one: f(3), f(t + 1). d(f, x) and d(f, x, 2) are its derivatives at x. Functions can call themselves together with if(...). ans in the body is replaced by the last result when the function is defined, so deriv(f(x), x) followed by g(x) := ans makes g the derivative.",
        "f(x) := x^2 + 1; f(3)"
    ),
    e!(
        "if",
        "Basics",
        "if(condition, a, b), or the block if condition ... elseif condition ... else ... end",
        "As a block, runs the statements of the first branch whose condition is true (a matrix counts as true when all its entries do); elseif and else are optional, and end closes it. Inside a block, statements show their results unless they end in ;. As a function, if(condition, a, b) is a when the condition is true, b otherwise; only the chosen branch is computed, so recursive functions stop. When the recursive call is the whole branch, as in count(n, k) := if(k == n, k, count(n, k + 1)), it is run as a loop and may take millions of steps. Conditions use == ~= < > <= >= and && || !; in arithmetic a condition counts 1 when it holds and 0 when it does not, so (x > 0)*x and sum(mod(k, 3) == 0, k, 1, 30) work. For more than two cases, piecewise(c1, a1, c2, a2, ..., otherwise). A condition with a variable that has no value waits, and so does the if: if(x < 1, x, 1) stays as it is until x is a number, so it can be plotted or put in an ODE.",
        "fact(n) := if(n == 0, 1, n*fact(n-1)); fact(10)"
    ),
    e!(
        "piecewise",
        "Basics",
        "piecewise(c1, a1, c2, a2, ..., otherwise)",
        "A function given by cases: the value of the first condition that holds, and the last value when none does. It is the same as if(c1, a1, if(c2, a2, otherwise)) and prints as that. Only the chosen branch is computed. A condition with a variable that has no value waits, so piecewise(x < 0, -x, x) can be plotted, put in an ODE or differentiated (deriv works branch by branch).",
        "g(x) := piecewise(x < 0, -x, x < 1, x^2, 1); [g(-2), g(1/2), g(3)]"
    ),
    e!(
        "for",
        "Language",
        "for k = values ... end, for x in values ... end",
        "Runs the statements up to end once for each value: each number of a range (for k = 1:10, for t = 0:0.1:1; walked one at a time, so for k = 1:10^7 builds no list), each entry of a row or column vector, each row of a matrix, each item of a list, each character of a string, or each field name of a record. Statements inside show their results unless they end in ;. break leaves the loop, continue goes to the next value. On one line, separate the parts with commas: for k = 1:3, print(k), end.",
        "s = 0; for k = 1:100, s = s + k^2; end; s"
    ),
    e!(
        "while",
        "Language",
        "while condition ... end",
        "Runs the statements up to end as long as the condition is true; break leaves the loop, continue goes back to the test. Stops with an error after 100 million rounds.",
        "n = 27; steps = 0; while n ~= 1, n = if(mod(n, 2) == 0, n/2, 3*n + 1); steps = steps + 1; end; steps"
    ),
    e!(
        "function",
        "Language",
        "function name(a, b) ... end, function out = name(a, b) ... end",
        "Defines a function of several statements. It has its own variables: only the arguments come in, and nothing it sets is seen outside. return value ends it with that value; with function out = name(...), the value of out at the end is the result. A function that gives no value can still be called as a statement (to print, for example). For a one-line formula, f(x) := ... is shorter.",
        "function r = hyp(a, b), r = sqrt(a^2 + b^2); end; hyp(3, 4)"
    ),
    e!(
        "print",
        "Language",
        "print(a, b, ...), disp(a)",
        "Shows its arguments on one line, separated by spaces; strings without quotes. Useful inside loops and functions. disp is the same.",
        "for k = 1:3, print(\"k =\", k, \"k^2 =\", k^2), end"
    ),
    e!(
        "strings",
        "Language",
        "\"text\", s + t, str(x), num(s), length(s), s(k), uppercase, lowercase, trim, split, join, replace, contains, format",
        "Text in double quotes. + joins text with anything (\"x = \" + 3 is \"x = 3\"). str(x) is x as text, num(s) reads a number from text. s(k) is the k-th character (from 1), s[k] counts from 0. uppercase(s), lowercase(s), trim(s) (spaces at the ends removed); split(s) at spaces or split(s, sep), giving a list; join(list, sep); replace(s, old, new); contains(s, part); format(\"{} + {} = {}\", 1, 2, 3) puts values in place of each {}.",
        "split(\"a,b,c\", \",\")"
    ),
    e!(
        "find",
        "Language",
        "find(v)",
        "The positions (from 1) of the entries of a vector that are not zero or false, as a row vector. Comparisons work entry by entry, so v(find(v > 2)) keeps the entries above 2.",
        "v = [5 1 7 2]; v(find(v > 2))"
    ),
    e!(
        "list",
        "Language",
        "{a, b, c}, list(v), L(k), L[k], append(L, x), concat(L1, L2), map(f, L), filter(f, L), reverse(L), length(L)",
        "A list holds values of any kind, also other lists and matrices. L(k) is item k counting from 1, L[k] counts from 0, and L(end) is the last item. L(k) = x changes an item (and extends the list when k is just past the end). list(v) turns a vector or a string into a list. append adds items at the end, concat joins lists (or strings), map(f, L) applies a function by name to each item, filter(f, L) keeps the items where f is true, contains(L, x) tests membership. for x in L ... end walks it.",
        "sq(x) := x^2; map(sq, {1, 2, 3})"
    ),
    e!(
        "record",
        "Language",
        "{name: value, ...}, r.name, r.name = value, fields(r), has(r, \"name\")",
        "A record holds named values. Make one with {mass: 3, name: \"ball\"} or field by field: p.mass = 3 creates p when it does not exist yet. Records can hold records: p.pos.x = 1. fields(r) lists the names, has(r, \"name\") tests for one.",
        "p = {mass: 2, v: 3}; p.mass*p.v^2/2"
    ),
    e!(
        "assignment",
        "Language",
        "x(k) = value, A(i, j) = value, A[i, j] = value, x(end + 1) = value, x(2:4) = value, A(:, j) = column",
        "Changes one entry of a vector, matrix or list: x(k) counts from 1, x[k] from 0. A vector grows when k is past its end (missing entries become 0), so x = []; for k = 1:5, x(k) = k^2; end builds a vector. In positions, end is the last one: x(end), x[end], x(end + 1) = v appends. A(k) = row replaces row k of a matrix. With ranges or : as positions, the value is one number for all of them or as many values as positions: x(2:4) = 0, A(:, 1) = [1; 2], A(1:2, 1:2) = [1 0; 0 1].",
        "x = []; for k = 1:5, x(k) = k^2; end; x"
    ),
    e!(
        "elementwise",
        "Matrices",
        "A .* B, A ./ B, A .^ B",
        "Entry-by-entry product, quotient and power of two matrices of the same size, or of a matrix and a number (1 ./ [1 2 4] is [1, 1/2, 1/4]). * / ^ on matrices are the matrix operations; + and - are entry by entry already.",
        "[1 2 3] .* [4 5 6]"
    ),
    e!(
        "equations",
        "Algebra",
        "lhs == rhs",
        "Compares two values: true or false when that can be decided, otherwise an equation, which solve, fsolve, implicitplot and dsolve accept. A matrix and a number compare entry by entry, like < and >: [1 3 2 3] == 3 is [0, 1, 0, 1], so find(v == 3) gives the positions. Two matrices compare as a whole.",
        "solve(x^2 == 2*x + 3, x)"
    ),
    e!(
        "polyroots",
        "Algebra",
        "polyroots(p, x), polyroots([a_n ... a_1 a_0])",
        "The roots of a polynomial, numerically: given as a polynomial in x or as its coefficients from the highest power down. Each root is listed as often as it repeats; real roots first, then complex pairs. For exact roots use solve.",
        "polyroots(s^3 + 2*s^2 + 3*s + 1, s)"
    ),
    e!(
        "polycoeffs",
        "Algebra",
        "polycoeffs(p, x)",
        "The coefficients of the polynomial p in x, from the highest power down to the constant, as a row: polycoeffs(3*x^2 - 1, x) is [3, 0, -1]. polyroots takes the same list. Degree up to 1000000. A quotient of two polynomials with number coefficients that divides exactly, such as (x^n - 1)/cyclotomic(n), counts as the polynomial it equals.",
        "polycoeffs(2*x^3 - x + 5, x)"
    ),
    e!(
        "polydiv",
        "Algebra",
        "polydiv(p, q, x)",
        "Long division of polynomials in x: [quotient, remainder] with p = quotient*q + remainder and the remainder of lower degree than q. Polynomials with number coefficients may have degree up to 100000; with letters among the coefficients, up to 200.",
        "polydiv(x^3 - 1, x - 1, x)"
    ),
    e!(
        "trigexpand",
        "Algebra",
        "trigexpand(expr), trigreduce(expr)",
        "trigexpand applies the addition formulas: sin(a+b), cos(2x), tan(a+b), ... in terms of sines and cosines of the single angles; a multiple angle is expanded up to 12 times the angle (cos(100*pi*t) stays as it is). sinh, cosh and tanh of a sum expand the same way (cosh(a+b) = cosh a cosh b + sinh a sinh b). trigreduce goes the other way: products and powers of sin and cos become sums of sines and cosines of multiple angles.",
        "trigexpand(cos(2*x))"
    ),
    e!(
        "rewrite",
        "Algebra",
        "rewrite(expr, [target]), rewrite(expr, [r1, r2])",
        "Writes expr with other functions; the list names them (a list also for one). [sin, cos] (or [sin]): tan in sines and cosines, exp(a + b*i) = exp(a)*(cos(b) + i*sin(b)). [sinh, cosh]: tanh in sinh and cosh, exp(x) = cosh(x) + sinh(x). [exp]: the trigonometric and hyperbolic functions in exponentials. [log]: the inverse trigonometric and hyperbolic functions as logarithms (atan(x) = i*(log(1 - i*x) - log(1 + i*x))/2). [gamma]: factorial, binomial and beta in gamma. [factorial]: gamma and binomial in factorials. Each rule holds for complex arguments too. The result is left as written: simplify may turn it back (sin(x)/cos(x) simplifies to tan(x)). With rules made by rule(...), rewrite applies them wherever they match, from the inside out, until nothing changes (at most 100 passes).",
        "rewrite(tan(x), [sin, cos])"
    ),
    e!(
        "rule",
        "Algebra",
        "rule(pattern, replacement, [a, b])",
        "A rewrite rule of your own, as a value: r = rule(f(a + b), f(a)*f(b), [a, b]). The listed letters match any expression (the same one wherever a letter occurs); every other name matches only itself. A letter with an assumption matches only what is known to satisfy it: after assume(p > 0), rule(sqrt(p^2), p, [p]) rewrites sqrt(t^2) only once t > 0 is assumed. Sums and products match in any order, and a last letter takes all the terms that are left (a + b against x + y + z: a = x, b = y + z). rewrite(e, [r]) applies rules; simplify(e, [r1, r2]) uses them as one more step and keeps the result only when it is shorter, so simplify(f(x + y)/f(x), [r]) is f(y).",
        "r = rule(f(a + b), f(a)*f(b), [a, b]); rewrite(f(x + y + z), [r])"
    ),
    e!(
        "real",
        "Complex numbers",
        "real(z), imag(z), conj(z), abs(z), arg(z)",
        "Real part, imaginary part, complex conjugate, modulus |z| and argument (angle) of z. A variable is complex unless assumed real, so conj(z) and real(z) stay symbolic until assume(z, real); conj(x + i*y) is conj(x) - i*conj(y). A quantity keeps its units: conj((3 + 4*i) ohm) is (3 - 4*i) ohm, abs of it is 5 ohm.",
        "arg(1 + i)"
    ),
    e!(
        "rect",
        "Complex numbers",
        "rect(z), polar(z)",
        "rect writes z as a + b*i; polar gives [r, phi] with z = r*exp(i*phi).",
        "polar(1 + i)"
    ),
    e!(
        "isprime",
        "Number theory",
        "isprime(n), nextprime(n), prevprime(n)",
        "Whether n is prime (certain below 3.3e24; above that the Baillie-PSW probable-prime test, which no known composite passes), the next prime after n and the last one before it. Any size.",
        "isprime(2^521 - 1)"
    ),
    e!(
        "ifactor",
        "Number theory",
        "ifactor(n), factor(n), factors(n)",
        "Prime factorization of a whole number, as rows [prime, exponent]: 360 gives [2, 3; 3, 2; 5, 1], and the explanation shows 2^3 * 3^2 * 5. Uses trial division, then Pollard's p - 1 and rho. factor(n) also splits numbers a^n +- b^n algebraically first (see help(factor) and algfactor).",
        "ifactor(2^64 + 1)"
    ),
    e!(
        "semiprime",
        "Factoring lab",
        "semiprime(digits), semiprime(digits, seed), semifactors(digits, seed)",
        "A balanced semiprime N = p q with exactly that many digits, p and q primes of the same size drawn at random from the seed (default 0); the same seed always gives the same number. semifactors gives the factorization like factor: [p, 1; q, 1] with p < q. These are the test numbers of the factoring lab.",
        "semiprime(30, 7)"
    ),
    e!(
        "labrun",
        "Factoring lab",
        "labrun(method, N), labrun(method, N, seconds)",
        "Runs one factoring method on N with a time limit (default 5 s) and reports the factor and the work it took. Work is counted in multiplications modulo N, the same on every computer. A method is a built-in name in quotes: \"trial\", \"fermat\", \"hart\", \"rho\", \"pm1\", \"squfof\", \"ecm\", \"qs\"; a lab program like \"iter(x^2 + 1, x - y, 2)\" or \"rel(rti, 64)\" (see help(algosearch)); or the name of your own function f(n) := ... that returns a factor (its work is counted in evaluation steps, so compare user functions by time). The result is a factorization like factor's: rows [p, e] with every prime of N. After the method splits N, a composite part is factored on (as factor does, then by this method again) until all parts are prime; a part that does not split keeps a row of its own. [] when no factor is found.",
        "labrun(\"qs\", semiprime(40, 1))"
    ),
    e!(
        "scoreboard",
        "Factoring lab",
        "scoreboard(methods, digits, trials, seconds)",
        "Runs methods (one, or a row like [\"rho\" \"qs\"]) on balanced semiprimes of the given sizes (a row like 12:4:40, the default), trials numbers per size (default 3), at most seconds per number (default 1). A method stops at the first size where it solves nothing. Shows a table of solved counts, median work and time, and fits how the cost grows: N^a (exponential in the digits), L(1/2) (quadratic sieve) or L(1/3) (number field sieve). Natively the fit uses time, in the browser work units. scoreplot(s) draws it.",
        "scoreboard([\"rho\" \"squfof\" \"qs\"], 16:4:32)"
    ),
    e!(
        "scoreplot",
        "Factoring lab",
        "scoreplot(s), scoreplot(s1, s2, ...)",
        "Plots scoreboard results: log10 of the cost against the number of digits, one series of points per method, plus reference curves for N^(1/2), N^(1/4), L(1/2, 1) and L(1/3, 1.92) drawn through the first point (only where they stay near the data). The fitted growth laws are listed in the scoreboard table.",
        "scoreplot(scoreboard(\"rho\", 12:2:20))"
    ),
    e!(
        "algosearch",
        "Factoring lab",
        "algosearch(seconds), algosearch(seconds, mode), algosearch(seconds, mode, seed), algosearch(seconds, mode, seed, digits)",
        "Searches for new factoring procedures for about that many seconds (default 5). Programs are written in a small language: iter(f, h, x0) iterates x -> f(x, y, i) from x0, with y the value of x at the last power-of-two step, and checks gcd(h, N) (Pollard rho is iter(x^2 + 1, x - y, 2), p - 1 is iter(pow(x, i), x - 1, 2)); rel(s, fb) makes s at step i, checks whether s^2 mod N is a square, and with fb factor-base primes combines smooth values by linear algebra mod 2 (Fermat is rel(rt + i, 0), Hart rel(rti, 0), Dixon rel(rt + i, 64)). Names: x, y, i, rt = ceil(sqrt N), rti = ceil(sqrt(i N)), B = floor(N^(1/3)), d0, d1 (digits of N in base B), small integers; operations + - * ^k, pow(a, i), luc(a) (Lucas V_i, Williams p + 1), inv(a) (a failed inverse mod N reveals a factor). A third kind, grp(world, e, r), raises an element of a group mod N to the power e(i) at step i and checks gcd with N: worlds mul (order p - 1, so grp(mul, i, 0) is Pollard p - 1), quad(d) (a + b sqrt(d), p + 1), cubic(c) (polynomials mod t^3 - c, Bach-Shallit), mat (2 x 2 matrices) and ec(a) (elliptic curves); with r > 0 it starts over with a new element and parameter every r steps, so grp(ec(3), i, 100) is ECM. mode \"evolve\" (default) mutates and recombines the best programs, \"random\" samples at random, \"exhaustive\" tries every small program in order of size. Programs are scored by total work on 12 semiprimes of 12 to 18 digits (or of the sizes in digits, e.g. [20 24 28], after a 12-digit screening; slow), then the best are re-run on other numbers two digits larger next to Pollard rho, with a paired p-value: gains that only show on the training numbers are luck. r[k] is program k as text.",
        "algosearch(10)"
    ),
    e!(
        "leaderboard",
        "Factoring lab",
        "leaderboard()",
        "The best programs found by every algosearch in this session, with how they compare to Pollard rho on numbers no search trained on.",
        "algosearch(1); leaderboard()"
    ),
    e!(
        "gnfs",
        "Factoring lab",
        "gnfs(N), gnfs(N, seconds), gnfs(N, f, m), gnfs(N, f, m, seconds)",
        "Factors N with the number field sieve and prints every step: the polynomial f with f(m) divisible by N (base m, or a special form when N divides b^k +- 1: that is the special number field sieve), the factor bases, the line sieve over pairs (a, b) where both a - b m and the norm b^d f(a/b) are smooth, the linear algebra mod 2 (with quadratic characters), the square root in the number field (Hensel lifting at a prime where f splits) and gcd(X - Y, N). Give your own f (a polynomial in x, made monic if needed) and m to try a polynomial. Default limit 60 s. This is a teaching version: below about 60 digits the quadratic sieve is faster. The result is a factorization like factor's: rows [p, e] with every prime of N. After the method splits N, a composite part is factored on (as factor does, then by this method again) until all parts are prime; a part that does not split keeps a row of its own. [] when no factor is found.",
        "gnfs(2^128 + 1)"
    ),
    e!(
        "nfspoly",
        "Factoring lab",
        "nfspoly(N), nfspoly(N, degree)",
        "Polynomials for the number field sieve on N with their scores: the estimated size in bits of the two norms over a typical sieve region plus Murphy's alpha (how often values of f are divisible by small primes). Lower scores sieve faster. Lists the special forms found for N and the best base-m polynomials of degree 3 to 5 (or of the given degree). r[j] is the coefficient vector of the j-th polynomial, constant term first.",
        "nfspoly(2^128 + 1)"
    ),
    e!(
        "leakhunt",
        "Factoring lab",
        "leakhunt(digits, samples, seed)",
        "Looks for information about p hidden in cheap features of N = p q: residues of N, Jacobi symbols, leading digits, digits in other bases, the continued fraction of sqrt(N) and, up to 6 digits, class numbers h(-4N). Each feature is tested against properties of the smaller prime p (p mod 4, p mod 3, a middle bit, ...) with a chi-squared test on half of the samples (default 16 digits, 4000 samples), corrected for the number of tests (Benjamini-Hochberg) and re-tested on the other half; a naive Bayes predictor tries all features together. Control properties (p = q mod 3, the second bit of p) are known to leak and show that the test works.",
        "leakhunt(12, 2000)"
    ),
    e!(
        "ec",
        "ECC lab",
        "ec(a, b, p), econ(E, P), ecpoint(E, x), ecpoints(E), ecplot(E)",
        "The elliptic curve y^2 = x^3 + a x + b over the integers mod a prime p (above 3, below 2^62), as a record {a, b, p}. A point is a row [x y]; the point at infinity, the zero of the group, is []. econ(E, P) tells whether P is on the curve, ecpoint(E, x) gives the point with that x (or with the next x that has one), ecpoints(E) lists every point but infinity, one row each, and ecplot(E) draws them (p up to 5000): scattered points, symmetric about y = p/2, with nothing left of the smooth curve over the real numbers. A curve with 4a^3 + 27b^2 = 0 mod p is singular and is refused. These are the curves of the ECC lab, which shows on small curves why elliptic curve cryptography is hard to break: see ecadd, eccount, ecproblem, eclabrun and ecscoreboard.",
        "E = ec(2, 3, 97); ecpoint(E, 3)"
    ),
    e!(
        "ecadd",
        "ECC lab",
        "ecadd(E, P, Q), ecneg(E, P), ecmul(E, k, P)",
        "The group law of an elliptic curve. ecadd(E, P, Q) is P + Q: the line through P and Q (the tangent when P = Q) meets the curve in one more point, and its mirror image in the x-axis is the sum; a vertical line gives the point at infinity []. ecneg(E, P) is -P, the mirror image [x, p - y]. ecmul(E, k, P) is k P, P added to itself k times, found by doubling and adding in about 1.5 log2(k) additions. That is the easy direction of elliptic curve cryptography; finding k from P and k P is the discrete logarithm problem (see eclabrun). With explain = \"teach\", ecadd shows the slope and the coordinates worked out mod p, and ecmul the binary digits of k.",
        "E = ec(2, 3, 97); ecmul(E, 5, [3 91])"
    ),
    e!(
        "eccount",
        "ECC lab",
        "eccount(E), ecorder(E, P)",
        "eccount(E) is the number of points of the curve, infinity included. By Hasse's theorem it lies within 2 sqrt(p) of p + 1. Below p = 500 the points are counted one x at a time; above, baby steps and giant steps find the multiples of the orders of a few points (on the curve and on its twist) inside that interval until one number is left (Shanks, Mestre). ecorder(E, P) is the order of P: the smallest n > 0 with n P = [], a divisor of eccount(E).",
        "eccount(ec(2, 3, 97))"
    ),
    e!(
        "ecproblem",
        "ECC lab",
        "ecproblem(bits), ecproblem(bits, seed), ecweakproblem(bits, seed)",
        "A discrete logarithm challenge for the ECC lab: a curve over a prime p of that many bits (6 to 48) with a prime number of points, a base point G of order n, a secret k and Q = k G, drawn at random from the seed (default 0); the same seed always gives the same challenge. The result is a record {E, G, n, N, bits, k, Q}; the task is to find k from the rest, and k is kept so that an answer can be checked. ecweakproblem makes a curve whose number of points N has only prime factors below sqrt(p), with G of the largest order found: the weakness that the method \"ph\" of eclabrun uses, and the reason real curves have a prime (or nearly prime) number of points.",
        "ecproblem(20, 1)"
    ),
    e!(
        "eclabrun",
        "ECC lab",
        "eclabrun(method, c), eclabrun(method, c, limit)",
        "Runs one discrete logarithm method on a challenge c from ecproblem and gives a record {k, work, method, bits, solved}. Work is counted in point additions, the same on every computer; a method that would need more than limit additions (default 2000000) gives up with k = -1. Methods: \"naive\" adds G until Q appears (about n/2 additions); \"bsgs\", baby-step giant-step, looks Q - i m G up in a table of m = sqrt(n) multiples of G (about 1.5 sqrt(n) additions and sqrt(n) points of memory); \"rho\", Pollard's rho, follows a pseudo-random walk on a G + b Q until it meets itself (a few times sqrt(n) additions, no table); \"ph\", Pohlig-Hellman, solves in each prime-power part of n and combines by the Chinese remainder theorem (about the square root of the largest prime factor of n). These are the textbook attacks, on curves far too small to matter. With explain = \"teach\" the note walks through the method with the numbers of the run.",
        "eclabrun(\"rho\", ecproblem(24, 1))"
    ),
    e!(
        "ecscoreboard",
        "ECC lab",
        "ecscoreboard(methods, bits, trials, limit), ecscoreplot(s)",
        "Runs methods (one, or a row like [\"bsgs\" \"rho\"]) on prime-order challenges of the given sizes in bits (a row like 8:4:28, the default), trials challenges per size (default 3), with at most limit point additions per run (default 2000000). A method stops at the first size where it solves nothing. The result is a record {methods, work, exponent}: work has a row [bits, median work of each method] per size (-1 where a method gave up), and exponent the fitted e in work ~ n^e for each method: 1 for \"naive\", 1/2 for \"bsgs\" and \"rho\", so each extra bit of security costs two bits of curve. ecscoreplot(s) draws log2 of the work against the bits, one series of points per method.",
        "ecscoreboard([\"naive\" \"bsgs\" \"rho\"], 8:4:20)"
    ),
    e!(
        "cyclotomic",
        "Number theory",
        "cyclotomic(n), cyclotomic(n, v)",
        "The cyclotomic polynomial Phi_n(x): the product of x - z over the primitive n-th roots of unity z. It has integer coefficients, is irreducible, and x^n - 1 is the product of Phi_d(x) over the divisors d of n. cyclotomic(n, v) puts v in place of x: a number (cyclotomic(8, 10) = 10001) or an expression (cyclotomic(4, 2*x^2)). For the coefficients alone, which is much faster for large n: cyclocoeff (one coefficient), cyclowitness (is it flat), cycloheight (the largest), cyclovalues (how often each value occurs), cycloclass (heights for a whole class of primes), cycloinv (the inverse polynomial), cyclomean (the mean over all n) and cyclomoment (the mean of a power over all n).",
        "cyclotomic(12)"
    ),
    e!(
        "cyclomean",
        "Number theory",
        "cyclomean(k)",
        "The mean of the coefficient of x^k over all cyclotomic polynomials Phi_1, Phi_2, Phi_3, ... (it exists for every k). Times zeta(2) = pi^2/6 it is a rational number b(k)/D_k, with b(k) the integers of OEIS A086811 and D_k = k times the product of p + 1 over the primes p up to k, so the exact result has the form r*6/pi^2. The mean is positive for 2 <= k < 3076 and first negative at k = 3076. The exact value takes about 80 seconds at k = 3076 on four cores (b(3076) has 1307 digits); eval(cyclomean(k)) or calc = \"eval\" runs the same computation once in floating point, about a second at k = 3076. k goes up to 20000.",
        "eval(cyclomean(3076))"
    ),
    e!(
        "cyclomoment",
        "Number theory",
        "cyclomoment(k, j)",
        "The mean of the j-th power of the coefficient of x^k over all cyclotomic polynomials Phi_1, Phi_2, Phi_3, ...: cyclomoment(k, 2) is the mean square, and the variance is cyclomoment(k, 2) - cyclomean(k)^2. Times zeta(2) = pi^2/6 it is rational, so the exact result has the form r*6/pi^2; cyclomoment(1, 2) = 6/pi^2, the share of squarefree numbers. j = 1 is cyclomean(k). The work grows like k^(j+1), so k goes up to 800 for j = 2, 150 for j = 3, 48 for j = 4, and less for j up to 8. eval(cyclomoment(k, j)) or calc = \"eval\" runs once in floating point (k = 800, j = 2 in about 40 seconds); the exact value takes about 15 times longer.",
        "eval(cyclomoment(240, 2))"
    ),
    e!(
        "cyclocoeff",
        "Number theory",
        "cyclocoeff(n, k)",
        "The coefficient of x^k in the cyclotomic polynomial Phi_n(x), without building Phi_n: the product of (1 - x^d)^mu(n/d) over the divisors d of n is cut off after x^k, so the work is about k times the number of divisors, and n may be any whole number below 2^63. Phi_n is palindromic, so a position near the top end is as quick as one near the bottom; the limit is 50000000 positions from the nearer end. k may be a row of positions, such as 0:20, for a row of coefficients. A coefficient that does not fit in 64 bits is an error.",
        "cyclocoeff(105, 7)"
    ),
    e!(
        "cyclowitness",
        "Number theory",
        "cyclowitness(n)",
        "The first coefficient of Phi_n(x) that is not -1, 0 or 1, as [k, a] with a the coefficient of x^k, or [] when Phi_n is flat (all its coefficients are -1, 0 or 1). It builds longer and longer stretches from the bottom and stops at the first such coefficient, so a polynomial that is not flat usually answers at once; a flat one is scanned up to the middle. Phi_n may have degree up to 100000000.",
        "cyclowitness(3*5*7)"
    ),
    e!(
        "cycloheight",
        "Number theory",
        "cycloheight(n)",
        "The height of Phi_n(x), its largest coefficient in absolute value, read from the low half of the coefficients (Phi_n is palindromic for n > 1) without building Phi_n as an expression. Phi_n may have degree up to 100000000. Phi_n has the height of Phi_m with m the product of the primes of n.",
        "cycloheight(3*5*7*11*13)"
    ),
    e!(
        "cyclovalues",
        "Number theory",
        "cyclovalues(n)",
        "How often each value occurs among the coefficients of Phi_n(x), zeros included, as rows [value, count] by value; the counts add up to totient(n) + 1. Sums of powers follow: with v = cyclovalues(n), sum(v(:, 2) .* v(:, 1).^2) is the sum of the squares of the coefficients, the fourth powers give sum a^4, and v(abs(v(:, 1)) == 2, 2) counts the coefficients +-2. Phi_n may have degree up to 100000000.",
        "cyclovalues(3*5*7)"
    ),
    e!(
        "cycloinv",
        "Number theory",
        "cycloinv(n)",
        "The inverse cyclotomic polynomial psi_n(x) = (x^n - 1)/Phi_n(x), the product of Phi_d(x) over the divisors d < n of n, of degree n - totient(n), built directly from the product of (1 - x^d)^(-mu(n/d)). Degree up to 1000000.",
        "cycloinv(105)"
    ),
    e!(
        "cycloclass",
        "Number theory",
        "cycloclass(M, u), cycloclass(M)",
        "The height of Phi_{M t}(x) for every prime t > M with t = u mod M (u a unit mod M). For such t the coefficients of Phi_{M t} are a_{M t}(t k + c) = sum over j <= k of a_M(k - j) psi((u j + c) mod M), with psi = (1 - x^M)/Phi_M; they depend only on u, so one scan of running sums over Phi_M gives the height for all those t at once, however large. cycloclass(M) does every unit u and gives rows [u, height]; the rows with height 1 are the classes where Phi_{M t} is flat. The work is about M times the number of nonzero coefficients of Phi_M (times the number of classes for cycloclass(M)), up to 150000000000 steps: one class of M = 3*5*29*1741 takes a few seconds.",
        "cycloclass(3*5*7, 2)"
    ),
    e!(
        "algfactor",
        "Number theory",
        "algfactor(n), algfactor(n, effort), algfactor(n, f), algfactor(n, f, effort)",
        "Searches for an algebraic form of the whole number n and factors along it, one row per piece with its size, its prime factors and the composite parts that did not split. It tests, in order: a form typed as a^k +- b^k; n = a^k + 1 or a^k - 1 for every base a (by k-th roots); n = a^k +- b^k for b up to 12*effort; Sophie Germain's a^4 + 4b^4; n dividing b^k +- 1 (a cofactor from a factor table) for b up to 12*effort and k up to 3000*effort; and finally n = f(x) for every polynomial family in families() (built in, plus any added with addfamily); then the same families with a second variable, n = y^d f(x/y) for y up to 50*effort (so x^6 + 27 also finds x^6 + 27y^6); the list includes 81 Aurifeuillean-type families g(c x^2) and g(c x^3) found by search (like x^6 + 8x^2 - 1 = (x^3 + 2x^2 + 2x - 1)(x^3 - 2x^2 + 2x + 1)), and every family is first checked modulo small numbers so most are ruled out without big arithmetic; then Fermat's method (n = a^2 - b^2 with a near sqrt(n), 20000*effort steps), which splits n at once when two factors are close; and last, for every degree d and every base x near the d-th root of n (and of n/c for small leading digits c), it writes n in base x with balanced digits, and when only a few digits are nonzero and all are at most 8*effort, it factors that polynomial. With a polynomial f in one variable, only n = f(x) is tested. Pieces are values of cyclotomic polynomials (split again by Aurifeuillean factors) or of the factors of f. effort (default 1, about a second; up to 10000) also gives Pollard rho and p - 1 that many times more work on each piece. The result has one row per factor found, like factor: [p, e], with a composite part that did not split in a row of its own.",
        "algfactor((2^1062 + 1)/5)"
    ),
    e!(
        "addfamily",
        "Number theory",
        "addfamily(f), families()",
        "addfamily adds a polynomial family f(x) with whole-number coefficients (for example one found with factorsearch) to the list that algfactor tries on every number, for the rest of the session. families() shows the list: the built-in families and the added ones.",
        "addfamily(x^8 + x^4 + 1)"
    ),
    e!(
        "factorsearch",
        "Number theory",
        "factorsearch(expr, k, a, b) (, step)",
        "Hunts for factorizations in a family of polynomials: for k = a, a+1, ..., b, puts k into expr, factors the result over the integers and lists the k for which it splits, with the factors. expr must become a polynomial in one variable, or a homogeneous one in two. r[j] is the j-th factorization found.",
        "factorsearch(x^4 + k, k, 1, 100)"
    ),
    e!(
        "pm1",
        "Number theory",
        "pm1(n), pm1(n, B)",
        "Pollard's p - 1 method with bound B (default 100000): computes 3^E mod n for E = lcm(1, ..., B). A prime p of n with every prime power of p - 1 at most B has 3^E = 1 mod p, because (Z/p)* has order p - 1, so gcd(3^E - 1, n) finds p. It says which case happened and shows p - 1. The result is a factorization like factor's: rows [p, e] with every prime of n. After the method splits n, a composite part is factored on (as factor does, then by this method again) until all parts are prime; a part that does not split keeps a row of its own. [] when no factor is found.",
        "pm1(2^67 - 1)"
    ),
    e!(
        "ecm",
        "Number theory",
        "ecm(n), ecm(n, curves), ecm(n, curves, B1)",
        "Lenstra's elliptic curve method: like p - 1, but in the group of points of a random elliptic curve mod p, whose order varies between p + 1 - 2 sqrt(p) and p + 1 + 2 sqrt(p) from curve to curve. Each curve is a new chance for a smooth group order. Defaults: 50 curves, B1 = 11000 (good for factors of about 20 digits; 50000 for 25, 250000 for 30). algfactor and factor also try a few curves after rho, more with a larger effort. The result is a factorization like factor's: rows [p, e] with every prime of n. After the method splits n, a composite part is factored on (as factor does, then by this method again) until all parts are prime; a part that does not split keeps a row of its own. [] when no factor is found.",
        "ecm(nextprime(7*10^15)*nextprime(10^45))"
    ),
    e!(
        "squfof",
        "Number theory",
        "squfof(n)",
        "Shanks' square forms factorization (SQUFOF): walks the continued fraction of sqrt(k n) until a square appears among the denominators, then walks back from the square form to a factor. It takes about n^(1/4) steps, so it is for n up to about 30 digits. The result is a factorization like factor's: rows [p, e] with every prime of n. After the method splits n, a composite part is factored on (as factor does, then by this method again) until all parts are prime; a part that does not split keeps a row of its own. [] when no factor is found.",
        "squfof(1000000000039 * 10000000000037)"
    ),
    e!(
        "classgroup",
        "Number theory",
        "classgroup(D)",
        "The class group of the negative discriminant D: one reduced form (a, b, c), meaning a x^2 + b x y + c y^2 with b^2 - 4ac = D and |b| <= a <= c, for each class, with its order under composition. Forms of order 2 are called ambiguous; for D = -4N they are exactly the factorizations of N.",
        "classgroup(-4*391)"
    ),
    e!(
        "reduceform",
        "Number theory",
        "reduceform([a, b, c]), composeforms(f, g), formpow(f, k)",
        "Binary quadratic forms a x^2 + b x y + c y^2 written [a, b, c]: the reduced form in the same class, Gauss composition of two forms of the same discriminant (the group law of the class group), and the k-th power of a form.",
        "composeforms([2, 1, 3], [2, 1, 3])"
    ),
    e!(
        "classfactor",
        "Number theory",
        "classfactor(n), classfactor(n, B)",
        "Factoring with the class group (after Schnorr and Lenstra): raises a form of discriminant -4kn to the product of the odd prime powers up to B (default 50000), then squares until the identity appears; the form just before has order 2, so it is ambiguous and splits n. Works when the odd part of the class number is B-smooth; for n up to about 25 digits. The result is a factorization like factor's: rows [p, e] with every prime of n. After the method splits n, a composite part is factored on (as factor does, then by this method again) until all parts are prime; a part that does not split keeps a row of its own. [] when no factor is found.",
        "classfactor(nextprime(10^8)*nextprime(3*10^8))"
    ),
    e!(
        "polyselect",
        "Number theory",
        "polyselect(n), polyselect(n, d), polyselect(n, d, generations)",
        "Explores polynomial selection for the number field sieve: pairs f(x) of degree d (default by size: 3 below 60 digits, 4 below 110, 5 below 220, else 6) and g(x) = x - m with f(m) = n. Starts from the base-m expansion of n, runs a root sieve over rotations f + (j x + k)(x - m) to lower Murphy's alpha (more roots mod small primes), then an evolutionary search over the leading coefficient, the shift of m and the rotation, scored by Murphy's E (Dickman's rho of both sides over the sieve region). Shows lognorm, alpha and E for each step and the best pair, with the check f(m) - n = 0. A teaching tool: real selectors (Kleinjung's algorithm in CADO-NFS and msieve) search far more leading coefficients and also translate f.",
        "polyselect(nextprime(10^59)*nextprime(10^60))"
    ),
    e!(
        "digits",
        "Number theory",
        "digits(n)",
        "The number of decimal digits of the whole number n.",
        "digits(2^521 - 1)"
    ),
    e!(
        "base",
        "Number theory",
        "base(n, b)",
        "The whole number n written in base b, from 2 to 36, as a string. Bases 16, 2 and 8 carry the prefix 0x, 0b or 0o, so the text inside the quotes can be typed as a number: 0x103 is 259. In the other bases the string holds the digits alone, with the letters a to z for the digits 10 to 35.",
        "base(0xff + 0b100, 16)"
    ),
    e!(
        "primes",
        "Number theory",
        "primes(n), primes(a, b), prime(k), primepi(n)",
        "The primes up to n (or from a to b) by the sieve of Eratosthenes, the k-th prime (2 is the first), and the number of primes up to n. primepi counts without listing the primes (Legendre's sieve on the values floor(n/k), about a second at 10^12) and works up to 10^13; prime(k) starts near the x where li(x) = k, counts exactly there and sieves the short gap, for k up to 3*10^11.",
        "primes(30)"
    ),
    e!(
        "divisors",
        "Number theory",
        "divisors(n), sigma(n), totient(n)",
        "All divisors of n, their sum, and Euler's phi: how many of 1..n share no factor with n (eulerphi is the same).",
        "divisors(28)"
    ),
    e!(
        "powmod",
        "Number theory",
        "powmod(a, b, n), modinv(a, n)",
        "a^b mod n computed by repeated squaring (fast for huge b), and the inverse of a mod n (the x with a*x = 1 mod n).",
        "powmod(2, 1000, 1001)"
    ),
    e!(
        "multorder",
        "Number theory",
        "multorder(a, n), primroot(n)",
        "The smallest k > 0 with a^k = 1 mod n, and the smallest primitive root mod n (a number whose powers give every unit).",
        "multorder(2, 13)"
    ),
    e!(
        "crt",
        "Number theory",
        "crt([r1, r2, ...], [m1, m2, ...])",
        "Chinese remainder theorem: the smallest x >= 0 with x = r_i mod m_i (moduli without common factors). With ring elements, crt(zmod(3, 2), zmod(5, 3)) joins them into the one element of zmod(15) that reduces to each; zmod(3)(x) reduces it back.",
        "crt([2, 3, 2], [3, 5, 7])"
    ),
    e!(
        "pollard",
        "Number theory",
        "pollard(n), isqrt(n)",
        "One factor of n found by Pollard's rho method, and the integer square root (largest k with k^2 <= n).",
        "pollard(8051)"
    ),
    e!(
        "letters",
        "Number theory",
        "letters(text), word(list)",
        "letters turns the letters of a text into numbers A = 0, B = 1, ..., Z = 25 (other characters are skipped); word turns numbers back into letters, taking them mod 26. For shift ciphers.",
        "word(mod(letters(\"HELLO\") + 3, 26))"
    ),
    e!(
        "encode",
        "Number theory",
        "encode(text), decode(n)",
        "encode turns a text into one whole number (its bytes in base 256); decode turns the number back into the text. For RSA examples.",
        "decode(encode(\"Hi Galileo\"))"
    ),
    e!(
        "perm",
        "Groups",
        "perm(\"(1 2 3)(4 5)\", n), cycles(p)",
        "A permutation of 1..n written in one-line notation, p = [p(1), p(2), ...], from cycle notation; cycles(p) goes back.",
        "cycles([2, 3, 1, 5, 4])"
    ),
    e!(
        "compose",
        "Groups",
        "compose(p, q), pinverse(p)",
        "p after q: first q, then p, so compose(p, q)[i] = p[q[i]]. pinverse undoes p.",
        "compose([2, 3, 1], [2, 1, 3])"
    ),
    e!(
        "porder",
        "Groups",
        "porder(p), psign(p)",
        "Order of a permutation (smallest k with p^k = identity: the lcm of its cycle lengths) and its sign (+1 even, -1 odd).",
        "porder([2, 3, 1, 5, 4])"
    ),
    e!(
        "generate",
        "Groups",
        "generate(g1, g2, ...), cayley(G)",
        "All permutations made by composing the generators, one per row (the identity first); cayley(G) is the group table: entry (i, j) is the row number of G_i after G_j.",
        "cayley(generate([2, 3, 1]))"
    ),
    e!(
        "sym",
        "Groups",
        "sym(n), alt(n), cyclic(n), dihedral(n), units(n), group(\"Q8\"), group(p1, p2, ...)",
        "Groups as values: the symmetric and alternating groups on n points, the cyclic group of order n, the symmetries of a regular n-gon (order 2n), the units of Z/n, the quaternion group Q8 and Klein four-group V4 by name, or the group generated by permutations. A group prints as the call that rebuilds it.",
        "G = sym(4); order(G)"
    ),
    e!(
        "order",
        "Groups",
        "order(G), elements(G), gens(G), orders(G), cayley(G)",
        "order(G) is the number of elements of G. elements(G) lists them (one permutation per row), gens(G) its generators, orders(G) gives [order, count] for the orders of its elements, and cayley(G) its group table.",
        "orders(group(\"Q8\"))"
    ),
    e!(
        "subgroup",
        "Groups",
        "subgroup(G, p1, ...), center(G), derived(G), sylow(G, p)",
        "Subgroups: generated by elements of G, the center (what commutes with everything), the commutator subgroup [G, G], and a Sylow p-subgroup (of the largest p-power order dividing |G|).",
        "order(sylow(alt(5), 5))"
    ),
    e!(
        "cosets",
        "Groups",
        "cosets(G, H), isnormal(G, H), quotient(G, N), classes(G)",
        "Left cosets gH (one representative per row), whether H is normal in G, the quotient group G/N, and the conjugacy classes (one representative per row; the note gives the class equation).",
        "quotient(sym(4), subgroup(sym(4), [2, 1, 4, 3], [3, 4, 1, 2]))"
    ),
    e!(
        "kernel",
        "Groups",
        "kernel(G, H, f1, ...), image(G, H, f1, ...), ishom(G, H, f1, ...)",
        "A homomorphism G -> H given by the images f1, f2, ... of the generators of G (in the order of gens(G)): its kernel, its image, or whether such a homomorphism exists.",
        "order(kernel(sym(3), cyclic(2), [2, 1], [1, 2]))"
    ),
    e!(
        "isomorphic",
        "Groups",
        "isomorphic(G, H), abelianinv(G), cayleygraph(G)",
        "Whether two groups (up to order 2000) are isomorphic (the note gives a map); the invariant factors [d1, d2, ...] of G/[G, G], so G/[G, G] is Z/d1 x Z/d2 x ...; and a picture of G, one color of arrows per generator. Groups can also be given by a presentation: group(\"<a, b | a^4, b^2, (a*b)^2>\") (coset enumeration).",
        "isomorphic(group(\"<a, b | a^4, b^2, (a*b)^2>\"), dihedral(4))"
    ),
    e!(
        "isabelian",
        "Groups",
        "isabelian(G), issolvable(G), issimple(G), dprod(G, H)",
        "Whether G is abelian, solvable (its derived series reaches the trivial group) or simple (no normal subgroups but 1 and G); dprod is the direct product.",
        "issolvable(sym(5))"
    ),
    e!(
        "gf",
        "Rings and fields",
        "gf(q), zmod(n), gf(q, x), zmod(n, x), F = gf(9); F(a + 1)",
        "The finite field with q = p^k elements and the ring of integers mod n, as values. An element is made by gf(q, x), zmod(n, x) or F(x); in gf(p^k) with k > 1 elements are polynomials in a, where a is a root of modulus(F). Elements add, subtract, multiply, divide and take powers (negative powers are inverses); numbers mix in. characteristic(F), modulus(F), order(F), elements(F), isfield(F), lift(x). F(A) turns a matrix into one over F, which prints as gf(q, [..]); arithmetic, det, inv, rank, rref, null, A\\b, charpoly and eig are then exact in F.",
        "F = gf(9); F(a + 1)^2"
    ),
    e!(
        "ring",
        "Rings and fields",
        "R = zmod(n); R(expr), F = gf(q); F(expr), Q = quotientring(f, x, n); Q(expr)",
        "The wrap form: R(expr) works out the typed expression inside the ring R. Every number becomes an element of R, + - * are the ring's operations and a division multiplies by an inverse (an error names the shared factor when there is none, as in zmod(91)(1/7)); exponents, positions and counts stay whole numbers, so R(3^96) is found by repeated squaring and never reduces the 96. Variables and calls inside are worked out first and then brought into R. Letters that hold no value make a polynomial over R: R((x + 50)^2) is zmod(97, x^2 + 3*x + 75), with every coefficient reduced. Once a value is in R, arithmetic with plain numbers and letters stays in R (R(5)*x + 1), while values of two different rings never mix. R(A) for a matrix gives a matrix over R. An element of zmod(m) moves to zmod(n) when n divides m: zmod(5)(zmod(15, 8)) is zmod(5, 3).",
        "R = zmod(97); x = 3; y = 6; R((3*x^2 + 2)/(2*y))"
    ),
    e!(
        "ringpoly",
        "Rings and fields",
        "R(p) for a polynomial p; subs, degree, d, coeff, gcd, factor, solve, polydiv, lift",
        "Polynomials whose coefficients live in zmod(n) or gf(q), made by the wrap form or by contagion (R(5)*x). They print as zmod(n, p) and read back. subs(p, [x y], [3 6]) evaluates in the ring; degree(p[, x]), d(p, x) and coeff(p, x, k) work coefficient by coefficient; polydiv(p, q) gives {quotient, remainder} when the leading coefficient of q is a unit; gcd(p, q) is the monic gcd over a field; factor(p) factors into monic irreducibles over gf(p); solve(p, x) lists the roots in the ring (over zmod(n) mod each prime power, then the Chinese remainder theorem); lift(p) writes the coefficients as whole numbers. A division of polynomials is allowed only when it is exact; otherwise polydiv or quotientring is the tool. Matrices hold these polynomials too, R([x 1; 2 x^2]), printed as zmod(7, [x, 1; 2, x^2]): + - *, powers, det, trace and charpoly work without division, subs, d and lift entry by entry, and inv when the determinant is a unit.",
        "F = zmod(7); factor(F(x^4 + 1))"
    ),
    e!(
        "hensel",
        "Rings and fields",
        "hensel(f, r, k)",
        "Lifts a root r = zmod(p, ...) (or zmod(p^j, ...)) of the integer polynomial f to a root mod p^k by Newton's method one power of p at a time. The root must be simple: f'(r) must not be 0 mod p. The result reduces back to r.",
        "hensel(x^2 + 1, zmod(5, 2), 4)"
    ),
    e!(
        "isunit",
        "Rings and fields",
        "isunit(x), zerodivisors(R), units(R)",
        "Whether a ring element has an inverse (in zmod(n): whether it shares no factor with n), the list of nonzero zero divisors of a small ring (the nonzero elements that are not units), and the group of units of zmod(n) or gf(q) under multiplication.",
        "zerodivisors(zmod(12))"
    ),
    e!(
        "gl",
        "Groups",
        "gl(n, q), sl(n, q), group(M1, M2, ...), order(A)",
        "Matrix groups over a finite field: the invertible n x n matrices over gf(q), those of determinant 1, and the group generated by invertible matrices over gf(q) or zmod(m). Every group command works on them (order, center, classes, sylow, issimple, isomorphic, ...), and elements, gens, classes and cosets come back as matrices. order(A) is the order of one invertible matrix. Groups are listed element by element, so orders stop at 500000.",
        "issimple(sl(3, 2))"
    ),
    e!(
        "mindist",
        "Rings and fields",
        "mindist(G), weightdist(G), dual(G), circulant(v)",
        "Linear codes over gf(q) (q up to 256), given by a generator matrix G whose rows span the code. mindist(G) is the minimum distance: the fewest nonzero entries of a nonzero codeword, found by the Brouwer-Zimmermann method on disjoint information sets, so [36, 18] codes over gf(4) take a fraction of a second. weightdist(G) counts the codewords of each weight 0..n (every codeword is listed, so q^k is at most 2e8). dual(G) is a generator matrix of the dual code, the vectors orthogonal to every row. circulant(v) is the square matrix whose rows are the cyclic shifts of v to the right; [F(eye(m)) circulant(v)] is a double circulant code, and blocks of circulants give quasi-cyclic codes.",
        "F = gf(4); G = [F(eye(6)) circulant(F([0 1 1 a a 1]))]; mindist(G)"
    ),
    e!(
        "generator",
        "Rings and fields",
        "generator(F), order(x), dlog(h, g)",
        "A generator of the units of F (every nonzero element is a power of it), the multiplicative order of an element, and the discrete logarithm: the x with g^x = h (Pohlig–Hellman with baby-step giant-step).",
        "F = gf(101); dlog(F(3), generator(F))"
    ),
    e!(
        "groebner",
        "Rings and fields",
        "groebner([f1, f2, ...], [x, y, ...]), polyrem(f, [f1, ...], [x, ...]), inideal(f, [f1, ...], [x, ...])",
        "The reduced Gröbner basis of the ideal generated by f1, f2, ... (lex order with x > y > ...; add \"grlex\" or \"grevlex\" for a degree order, and a prime p to work mod p), the remainder of f modulo the ideal, and whether f is in it. In lex order the basis is triangular, which is how systems of polynomial equations are solved by elimination; a basis [1] means no common solution. A lex basis of finitely many solutions is computed in grevlex order first and converted (FGLM). solve uses these bases for polynomial systems.",
        "groebner([x^2 + y^2 - 1, x - y], [x, y])"
    ),
    e!(
        "numfield",
        "Rings and fields",
        "numfield(f), quotientring(f, x), quotientring(f, x, n), quotientring(f, x, zmod(n)), K = numfield(x^2 - 2); K(x + 1)",
        "The number field Q[x]/(f) for f irreducible over Q, and the quotient ring K[x]/(f) with K = Q, or Z/n when a modulus n (or the ring zmod(n)) is given; quotientring(R(f), x) takes the ring from a polynomial over R. With a composite n the ring is not a field, the leading coefficient of f must be a unit, and an element has an inverse exactly when its norm is a unit mod n. Elements are polynomials in x reduced mod f and support + - * / ^ (division fails on a zero divisor, naming the common factor). norm(a), trace(a) and minpoly(a) give the field norm, the trace and the minimal polynomial; modulus, isfield, characteristic, order and lift work as for gf.",
        "K = numfield(x^3 - 2); minpoly(K(x^2 + x))"
    ),
    e!(
        "galois",
        "Rings and fields",
        "galois(f) or galois(f, x)",
        "The Galois group over Q of an irreducible polynomial of degree up to 5, as a group of permutations of its roots (order, issolvable and the other group commands apply). Degree 3 and 4 use the discriminant and the resolvent cubic; degree 5 adds how f factors mod many primes. The note says whether the roots can be written with radicals.",
        "issolvable(galois(x^5 - x - 1))"
    ),
    e!(
        "quat",
        "Rings and fields",
        "quat(a, b, c, d), quat(angle, [x, y, z]), conj(q), norm(q), parts(q), rotate(q, v), rotmatrix(q), su2(q)",
        "Quaternions a + b i + c j + d k (components may be symbolic), with + - * / and whole powers; i j = k but j i = -k. quat(angle, axis) is the unit quaternion of a rotation; rotate(q, v) computes q v q^-1, rotmatrix(q) its 3x3 rotation matrix and su2(q) the matching 2x2 complex matrix: unit quaternions are SU(2), and q and -q give the same rotation (the double cover SU(2) -> SO(3)).",
        "rotate(quat(pi/2, [0, 0, 1]), [1, 0, 0])"
    ),
    e!(
        "lie.su",
        "Rings and fields",
        "lie.su(n), lie.so(n), lie.sl(n), bracket(A, B), coeffs(X, basis), adjoint(X, basis), killing(basis)",
        "Bases of the Lie algebras su(n), so(n) and sl(n) (n up to 6) as lists of matrices (sl(n, q) is the matrix group); the bracket A B - B A (also for quaternions); the coefficients of a matrix in a basis; the matrix of ad(X) = [X, .]; and the Killing form trace(ad x ad y), nondegenerate exactly for semisimple algebras.",
        "B = lie.su(2); bracket(B(1), B(2)) == B(3)"
    ),
    e!(
        "gellmann",
        "Rings and fields",
        "gellmann(), gellmann(n), structure(L), structure(L, \"d\")",
        "The Gell-Mann matrices λ1 … λ8 of su(3) (gellmann(2) are the Pauli matrices, gellmann(n) the generalized ones of su(n)), and the structure constants of a list of matrices L as rows [a, b, c, value]. For a Hermitian basis like gellmann() they are the physicists' f_abc with [Ta, Tb] = i f_abc Tc, Ta = λa/2 (totally antisymmetric, rows a < b < c), and with \"d\" the symmetric d_abc of {Ta, Tb} = δab/n + d_abc Tc. For other bases, [La, Lb] = sum c_abc Lc.",
        "structure(gellmann())"
    ),
    e!(
        "cartan",
        "Rings and fields",
        "cartan(L), roots(L), dim(L, w), casimir(L, w)",
        "For a simple Lie algebra, given as a list such as lie.su(3) or lie.so(5) or by its type \"A2\", \"B3\", \"C2\", \"D4\", \"E8\", \"F4\", \"G2\" (Bourbaki numbering): the Cartan matrix, the positive roots (rows of coefficients of the simple roots), the dimension of the irreducible representation with highest weight w (Dynkin labels, by Weyl's formula), and its quadratic Casimir (λ, λ + 2ρ)/2, which for su(n) is sum Ta Ta with tr(Ta Tb) = δab/2: 4/3 for the quark triplet, 3 for the octet, j(j+1) for spin j.",
        "dim(\"G2\", [1, 0])"
    ),
    e!(
        "rep",
        "Rings and fields",
        "rep(L, w), weights(L, w), decompose(L, w1, w2, ...)",
        "Representations of su(n): rep gives the matrices of a list of n x n matrices L (such as gellmann() or lie.su(2)) in the irreducible representation with highest weight w (Dynkin labels), in an orthonormal Gelfand–Tsetlin basis, so Hermitian matrices stay Hermitian and brackets are kept; for su(2), w = [2j] is spin j. weights lists the weights of that representation (with multiplicity), and decompose splits a tensor product into irreducibles, such as 3 ⊗ 3̄ = 8 ⊕ 1.",
        "decompose(lie.su(3), [1, 0], [0, 1])"
    ),
    e!(
        "table",
        "Calculus",
        "table(expr, k, a, b (, step)) or table(expr, k, [v1, v2, ...])",
        "A row with expr for each k; when expr is itself a row, the rows stack into a matrix.",
        "table(k^2, k, 1, 10)"
    ),
    e!(
        "iterate",
        "Calculus",
        "iterate(f, x, x0, n)",
        "x0, f(x0), f(f(x0)), ... : n steps of x -> f(x), where f is an expression in x.",
        "iterate(x/2 + 1/x, x, 1.0, 5)"
    ),
    e!(
        "dsolve",
        "Calculus",
        "dsolve(ode, y, x), dsolve(ode, y, x, x0, [y(x0), d(y, x0), ...]), dsolve(ode, y, x, [y(a) == p, d(y, b) == q, ...]) or dsolve(pde, u, [x, t], [u(x, 0) == f, ...])",
        "Exact solution of a differential equation written with y, d(y, x), d(y, x, 2), ...: linear with constant coefficients of any order (forcing by polynomials, exponentials, sines and cosines), first-order linear y' + p(x) y = q(x), separable y' = f(x) g(y) (logistic, y' = x/y, ...), and Cauchy–Euler x^2 y'' + b x y' + c y = 0. A list of first-order equations with a list of unknowns solves a linear system: dsolve([d(x, t) == y, d(y, t) == -x], [x, y], t, 0, [1, 0]). Without start values the answer has constants C1, C2, .... Conditions at different points (a boundary value problem) are a list of equations: y(a) == p for the value at a, d(y, a) == q for the slope there and d(y, a, k) == r for the k-th derivative, so a simply supported beam is dsolve(d(y, x, 4) == -w/EI, y, x, [y(0) == 0, d(y, 0, 2) == 0, y(L) == 0, d(y, L, 2) == 0]). The forcing can switch on with heaviside(x - a) or kick with dirac(x - a): y'' + 4 y = heaviside(t - 1) has the part heaviside(t - 1)*(1/4 - cos(2*(t - 1))/4). Other first-order equations it solves: exact (or exact after an integrating factor), Bernoulli, Riccati, homogeneous y' = F(y/x), y' = F(a x + b y) and Clairaut; second order also covers reduction of order, Bessel and Airy equations and equations without x. A partial differential equation takes the list of variables: dsolve(d(u, t) + 2*d(u, x) == 0, u, [x, t]) = F(x-2*t) by characteristics (also quasilinear u_t + a(u) u_x = 0), the wave equation gives F(x - c t) + G(x + c t), and conditions u(x, 0) == f, u(0, t) == 0 or d(u, x)(0, t) == 0 fix the functions: d'Alembert for the wave equation on a line, separation of variables for heat, wave and Laplace equations on an interval (fixed or insulated ends), as a finite sum of modes or a Fourier series sum(..., n, 1, inf). More cases: an equation quadratic in y' is solved for y' first; x y'' - y' + 4 x^3 y = 0 and its kind get constant coefficients after a new variable; an Euler system [t*d(x, t) == x + y, t*d(y, t) == x - y] is solved with s = log(t); a u_xx + b u_xy + c u_yy = 0 gives F and G along its characteristic lines; and with three or more variables (time last) and conditions, a start that is a sum of modes is followed mode by mode: dsolve(d(u, t) == d(u, x, 2) + d(u, y, 2), u, [x, y, t], [u(x, y, 0) == sin(x)*sin(2*y)]) = exp(-5*t)*sin(x)*sin(2*y).",
        "dsolve(d(y, x) == y*(1 - y/10), y, x, 0, 1)"
    ),
    e!(
        "fit",
        "Statistics",
        "fit(y ~ x1 + x2, d), fit(y ~ x, d, \"logistic\") or fit(y ~ a*exp(b*x), d, {a: 1, b: 0.1})",
        "Fits a model written as a formula: the response on the left of ~, a sum of terms on the right. d is the data, a record of columns as read(\"file.csv\") gives; without it the columns are vectors in the session. A term is a column or any expression in the columns (x^2, log(x), x1*x2); there is an intercept unless the formula ends in - 1 or + 0. Least squares gives the fitted model as an expression, exact when the data are exact; the note has the table of estimates, standard errors, t and p, with R², adjusted R² and the F test. A column of text is a factor, coded as one 0/1 column per level after the first; the answer is then the record of coefficients. \"logistic\" fits P(y = 1) = 1/(1 + e^(−η)) by maximum likelihood for a 0/1 response, with z tests, deviance and AIC. Names on the right that are neither columns nor variables are parameters: the fit is then nonlinear least squares (Levenberg-Marquardt with the exact Jacobian), from 1 for each parameter or from the start values in a record. A name with a start value is always a parameter, even when a variable has that name; a variable named in the formula without one enters as the fixed number it holds, and the note says so. The data can be written in place, fit(y ~ x, {x: [1 2 3], y: [2 4 7]}). With calc = \"eval\" the coefficients come out in digits.",
        "x = [1 2 3 4]; y = [3 5 7 9]; fit(y ~ x)"
    ),
    e!(
        "anova",
        "Statistics",
        "anova(y ~ group, d) or anova(y ~ a + b, d)",
        "Analysis of variance for a linear model written as in fit: one row per term, with its degrees of freedom, sum of squares, mean square, F and p, and a row for the residuals. The sums of squares are sequential (each term after the ones before it), and exact when the data are exact. The answer is a record {term, df, ss, ms, f, p}; the note has the table.",
        "d = {g: [\"a\" \"a\" \"b\" \"b\"], y: [1 2 4 6]}; anova(y ~ g, d)"
    ),
    e!(
        "survival",
        "Statistics",
        "survival(t, event) or survival(t, event, group)",
        "The Kaplan-Meier survival curve from times t and events (1 when the event happened, 0 when the time is censored): at each event time the estimate drops by the factor 1 - events/at risk. The answer is the record {t, s, n, d} of the event times, the survival just after each, the number at risk and the number of events; it is exact when the times are exact. The note has the table with Greenwood's standard errors and the median survival time. With a group for each time it gives one curve per group, and the log-rank test of whether the groups have the same survival (chi2 and p in the record).",
        "survival([3 5 5 8 10 12], [1 1 0 1 0 1])"
    ),
    e!(
        "mean",
        "Statistics",
        "mean(x), median(x), mode(x), var(x), std(x), summary(x), quantile(x, p)",
        "Descriptive statistics of a list of numbers (a row or column). var and std divide by n - 1 (sample variance). summary gives [min, Q1, median, Q3, max]; quantile interpolates linearly between sorted values (p may be a list). Whole numbers and fractions give exact answers.",
        "summary([2 4 4 4 5 5 7 9])"
    ),
    e!(
        "entropy",
        "Statistics",
        "entropy(p), entropy(p, 2), entropy(rho)",
        "The Shannon entropy -sum p*log(p) of probabilities p = [p1 p2 ...], in nats (natural log), or in bits with entropy(p, 2). It is 0 when one outcome is certain and log(n) for n equally likely outcomes. For a square density matrix rho it is the von Neumann entropy -tr(rho*log(rho)), from the eigenvalues of rho.",
        "entropy([1/2 1/4 1/4], 2)"
    ),
    e!(
        "tally",
        "Statistics",
        "tally(x), sort(x), unique(x), numel(x), cumsum(x), diffs(x), vector(L)",
        "tally lists the distinct values (first row) and how often each occurs (second row); sort sorts from low to high, and exact values such as sqrt(2) stay exact (keep the real roots of solve first: sort(r(imag(r) == 0))); unique gives the distinct values in increasing order; numel counts; cumsum gives running totals; diffs gives the differences x(k+1) - x(k) of neighbouring entries, one fewer than x has; vector(L) turns a list of numbers into a row vector. For a column of words (a list of strings) sort and unique go in alphabetical order and tally gives the record {value, count}. Comparisons such as x < 2 or names == \"Gentoo\" work entry by entry, giving 1 or 0, so sum(x < 2) counts.",
        "tally([1 3 3 2 3 1])"
    ),
    e!(
        "isnan",
        "Statistics",
        "isnan(x), dropnan(x), dropnan(table)",
        "Missing values. NaN (not a number) marks a missing value. read turns an empty cell, NA, N/A, NaN or null in a column of numbers into NaN, and its note says how many each column has. isnan gives 1 where a value is NaN and 0 elsewhere, entry by entry, so sum(isnan(x)) counts them. dropnan leaves them out: of a row, column or list it keeps the other entries, of a table (a record of columns, as read gives) the rows where no column is NaN. NaN is equal to nothing, not even itself, and is neither above nor below any number. mean, std, quantile, cov and the other statistics refuse data with NaN and say how many; summary and tally leave them out and say so.",
        "x = [2.5, NaN, 4]; isnan(x)"
    ),
    e!(
        "cov",
        "Statistics",
        "cov(x, y), corr(x, y), linfit(xs, ys) or linfit(xs, ys, x)",
        "Sample covariance, the correlation coefficient r, and the least-squares line a + b x through the points (xs, ys), with r squared in the note.",
        "linfit([1 2 3 4], [2 4 5 8])"
    ),
    e!(
        "seed",
        "Statistics",
        "seed(n); randn(n) or randn(n, m); randint(a, b, n); randbin(n, p, count); randpois(lambda, count)",
        "Random samples: seed(n) makes them repeatable. randn gives standard normal numbers, randint whole numbers from a to b, randbin binomial counts (successes in n trials), randpois Poisson counts. A single count gives a row; two give a matrix.",
        "seed(1); randint(1, 6, 10)"
    ),
    e!(
        "normpdf",
        "Statistics",
        "normpdf(x, mu, sigma), normcdf(x, mu, sigma), norminv(p, mu, sigma); binopdf(k, n, p), binocdf; poisspdf(k, lambda), poisscdf; tpdf(x, df), tcdf, tinv(p, df); chi2pdf(x, df), chi2cdf, chi2inv",
        "Probability distributions: pdf is the density or probability P(X = k), cdf is P(X <= x), inv is the inverse of the cdf. mu = 0 and sigma = 1 when left out. Densities with a symbol for x are formulas you can plot and integrate; binomial and Poisson probabilities are exact for exact inputs. A vector in any argument gives one value per entry: tinv(0.975, [4 9 29]).",
        "binopdf(3, 10, 1/2)"
    ),
    e!(
        "ci",
        "Statistics",
        "ci(data) or ci(data, level); ttest(data, mu0) or ttest(x, y); chi2test(observed, expected) or chi2test(table)",
        "Inference: the t confidence interval for a mean (level 0.95 by default); the two-sided p-value of a one-sample or two-sample (Welch) t-test; the p-value of a chi-square test of fit (expected counts or probabilities) or of independence in a table of counts. The note gives the test statistic and degrees of freedom.",
        "chi2test([18 22 20 25 15], [20 20 20 20 20])"
    ),
    e!(
        "hist",
        "Statistics",
        "hist(data), hist(data, bins), hist(data, [edges]), with a last \"density\"; bar(heights) or bar(xs, heights)",
        "Histogram of a list of numbers (bins equal-width bins, or the given edges); \"density\" scales the area to 1 to compare with a density curve using show. bar(xs, heights) draws bars of the given heights, for example the probabilities of a discrete distribution; bar(xs, heights, width) sets the bar width, to put two sets of bars side by side.",
        "show(hist(randn(1, 1000), 20, \"density\"), plot(normpdf(x), x, -4, 4))"
    ),
    e!(
        "laurent",
        "Complex analysis",
        "laurent(f, z, a, n)",
        "The Laurent series of f around z = a up to (z − a)^n, with all negative powers. The note says whether a is a regular point, a removable singularity, a pole (and its order) or an essential singularity, and gives the residue. Works for rational functions, exp, log, powers and the trigonometric and hyperbolic functions.",
        "laurent(exp(z)/z^3, z, 0, 2)"
    ),
    e!(
        "residue",
        "Complex analysis",
        "residue(f, z, a); poles(f, z)",
        "residue: the coefficient of 1/(z − a) in the Laurent series of f around a, exact. poles: one row [pole, order, residue] for each pole of a rational function. By the residue theorem, the integral of f around a closed curve is 2πi times the sum of the residues inside.",
        "poles(1/(z^4 + 1), z)"
    ),
    e!(
        "cint",
        "Complex analysis",
        "cint(f, z, path, t, t0, t1)",
        "The contour integral of f(z) dz along the path z = path(t), t from t0 to t1, computed numerically: the integral of f(z(t)) z'(t) dt.",
        "cint(1/z, z, exp(i*t), t, 0, 2*pi)"
    ),
    e!(
        "cplot",
        "Complex analysis",
        "cplot(f, z, x0, x1, y0, y1); cmap(f, z, x0, x1, y0, y1)",
        "cplot: domain coloring of f over the rectangle x0 ≤ Re z ≤ x1, y0 ≤ Im z ≤ y1; the hue shows arg f(z), the brightness |f(z)|, so zeros are dark and poles light. cmap: the images under f of the horizontal and vertical grid lines of the rectangle.",
        "cplot((z^2 - 1)/(z^2 + 1), z, -2, 2, -2, 2)"
    ),
    e!(
        "seriessolve",
        "Differential equations",
        "seriessolve(ode, y, x, n) or seriessolve(ode, y, x, n, [y(0), d(y, 0), ...])",
        "Power series solution y = a0 + a1 x + ... + an x^n about the ordinary point x = 0 of a linear equation (polynomial coefficients, or any with a Taylor series). Without start values a0 = y(0) and a1 = y'(0) stay free.",
        "seriessolve(d(y, x, 2) == x*y, y, x, 8)"
    ),
    e!(
        "laplace",
        "Differential equations",
        "laplace(f, t, s) or laplace(f)",
        "Laplace transform F(s) = ∫₀^∞ f(t) e^(-s t) dt from the table and its rules: powers, exponentials, sines and cosines, sinh, cosh, shifts by e^(a t), products with t^n, heaviside(t - a) and dirac(t - a), and derivatives y(t), d(y, t), d(y, t, 2) with y(0) and d(y, 0). Laplace's equation is solved by poisson with f = 0.",
        "laplace(exp(-t)*cos(2*t), t, s)"
    ),
    e!(
        "ilaplace",
        "Differential equations",
        "ilaplace(F, s, t) or ilaplace(F)",
        "Inverse Laplace transform of a rational function of s, by partial fractions, with delays e^(-a s) turned into heaviside(t - a).",
        "ilaplace(1/(s*(s + 1)), s, t)"
    ),
    e!(
        "partfrac",
        "Differential equations",
        "partfrac(f, x)",
        "Partial fraction decomposition of a rational function over the rationals.",
        "partfrac((x + 3)/(x^2 - 1), x)"
    ),
    e!(
        "fourierseries",
        "Differential equations",
        "fourierseries(f, x, L, N) or fourierseries(f, x, L, N, \"sine\") or fourierseries(f, x, L, N, \"cosine\")",
        "Fourier series of f on [-L, L] up to the N-th harmonic: a0/2 + Σ a_n cos(nπx/L) + b_n sin(nπx/L). With \"sine\" or \"cosine\", the half-range series on [0, L]. f may be piecewise with heaviside, sign and abs; the note gives the general a_n and b_n. The Fourier transform is fourier(f, t, w).",
        "fourierseries(sign(x), x, pi, 5)"
    ),
    e!(
        "heaviside",
        "Differential equations",
        "heaviside(x), dirac(x), sign(x)",
        "The unit step (0 for x < 0, 1 for x > 0, 1/2 at 0), the Dirac delta (for integrals and Laplace transforms: ∫ h(x) dirac(x - a) dx = h(a)), and the sign function. Definite integrals split at their jumps; antiderivatives come in Macaulay form, heaviside(x - a)*(x - a)^n. A product with dirac is sifted, h(x)*dirac(x - a) = h(a)*dirac(x - a), and the derivative d(dirac, x - a) obeys h(x)*d(dirac, x - a) = h(a)*d(dirac, x - a) - h'(a)*dirac(x - a). Results keep heaviside(x - a) grouped with powers of (x - a).",
        "int(heaviside(x - 1)*x, x, 0, 3)"
    ),
    e!(
        "assume",
        "Differential equations",
        "assume(a > 0), assume(a < 0), assume(x, real), assume(n, integer), assume(n, integer, positive); forget(a); assumptions",
        "Facts about symbols that limits, integrals and simplification use. A symbol is complex until assumed otherwise, so sqrt(x^2) and log(exp(x)) stay as typed; with assume(x, real) they are abs(x) and x, with x > 0 sqrt(x^2) = x, with x < 0 it is -x. assume(u < 1), or assume(0 < u, u < 1), gives a range, which also decides the sign of a whole expression: with 0 < u < 1 and 0 < v < 1, 1 - u^2 and 1 - u*v are positive, so they come out of a square root and a root of their product splits in two. assume(v < c), against another expression, is kept as the relation c - v > 0. Every argument is its own fact, so assume(a > 0, u < 1, n, integer) sets three. Also e^(-a t) -> 0 as t -> inf when a > 0, sin(n pi) = 0 and cos(n pi) = (-1)^n for an integer n, and abs(f)^2 = f^2 when f is real (assume(x, real), or any sign or integer assumption, makes x real). forget(a) removes them, forget() removes all, assumptions lists them.",
        "assume(a > 0); int(exp(-a*x), x, 0, inf)"
    ),
    e!(
        "implicitplot",
        "Plotting",
        "implicitplot(F, x, x0, x1, y, y0, y1)",
        "Draws the curve F(x, y) = 0, or an equation such as x^2 + y^2 == 1, in the window x0..x1, y0..y1 (equal scales). A list [F1, F2, ...] draws several curves.",
        "implicitplot(x^2/4 + y^2 == 1, x, -3, 3, y, -2, 2)"
    ),
    e!(
        "metric",
        "Differential geometry",
        "metric([x1 x2 ...], ds2), metric([x1 x2 ...], [g11 g12 ...; ...]) or metric.name",
        "A metric with the given coordinates, from its line element ds^2 written with the differentials d<coordinate> (dr^2 + r^2*dphi^2; a cross term 2*h*dt*dx gives g_tx = g_xt = h) or from the matrix of its components g_ab. Coordinates and their differentials stay symbolic even if a variable of that name has a value. It prints as metric([r, phi], dr^2 + r^2*dphi^2), which reads back as the same metric, and the explanation shows ds^2. g[a, b] is one component (counting from 0), ds2(g) the line element, coords(g) the coordinates and nonzero(g) the non-zero components. Ready-made metrics: metric.minkowski, metric.euclidean, metric.polar, metric.spherical, metric.sphere2, metric.sphere3, metric.torus, metric.hyperbolic, metric.schwarzschild, metric.rn (charged black hole, with r_s and r_Q), metric.kerr (rotating black hole, with r_s and a), metric.frw (expanding universe, with a(t) and k), metric.desitter (with H), metric.ads (with L) and metric.rindler (uniform acceleration a).",
        "g = metric([r phi], dr^2 + r^2*dphi^2)"
    ),
    e!(
        "ds2",
        "Differential geometry",
        "ds2(g), coords(g)",
        "The line element ds^2 of a metric, as an expression in the differentials d<coordinate>, and its coordinates as a row.",
        "ds2(metric.sphere2)"
    ),
    e!(
        "nonzero",
        "Differential geometry",
        "nonzero(t) or nonzero(t, independent)",
        "The non-zero components of a tensor (christoffel, riemann, riccitensor, ...) or a metric, one per row: the index names, then the value. [r, phi, phi, -r] is Gamma^r_phi,phi = -r. With independent, only those that the tensor's symmetries do not repeat. [] when every component is zero.",
        "nonzero(christoffel(metric.polar))"
    ),
    e!(
        "inducedmetric",
        "Differential geometry",
        "inducedmetric([x y z], [u v])",
        "The metric induced by flat space on the surface (or curve, or hypersurface) x(u, v), y(u, v), z(u, v): the first fundamental form.",
        "inducedmetric([sin(u)*cos(v) sin(u)*sin(v) cos(u)], [u v])"
    ),
    e!(
        "inverse",
        "Differential geometry",
        "inverse(g)",
        "Inverse metric g^ab.",
        "inverse(metric.polar)"
    ),
    e!(
        "tensor",
        "Differential geometry",
        "tensor(g, \"ud\", components) or tensor(g)",
        "A tensor of the metric g. The letters give one position per index, u for up and d for down: \"u\" is a vector, \"d\" a covector, \"dd\" a two-index tensor. The components are a row for one index, a matrix for two, a list of matrices for three (item a holds the components [a, b, c]), and so on; coordinates stay symbolic. tensor(g) is the metric tensor itself. The curvature commands (riemann, riccitensor, einsteintensor, weyltensor, ...) give tensors too. A tensor prints as this call, which reads back as the same tensor, and the explanation lists its non-zero components. t[a, b] is one component (counting from 0) and nonzero(t) the non-zero ones. Tensors with the same index positions add and subtract, and a number or expression multiplies one; see raise, contract, outer and covd for the rest.",
        "v = tensor(metric.polar, \"u\", [1, 1/r])"
    ),
    e!(
        "raise",
        "Differential geometry",
        "raise(t, k), lower(t, k)",
        "The tensor t with index slot k moved up or down, using the metric (slots count from 0).",
        "lower(tensor(metric.polar, \"u\", [1, 1/r]), 0)"
    ),
    e!(
        "contract",
        "Differential geometry",
        "contract(t, i, j)",
        "The sum over index slots i and j of a tensor, one up and one down (slots count from 0). A tensor with two indices fewer, or an expression when none are left. Contracting the Riemann tensor on slots 0 and 2 gives the Ricci tensor.",
        "contract(riemann(metric.sphere2), 0, 2)"
    ),
    e!(
        "outer",
        "Differential geometry",
        "outer(t, u)",
        "The tensor product of two tensors of the same metric: the indices of t, then those of u.",
        "outer(tensor(metric.polar, \"u\", [1, 0]), tensor(metric.polar, \"d\", [0, r]))"
    ),
    e!(
        "recoord",
        "Differential geometry",
        "recoord(g, [u v], [x y])",
        "The metric g in new coordinates u, v: the last argument gives each old coordinate, in the order of coords(g), as an expression in the new ones.",
        "recoord(metric([x y], dx^2 + dy^2), [r phi], [r*cos(phi), r*sin(phi)])"
    ),
    e!(
        "lie",
        "Differential geometry",
        "lie(v, t)",
        "The Lie derivative of a tensor t (or a metric, or a function) along the vector field v: how t changes when dragged along the flow of v. When lie(v, g) is zero for a metric g, v is a symmetry of the metric (a Killing vector).",
        "nonzero(lie(tensor(metric.sphere2, \"u\", [0 1]), metric.sphere2))"
    ),
    e!(
        "killingeqs",
        "Differential geometry",
        "killingeqs(g)",
        "The Killing equations of a metric, as a row of equations for the unknown components v_<coordinate> of a vector field. Their solutions are the symmetries of the metric.",
        "killingeqs(metric.polar)"
    ),
    e!(
        "conserved",
        "Differential geometry",
        "conserved(g), conserved(g, v) or conserved(g, v, s)",
        "Quantities that stay constant along every geodesic. conserved(g) gives one for each coordinate the metric does not depend on (energy and angular momentum for Schwarzschild); conserved(g, v) gives g_ab v^a dx^b/ds for a symmetry v, and is an error when lie(v, g) is not zero. Velocities are written d(x, s), as in geodesics.",
        "conserved(metric.schwarzschild)"
    ),
    e!(
        "fluid",
        "Differential geometry",
        "fluid(g, rho, p) or fluid(g, rho, p, u)",
        "The stress-energy tensor of a perfect fluid with energy density rho and pressure p, T_ab = (rho + p) u_a u_b + p g_ab. Without u the fluid is at rest in the coordinates; u is a unit vector in time. For a metric with signature +--- the last term changes sign.",
        "nonzero(fluid(metric.minkowski, rho, p))"
    ),
    e!(
        "emtensor",
        "Differential geometry",
        "emtensor(F)",
        "The stress-energy tensor of an electromagnetic field F (two indices), T_ab = F_ac F_b^c - g_ab F_cd F^cd / 4, in units where the energy density is (E^2 + B^2)/2. F = ext(A) for a potential A.",
        "nonzero(emtensor(ext(tensor(metric.minkowski, \"d\", [-E*x, 0, 0, 0]))))"
    ),
    e!(
        "fieldeqs",
        "Differential geometry",
        "fieldeqs(g), fieldeqs(g, T) or fieldeqs(g, T, Lambda)",
        "Einstein's field equations for the metric g with source T and cosmological constant Lambda, G^a_b + Lambda delta^a_b == 8 pi T^a_b (one index up, units with G = c = 1), as a row of the equations that do not already hold. [] means the metric solves them; unknown functions in the metric, such as a(t), give differential equations for them. Use 0 for T when there is no matter.",
        "fieldeqs(metric.frw, fluid(metric.frw, rho(t), p(t)))"
    ),
    e!(
        "secondform",
        "Differential geometry",
        "secondform([x y z], [u v]), meancurvature([x y z], [u v]), principal([x y z], [u v])",
        "For the surface x(u, v), y(u, v), z(u, v) in space: the second fundamental form as a matrix (with the unit normal along X_u x X_v), the mean curvature H, and the two principal curvatures. Their product is gausscurvature(inducedmetric(...)); a minimal surface has H = 0.",
        "principal([u*cos(v) u*sin(v) v], [u v])"
    ),
    e!(
        "extrinsic",
        "Differential geometry",
        "extrinsic(g, f) or extrinsic(g, f, -1)",
        "The extrinsic curvature K_ab of the surface f = constant in the metric g: the change of its unit normal along the surface, as a tensor of g. The normal points along the gradient of f; a last argument 1 or -1 says whether it is a direction of space or of time when that cannot be read from the metric.",
        "nonzero(extrinsic(metric.spherical, r))"
    ),
    e!(
        "wedge",
        "Differential geometry",
        "wedge(a, b)",
        "The wedge product of two differential forms. A form is a tensor with every index down that changes sign when two indices are swapped; a covector is a 1-form.",
        "nonzero(wedge(tensor(metric.euclidean, \"d\", [1 0 0]), tensor(metric.euclidean, \"d\", [0 1 0])))"
    ),
    e!(
        "ext",
        "Differential geometry",
        "ext(a) or ext(f, g)",
        "The exterior derivative of a form: one more index, in slot 0. ext(f, g) is the gradient covector of a function f on the metric g. ext(ext(a)) is always zero, and ext(A) is the field tensor of a potential A.",
        "ext(x*y, metric.euclidean)"
    ),
    e!(
        "hodge",
        "Differential geometry",
        "hodge(a) or hodge(f, g)",
        "The Hodge dual of a form with p indices: a form with n - p indices (a function when p = n). hodge(1, g) is the volume form of the metric g.",
        "hodge(wedge(tensor(metric.euclidean, \"d\", [1 0 0]), tensor(metric.euclidean, \"d\", [0 1 0])))"
    ),
    e!(
        "tetrad",
        "Differential geometry",
        "tetrad(g), spinconnection(g)",
        "An orthonormal frame for the metric: row a of the matrix is the frame covector e^a, and g = e.' * eta * e with eta a diagonal of signs (shown in the explanation). spinconnection(g) is the connection of that frame, one matrix omega^a_b per coordinate.",
        "tetrad(metric.schwarzschild)"
    ),
    e!(
        "invariants",
        "Differential geometry",
        "invariants(g)",
        "The curvature scalars of a metric as a record: ricciscalar (R), ricci2 (R_ab R^ab), kretschmann (R_abcd R^abcd) and weyl2 (C_abcd C^abcd). They are the same in every coordinate system, so two metrics with different values are different spaces.",
        "invariants(metric.schwarzschild)"
    ),
    e!(
        "petrov",
        "Differential geometry",
        "petrov(g)",
        "The Petrov type of a four-dimensional spacetime, \"O\", \"N\", \"III\", \"D\", \"II\" or \"I\", from its Weyl tensor. O is conformally flat, D is the type of the Schwarzschild and Kerr black holes, N of a plane gravitational wave, and I is the general case. A type other than I is found by showing that certain expressions are zero, so the answer is I when the engine cannot simplify them to zero.",
        "petrov(metric.schwarzschild)"
    ),
    e!(
        "symmetrize",
        "Differential geometry",
        "symmetrize(t, i, j), antisymmetrize(t, i, j)",
        "The symmetric or antisymmetric part of a tensor in index slots i and j (both up or both down).",
        "antisymmetrize(tensor(metric.polar, \"dd\", [0 r; 0 0]), 0, 1)"
    ),
    e!(
        "covd",
        "Differential geometry",
        "covd(t), div(t), grad(f, g), laplacian(f, g)",
        "The covariant derivative of a tensor: a tensor with one more lower index, in the last slot. div(t) contracts that new index with slot 0, which must be up. For a function f, grad(f, g) is its gradient as a vector in the metric g, and laplacian(f, g) the Laplace-Beltrami operator. The covariant derivative of the metric is zero, and so is the divergence of the Einstein tensor.",
        "covd(tensor(metric.polar, \"u\", [1, 1/r]))"
    ),
    e!(
        "christoffel",
        "Differential geometry",
        "christoffel(g), christoffelfirst(g)",
        "Christoffel symbols of the second kind Gamma^a_bc (christoffelsecond is the same), or of the first kind Gamma_abc. The result is a list of matrices: item a is the matrix of Gamma^a_bc in b and c. christoffel(g)[a, b, c] picks one component (counting from 0), and the explanation lists the non-zero ones by name.",
        "christoffel(metric.sphere2)"
    ),
    e!(
        "riemannsecond",
        "Differential geometry",
        "riemannsecond(g), riemannfirst(g)",
        "Riemann curvature tensor R^a_bcd (second) or R_abcd (first): a list of lists of matrices, item a, b being the matrix of R^a_bcd in c and d. riemann(g)[a, b, c, d] picks one component, and the explanation lists the non-zero ones.",
        "riemannsecond(metric.sphere2)"
    ),
    e!(
        "riccitensor",
        "Differential geometry",
        "riccitensor(g), ricciscalar(g)",
        "Ricci tensor R_ab, as a matrix (riccitensor(g)[a, b] picks one component; the explanation lists the non-zero ones), and Ricci scalar R.",
        "ricciscalar(metric.sphere2)"
    ),
    e!(
        "einsteintensor",
        "Differential geometry",
        "einsteintensor(g), einsteinscalar(g)",
        "Einstein tensor G_ab = R_ab - R g_ab / 2, as a matrix, and its trace.",
        "einsteintensor(metric.schwarzschild)"
    ),
    e!(
        "weyltensor",
        "Differential geometry",
        "weyltensor(g), schoutentensor(g)",
        "Weyl conformal tensor C_abcd and Schouten tensor P_ab (3 or more dimensions).",
        "weyltensor(metric.sphere3)"
    ),
    e!(
        "cottontensor",
        "Differential geometry",
        "cottontensor(g)",
        "Cotton tensor C_abc = ∇_c P_ab - ∇_b P_ac, the covariant derivative of the Schouten tensor P antisymmetrized in its last two indices (3 or more dimensions). In 3 dimensions, where the Weyl tensor is always zero, a metric is conformally flat exactly when its Cotton tensor is zero.",
        "cottontensor(metric([x y z], dx^2 + (1 + x^2)*dy^2 - 2*x*dy*dz + dz^2))"
    ),
    e!(
        "gausscurvature",
        "Differential geometry",
        "gausscurvature(g)",
        "Gaussian curvature of a 2D metric.",
        "gausscurvature(metric.sphere2)"
    ),
    e!(
        "kretschmann",
        "Differential geometry",
        "kretschmann(g)",
        "Kretschmann scalar R_abcd R^abcd.",
        "kretschmann(metric.schwarzschild)"
    ),
    e!(
        "geodesics",
        "Differential geometry",
        "geodesics(g) or geodesics(g, s)",
        "The geodesic equations of a metric as a row of equations d(x, s, 2) == ..., one per coordinate, with s the curve parameter (s unless another name is given). geodesics(g)[a] is the equation of coordinate a (counting from 0).",
        "geodesics(metric.sphere2)"
    ),
    e!(
        "geodesic",
        "Differential geometry",
        "geodesic(g, x0, v0, s1 (, [X Y (Z)] (, steps)))",
        "Integrates geodesics from position x0 with velocity v0 (one row per geodesic) up to parameter s1 and plots them, mapped through X, Y (, Z), expressions in the coordinates. Other variables in the metric need values first.",
        "geodesic(metric.sphere2, [pi/2 0], [1 1], 6, [sin(theta)*cos(phi) sin(theta)*sin(phi) cos(theta)])"
    ),
    e!(
        "discover",
        "Discovery",
        "discover(data, [x y]) or discover(data, [x y], [term1 term2 ...]) (, sigma)",
        "Searches for the simplest formula that explains the last variable from the others (symbolic regression). (1) data: a matrix with one row per observation and one column per variable; (2) the names of the columns, in order; the quantity to explain comes last, or is the one written as a derivative: [t d(x, t, 2)] explains the second derivative of x, estimated from neighbouring rows (the first column is then the independent variable). (3) optionally a row of candidate terms; discover then looks for the fewest terms whose weighted sum fits (the SINDy idea). Without terms it tries power laws with simple exponents (y = C*x^(3/2)) and short sums of powers of the inputs. (4) optionally one uncertainty per row: the fit then weighs each row by 1/sigma^2 and reports chi2/dof. The result lists candidates from simple to complex with their misfit (relative error, or chi2/dof with uncertainties) and marks the best one: the simplest formula that predicts each row from the others (leave-one-out) at most twice as badly as any, with at least two rows per fitted constant (with uncertainties: the simplest whose chi2/dof is close to the lowest). Constants close to simple numbers such as 1, 3/2 or 4*pi^2 are recognised. When the data is a sequence, rows [n a(n)] with whole numbers n in steps of 1 and exact values, and none of these formulas is exact, discover looks for an exact recurrence with polynomial coefficients in n, such as a(n+2) == a(n) + a(n+1), that holds for all the terms with several to spare, and gives its solution as well when it is short; long recurrences need many terms (50 or more). d[k] picks candidate k, best(d) the best one. ogf gives the generating function of a sequence.",
        "discover([1 1; 2 2.83; 3 5.2; 4 8], [a T])"
    ),
    e!(
        "check",
        "Discovery",
        "check(law, data, [x y]) or check(law, data, [x y], sigma)",
        "Tests a formula for the last variable against observations. Names in the law that are not columns are constants to fit (k in k/p^2): they are fitted by least squares and reported with their uncertainty. The result shows each row's observed and predicted value and the difference; with uncertainties (one per row) the difference is in standard deviations and the law is called consistent when chi2/dof <= 3 and every point is within 3 sigma. Give a row of laws, [k/p, k/p^2], to compare several, or the result of discover to test its best formula on new data: check(d, newdata). A law that is a recurrence, check(a(n+2) == a(n) + a(n+1), data, [n a]), is tested exactly: each term is predicted from the ones before it.",
        "check(a^(3/2), [1 1; 4 8; 9 27], [a T])"
    ),
    e!(
        "best",
        "Discovery",
        "best(d)",
        "The formula discover marked as best, as an expression you can use further.",
        "best(discover([1 1; 2 4; 3 9], [x y]))"
    ),
    e!(
        "scatter",
        "Plotting",
        "scatter(data, [x y]) or scatter(data, [names...], [X Y]) (, sigma)",
        "Plots observations as points. data has one row per observation; the names label its columns. With two columns the first goes across and the second up; otherwise give [X Y], two expressions in the column names, such as [log(a) log(T)] for a log-log plot. A last argument with one uncertainty per row (for the last column) draws error bars. Combine with show(scatter(...), plot(...)) to draw a fitted curve through the data.",
        "scatter([1 1; 2 4; 3 9], [x y])"
    ),
    e!(
        "odedata",
        "Calculus",
        "odedata(rhs, unknowns, t, start, t0, t1, n)",
        "Like odesolve, but returns the whole solution as a table with n+1 rows [t y1 y2 ...], evenly spaced from t0 to t1, ready for scatter, lineplot or discover. Takes delay equations like odesolve.",
        "odedata([v, -x], [x v], t, [1 0], 0, 6, 60)"
    ),
    e!(
        "crossings",
        "Differential equations",
        "crossings(rhs, unknowns, t, start, t0, t1, g) or with a last argument n (stop after n crossings)",
        "Solves dy/dt = rhs like odesolve and returns the states where g, an expression in t and the unknowns, crosses zero going up: one row [t y1 y2 ...] per crossing, each located to about 13 digits by bisection on an accurate Runge-Kutta step (crossings are looked for every 0.02 units of t). With g = y1 the rows are a Poincaré section; with g = abs(y2) - pi the first row tells when a pendulum first goes over the top. No crossing gives the empty matrix [].",
        "crossings([v, -x], [x v], t, [1 0], 0, 20, x)"
    ),
    e!(
        "lyapunov",
        "Differential equations",
        "lyapunov(rhs, unknowns, t, start, t0, t1) or with a last argument steps",
        "The largest Lyapunov exponent of dy/dt = rhs along the solution from start: the rate at which two nearby solutions drift apart, like e^(λ t). The solution and a small displacement, moved along by the exact Jacobian of rhs, are integrated together, and the displacement is scaled back to length 1 after every step while the logarithms of its growth are added up. Positive means chaos; about zero or negative means regular motion. The note gives the doubling time of an error and the estimate over the first half of the time, to show whether it has settled.",
        "lyapunov([10*(y - x), x*(28 - z) - y, x*y - 8/3*z], [x y z], t, [1 1 1], 0, 50)"
    ),
    e!(
        "transform",
        "Matrices",
        "transform(data, [names], [expr1 expr2 ...])",
        "Makes a new table from a data table: the names label the columns of data, and each expression (in those names) gives one column of the result, computed row by row. Use it to change units, take logarithms or compute 1/r.",
        "transform([1 2; 2 4], [x y], [x 1/y])"
    ),
    e!(
        "indexing",
        "Matrices",
        "A(k), A(i, j), v(2:4), A(:, j), A(i, :), A(1:2, 2:3), v(end-1:end), v([1 3])",
        "Picks from a vector, matrix, list or string, counting from 1: A(k) is entry k of a vector (row or column) or row k of a matrix, A(i, j) the entry in row i, column j. A position can be a range or a vector of positions, which picks several: v(2:4) is a part of v, A(:, j) column j (a lone : takes every position), A(i, :) row i, A(1:2, 2:3) a block. end is the last position. A vector of true/false values of full length keeps the true positions; find(v > 2) turns an entry-by-entry comparison into positions.",
        "v = [3 5 7 9]; v(2:end)"
    ),
    e!(
        "rows",
        "Matrices",
        "rows(A), cols(A), length(v)",
        "The number of rows or columns of a table; length is the number of entries of a list (the larger of the two).",
        "rows(generate([2 3 1]))"
    ),
    e!(
        "all",
        "Matrices",
        "all(v), any(v), setdiff(a, b), intersect(a, b), union(a, b)",
        "all is true when every entry of v is true (or not 0), any when at least one is: all(A*x <= b) checks every constraint. setdiff keeps the entries of a that are not in b, intersect the entries in both, union the entries in either, each entry once (numbers sorted): setdiff(1:6, fixed) gives the free positions.",
        "setdiff(1:6, [2 5])"
    ),
    e!(
        "rref",
        "Matrices",
        "rref(A), rank(A), null(A)",
        "Row reduction: rref is the reduced row echelon form, rank the number of independent rows, null a basis of the solutions of A*x = 0 (one vector per column; empty when x = 0 is the only solution). For a matrix over a finite field (F = gf(2); rank(F(A))) the elimination is done in that field.",
        "rref([1 2 3; 4 5 6; 7 8 9])"
    ),
    e!(
        "eigvec",
        "Matrices",
        "eigvec(A), eigvec(K, M), [V, D] = eig(A)",
        "Eigenvectors, one per column, for exact eigenvalues. [V, D] = eig(A) gives the eigenvectors V and the diagonal matrix D of eigenvalues, so that A = V*D*inv(V). eigvec(K, M) gives the modes of K v = λ M v in the order of eig(K, M); computed numerically they are scaled so that v^T M v = 1.",
        "[V, D] = eig([2 1; 1 2])"
    ),
    e!(
        "orbitdata",
        "Calculus",
        "orbitdata(rule, x, x0, r, r0, r1, nr, skip, keep)",
        "For nr+1 values of the parameter r from r0 to r1: iterate x -> rule (an expression in x and r) from x0, throw away the first skip values and keep the next keep values. Returns rows [r x] for scatter: a bifurcation diagram. Computed with decimals.",
        "scatter(orbitdata(r*x*(1-x), x, 0.5, r, 2.8, 4, 200, 500, 25), [r x])"
    ),
    e!(
        "mandelbrot",
        "Plotting",
        "mandelbrot(re0, re1, im0, im1, n), julia(c, re0, re1, im0, im1, n)",
        "The points of a grid n points wide whose orbit under z -> z^2 + c stays within |z| <= 2 for 200 steps, as rows [re im] for scatter. mandelbrot varies c (starting from z = 0); julia fixes c and varies the start z.",
        "scatter(mandelbrot(-2.2, 0.8, -1.2, 1.2, 180), [re im])"
    ),
    e!(
        "column",
        "Matrices",
        "column(A, k)",
        "Column k of a matrix (counting from 1), as a column vector.",
        "column([1 2; 3 4], 2)"
    ),
    e!(
        "grad",
        "Multivariable calculus",
        "grad(f, [x y z]) or grad(f, [r theta phi], \"spherical\")",
        "Gradient: the row of partial derivatives, pointing where f increases fastest. Coordinate systems: \"cartesian\" (default), \"polar\" [r theta], \"cylindrical\" [r theta z], \"spherical\" [r theta phi] with theta measured from the z axis; the components are then along the unit vectors.",
        "grad(x^2*y, [x y])"
    ),
    e!(
        "div",
        "Multivariable calculus",
        "div([P Q R], [x y z]) or div(F, [r theta phi], \"spherical\")",
        "Divergence of a vector field: the net outflow per unit volume, dP/dx + dQ/dy + dR/dz in Cartesian coordinates. Same coordinate systems as grad.",
        "div([x*y, y*z, z*x], [x y z])"
    ),
    e!(
        "curl",
        "Multivariable calculus",
        "curl([P Q R], [x y z]) or curl([P Q], [x y])",
        "Curl of a vector field: the row [dR/dy - dQ/dz, dP/dz - dR/dx, dQ/dx - dP/dy] in 3D, the number dQ/dx - dP/dy in the plane. Same coordinate systems as grad.",
        "curl([-y, x, 0], [x y z])"
    ),
    e!(
        "laplacian",
        "Multivariable calculus",
        "laplacian(f, [x y z]) or laplacian(f, [r theta phi], \"spherical\")",
        "The Laplacian div(grad f): the sum of the second partial derivatives in Cartesian coordinates.",
        "laplacian(1/r, [r theta phi], \"spherical\")"
    ),
    e!(
        "jacobian",
        "Multivariable calculus",
        "jacobian([f g], [x y])",
        "Jacobian matrix: row i holds the partial derivatives of the i-th function. Its determinant is the area scale factor of a change of variables.",
        "jacobian([r*cos(t), r*sin(t)], [r t])"
    ),
    e!(
        "hessian",
        "Multivariable calculus",
        "hessian(f, [x y])",
        "Hessian matrix of second partial derivatives.",
        "hessian(x^3 - 3*x*y + y^3, [x y])"
    ),
    e!(
        "potential",
        "Multivariable calculus",
        "potential([P Q R], [x y z])",
        "A function phi with grad(phi) = F, or [] when the field is not conservative (its curl is not zero).",
        "potential([2*x*y, x^2 + 3*y^2], [x y])"
    ),
    e!(
        "lineint",
        "Multivariable calculus",
        "lineint(F, [x y], [x(t) y(t)], t, a, b)",
        "Line integral along the path r(t), a <= t <= b. For a vector field F: the work, the integral of F(r(t)) . r'(t) dt. For a scalar f: the integral of f ds with ds = |r'(t)| dt (f = 1 gives the length).",
        "lineint([-y, x], [x y], [cos(t), sin(t)], t, 0, 2*pi)"
    ),
    e!(
        "flux",
        "Multivariable calculus",
        "flux(F, [x y z], [x(u,v) y(u,v) z(u,v)], u, a, b, v, c, d), surfint(f, ...)",
        "Flux of a vector field through a parametrized surface, the double integral of F . (r_u x r_v) du dv; surfint integrates a scalar f dS (f = 1 gives the area).",
        "flux([x, y, z], [x y z], [sin(u)*cos(v), sin(u)*sin(v), cos(u)], u, 0, pi, v, 0, 2*pi)"
    ),
    e!(
        "critical",
        "Multivariable calculus",
        "critical(f, [x y])",
        "Critical points: the real solutions of grad f = 0, one per row (exact for polynomial systems). The explanation classifies each with the second-derivative test.",
        "critical(x^3 - 3*x*y + y^3, [x y])"
    ),
    e!(
        "classify",
        "Multivariable calculus",
        "classify(f, [x y], [x0 y0])",
        "Second-derivative test at a point: \"min\", \"max\", \"saddle\" or \"inconclusive\", from the signs of the Hessian's eigenvalues.",
        "classify(x^2 - y^2, [x y], [0 0])"
    ),
    e!(
        "minimize",
        "Multivariable calculus",
        "minimize(f, x, a, b), minimize(f, [x y]), minimize(f, [x y], [x0 y0]), minimize(f, [x y], [constraints]), minimize(f, [x y], [constraints], [x0 y0]); maximize the same",
        "Where f is smallest: on an interval by the closed interval method (exact); in several variables the best local minimum among the critical points; or numerically (BFGS) from a starting point. An f that only gives numbers once its variables are numbers (a function that runs a simulation or a loop) is searched from the starting point using its values alone (the Nelder–Mead simplex method). With constraints, a list of relations such as [x + y <= 4, x >= 0, x == 2*y] (chains like 0 <= x <= 1 work too; a relation between vectors, such as A*x <= b or x >= 0, holds entry by entry; the constraints can be kept in a name, cons = [A*x <= b; x >= 0], and the variables can be a name holding a vector or matrix of names, x = [x1; x2; x3], with an answer of the same shape for a matrix): a linear f with linear constraints is a linear program, solved exactly by the simplex method; a quadratic f with linear constraints is a quadratic program, solved exactly from the optimality (KKT) conditions, and its answer is the global minimum when f is convex or the region is bounded; anything else is searched numerically (augmented Lagrangian) from the given start, or from a spread of starts. [] means no solution: the constraints contradict each other, or f has no minimum on the region. maximize works the same way.",
        "minimize(x^3 - 3*x, x, -3, 2)"
    ),
    e!(
        "interp",
        "Numerical methods",
        "interp(xs, ys, t) or interp(xs, ys, t, method), method \"linear\" (default), \"nearest\", \"spline\" or \"monotone\"",
        "Interpolates the data points (xs, ys) at t, a number or a matrix of numbers (the result has its shape). \"linear\" joins neighbouring points by straight lines, \"nearest\" takes the y of the closest data x, \"spline\" uses the natural cubic spline and \"monotone\" a shape-preserving cubic that never overshoots the data. The xs need not be sorted but must differ; t must lie between the smallest and largest x. Exact data give exact values.",
        "interp([0 1 2], [0 1 4], 3/2)"
    ),
    e!(
        "spline",
        "Numerical methods",
        "spline(xs, ys), spline(xs, ys, var), spline(xs, ys, t); a last \"natural\" (default), \"notaknot\" or \"monotone\" picks the kind",
        "The cubic spline through the data points: one cubic between each pair of neighbouring x values, joined so that value, slope and curvature match. Without t it returns one row per piece, [from, to, p(x)], with p a polynomial in x (or in var); with t, the values there. \"natural\" has curvature 0 at both ends; \"notaknot\" makes the first two and the last two pieces one cubic each, so data from a cubic come back exactly; \"monotone\" keeps the shape of the data (no overshoot) at the cost of continuous curvature. Exact data give exact pieces.",
        "spline([0 1 2], [0 1 0])"
    ),
    e!(
        "polyfit",
        "Numerical methods",
        "polyfit(xs, ys, n) or polyfit(xs, ys, n, var)",
        "The least-squares polynomial of degree n in x (or var): of all polynomials of that degree, the one with the smallest sum of squared vertical distances to the data points. With n + 1 points it passes through all of them. Exact data give exact coefficients; decimals give decimals. The note gives the residual sum of squares and r².",
        "polyfit([0 1 2 3], [1 3 7 13], 2)"
    ),
    e!(
        "trapz",
        "Numerical methods",
        "trapz(ys) or trapz(xs, ys)",
        "The trapezoid rule on data: the area under the straight lines joining the points (xs, ys), with xs = 0, 1, 2, ... when only ys are given. For a formula, integrate or nintegrate is more accurate.",
        "trapz([0 1 2], [0 1 4])"
    ),
    e!(
        "lagrange",
        "Multivariable calculus",
        "lagrange(f, g, [x y]) or lagrange(f, [g1 g2], [x y z])",
        "Lagrange multipliers: the points where grad f = lambda grad g on the constraint g = 0 (an equation g1 == g2 works too), one per row. The explanation gives lambda and f at each point.",
        "lagrange(x*y, x^2 + y^2 == 2, [x y])"
    ),
    e!(
        "contour",
        "Plotting",
        "contour(f, x, from, to, y, from, to) or contour(f, x, a, b, y, c, d, levels)",
        "Level curves of f(x, y), colored from blue (low) to red (high); a single level is drawn in dark ink. levels is a count (12) or a list of values ([0 1 4 9]). Combine with other plots using show.",
        "contour(x^2 - y^2, x, -2, 2, y, -2, 2)"
    ),
    e!(
        "heatmap",
        "Plotting",
        "heatmap(M) or heatmap(M, x0, x1, y0, y1)",
        "Draws a matrix of numbers as colored cells, blue for the smallest up to red for the largest; a cell without a number is grey. Row 1 is at the bottom (at y0) and the last row at the top (at y1), column 1 at x0 and the last column at x1, so M(i, j) computed at y = y_i and x = x_j lands where it belongs. Without the ranges, cells are numbered from 1. For maps over a grid of starting values or parameters.",
        "heatmap([1, 2, 3; 4, 5, 6; 7, 8, 9])"
    ),
    e!(
        "fieldplot",
        "Plotting",
        "fieldplot([P Q], x, from, to, y, from, to) or with a last argument n (arrows per side, default 15)",
        "Arrows of a vector field in the plane; lengths relative to the longest arrow. A last argument \"unit\" draws every arrow with one length, showing direction only, which keeps fields that are much stronger in some places readable. vectorfield is the same.",
        "fieldplot([-y, x], x, -2, 2, y, -2, 2)"
    ),
    e!(
        "fieldlines",
        "Plotting",
        "fieldlines([P Q], x, from, to, y, from, to), fieldlines([P Q], x, from, to, y, from, to, starts)",
        "Field lines of a vector field in the plane: curves that follow the field, traced both ways from each start point until they leave the window or reach a source or sink (where the field turns around, as at a point charge). starts is a matrix with one start point [x y] per row, or a number n for an n by n grid of starts (default 6).",
        "fieldlines([x, y]/(x^2 + y^2), x, -2, 2, y, -2, 2, [0.3 0; 0 0.3; -0.3 0; 0 -0.3])"
    ),
    e!(
        "gamma",
        "Special functions",
        "gamma(x), beta(a, b), digamma(x), polygamma(n, x)",
        "The gamma function, the integral of t^(x-1) e^(-t) from 0 to inf: gamma(n) = (n-1)!, gamma(1/2) = sqrt(pi), exact at whole and half-whole numbers. beta(a, b) = gamma(a) gamma(b) / gamma(a+b); digamma is the derivative of log(gamma(x)), polygamma(n, x) its n-th derivative; at rational x they are exact where the value is elementary: digamma(1) = -eulergamma, digamma(1/2) = -eulergamma - 2*log(2), polygamma(1, 1) = pi^2/6, polygamma(1, 1/4) = pi^2 + 8*catalan. The constants eulergamma (0.5772...) and catalan (0.9159...) are built in.",
        "gamma(7/2)"
    ),
    e!(
        "harmonic",
        "Special functions",
        "harmonic(n), harmonic(n, r)",
        "The harmonic number 1 + 1/2 + ... + 1/n, and harmonic(n, r) = 1 + 1/2^r + ... + 1/n^r. A fraction for whole n; for other n, harmonic(x) = digamma(x + 1) + eulergamma, so harmonic(1/2) = 2 - 2*log(2). sum(1/k, k, 1, n) gives harmonic(n); as n grows, harmonic(n) is about log(n) + eulergamma.",
        "harmonic(4)"
    ),
    e!(
        "rootsum",
        "Calculus",
        "rootsum(p, t, f), rootsum([f1, f2, ...], [x1, x2, ...], h)",
        "The sum of f over the roots t of the polynomial p in t, each root as often as it repeats. Written out when the roots have a closed form, or when f is a polynomial or a fraction of polynomials in t (the sum then comes from the coefficients of p, without the roots); kept as rootsum(...) otherwise, as in rational integrals whose denominator has roots with no radical form. d(...) differentiates it term by term; eval gives its number. With lists, h summed over the common roots of a system of polynomial equations (as many as unknowns): linear equations are solved and substituted, otherwise (rational coefficients) the trace of multiplication by h modulo a Gröbner basis.",
        "integrate(1/(x^5 + x + 3), x)"
    ),
    e!(
        "erf",
        "Special functions",
        "erf(x), erfc(x), erfi(x)",
        "Error function, 2/sqrt(pi) times the integral of e^(-t^2) from 0 to x; erfc = 1 - erf; erfi(x) = -i erf(ix). Integrals of e^(polynomial of degree 2) come out with them.",
        "integrate(exp(-x^2), x, 0, inf)"
    ),
    e!(
        "expint",
        "Special functions",
        "expint(x), logint(x), sinint(x), cosint(x), sinhint(x), coshint(x)",
        "Exponential and logarithmic integrals: expint(x) is the integral of e^t/t from -inf to x (principal value), logint(x) = expint(log(x)) is the integral of 1/log(t) from 0 to x. sinint(x) is the integral of sin(t)/t from 0 to x, cosint(x) = eulergamma + log(x) + the integral of (cos(t) - 1)/t from 0 to x; sinhint and coshint are the same with sinh and cosh. Antiderivatives such as integrate(exp(x)/x, x) and integrate(sin(x)/x, x) come out with them, and sinint(inf) = pi/2.",
        "integrate(sin(x)/x, x)"
    ),
    e!(
        "fresnels",
        "Special functions",
        "fresnels(x), fresnelc(x)",
        "Fresnel integrals: fresnels(x) is the integral of sin(pi*t^2/2) and fresnelc(x) of cos(pi*t^2/2) from 0 to x. Both tend to 1/2 as x grows; integrate(sin(x^2), x) comes out with fresnels.",
        "integrate(sin(x^2), x)"
    ),
    e!(
        "zeta",
        "Special functions",
        "zeta(s)",
        "Riemann zeta function, the sum of 1/k^s for s > 1, continued to all s except 1. Exact at even numbers (zeta(2) = pi^2/6) and at 0 and negative whole numbers (zeta(-1) = -1/12). eval(zeta(n), digits) gives many digits at whole numbers n >= 2 (eval(zeta(3), 30)).",
        "zeta(4)"
    ),
    e!(
        "convert",
        "Units",
        "convert(q, unit), convert(q)",
        "Converts a quantity to other units of the same dimension: convert(100 km/h, m/s), convert(2 kg*3 m/s^2, N). The target is written as units (km/h, J/(kg*K)) or as a string. Without a target, SI base units (m, kg, s, A, K, mol). An exact value that is not a whole number comes out as a decimal.",
        "convert(60 mph, km/h)"
    ),
    e!(
        "value",
        "Units",
        "value(q), value(q, unit)",
        "The number of a quantity without its units: in SI base units (value(3 km) is 3000), or in the units given (value(3 km, mi)). Use it to plot or compute with plain numbers: value(v, m/s). Works entry by entry on a matrix.",
        "value(100 km/h, m/s)"
    ),
    e!(
        "unit",
        "Units",
        "unit(x, \"m/s\")",
        "x with units: unit(3, \"m/s\") is 3 m/s. A number, a matrix or parentheses followed by a unit name (3 m/s, [1 2] m, (a + b) kg) means the same; quantities multiply, divide, add (in the units of the first term) and compare, and adding different dimensions is an error.",
        "unit(5, \"J/(kg*K)\")"
    ),
    e!(
        "dimension",
        "Units",
        "dimension(q)",
        "The dimension of a quantity in words: dimension(3 m/s) is \"length/time\".",
        "dimension(const.G)"
    ),
    e!(
        "const",
        "Units",
        "const.c, const.G, ...",
        "Physical constants with units (CODATA 2022): c (speed of light), G (gravitation), g (standard gravity), h, hbar (Planck), k or kB (Boltzmann), NA (Avogadro), R (gas constant), e (elementary charge), me, mp (electron and proton mass), eps0, mu0 (vacuum), sigma (Stefan-Boltzmann), Mearth, Rearth, Msun, Rsun, Mmoon. const.G = 1 changes that one constant and keeps the others.",
        "const.hbar*const.c"
    ),
    e!(
        "fft",
        "Signals",
        "fft(x), ifft(X)",
        "The discrete Fourier transform of a row or column of numbers: X_k = sum of x_n e^(-2 pi i k n/N), for k = 0, ..., N - 1 (fast for N a power of 2). ifft inverts it. For samples dt apart, entry k is the frequency k/(N dt) (freqs gives them all); abs(fft(x)) is the spectrum.",
        "fft([1 0 -1 0])"
    ),
    e!(
        "sound",
        "Signals",
        "sound(f, t, from, to)",
        "The wave f(t) as sound, with t in seconds: sin(2*pi*440*t) is a pure tone of 440 hertz. A value of 1 is full volume; a wave that goes beyond -1 to 1 is scaled to fit, and the note says so. A sound is a value, like a plot: in the browser and in a notebook it shows a play button, and save(s, \"tone.wav\") writes it to a file. It has 44100 samples per second, one channel, at most 60 seconds, and fades in and out over 5 thousandths of a second so that it does not click. Frequencies above 22050 hertz cannot be heard rightly: they come out as lower ones.",
        "sound(sin(2*pi*440*t), t, 0, 2)"
    ),
    e!(
        "tones",
        "Signals",
        "tones(frequencies, lengths)",
        "Plays pure tones one after another: the frequencies in hertz and the length of each in seconds, or one length for all. A frequency of 0 is a rest. The result is a sound, as sound gives.",
        "tones([440 550 660], [1/2 1/2 1])"
    ),
    e!(
        "dfilter",
        "Signals",
        "dfilter(b, a, x)",
        "Runs a digital filter over the samples x: the output y of the difference equation a(1) y(n) + a(2) y(n-1) + ... = b(1) x(n) + b(2) x(n-1) + ..., with x and y zero before the first sample. a = 1 gives a FIR filter (a weighted moving sum); a longer a feeds back earlier outputs (IIR). Its transfer function is (b(1) + b(2) z^-1 + ...)/(a(1) + a(2) z^-1 + ...). Exact for exact FIR filters and short signals, decimal otherwise.",
        "dfilter([1 1]/2, 1, [2 4 6 8])"
    ),
    e!(
        "unwrap",
        "Signals",
        "unwrap(phases), unwrap(phases, 360)",
        "Makes a list of phases continuous: where one entry jumps by more than half a turn from the one before, whole turns are added to it and the rest. Radians (turns of 2 pi) by default; unwrap(p, 360) for degrees. Phases from arg or atan2 wrap at +-180 degrees; unwrapped, a phase can run down to -270 degrees and beyond.",
        "unwrap([170 -170 -150], 360)"
    ),
    e!(
        "argmax",
        "Signals",
        "argmax(v), argmin(v)",
        "The position (counting from 1) of the largest or smallest entry of a vector; the first one when it repeats. v(argmax(v)) is max(v).",
        "argmax([3 9 2 9])"
    ),
    e!(
        "freqs",
        "Signals",
        "freqs(n, dt)",
        "The frequencies of the entries of fft for n samples taken dt apart: 0, 1/(n dt), 2/(n dt), ..., then the negative frequencies.",
        "freqs(8, 0.5)"
    ),
    e!(
        "step",
        "Control",
        "step(G, s, t), impulse(G, s, t)",
        "The step response and the impulse response of the transfer function G(s), as formulas in t: ilaplace(G/s) and ilaplace(G), from rest. Poles with no simple exact form (a cubic or higher) are found numerically, so the answer has decimals. A delay e^(-T s) in G shifts the response by T (heaviside).",
        "step(4/(s^2 + 2*s + 4), s, t)"
    ),
    e!(
        "tf",
        "Control",
        "tf(A, B, C, D, s)",
        "The transfer function C (s I - A)^-1 B + D of the state-space model x' = A x + B u, y = C x + D u: one expression for one input and one output, a matrix otherwise. Its poles are eigenvalues of A.",
        "tf([0 1; -2 -3], [0; 1], [1 0], 0, s)"
    ),
    e!(
        "bode",
        "Control",
        "bode(G, s), bode(G, s, w1, w2)",
        "Bode plot of the transfer function G(s): the gain 20 log10|G(i w)| in decibels (top) and the phase of G(i w) in degrees, kept continuous (bottom), against the frequency w on a logarithmic axis. The range defaults to two decades beyond the poles and zeros. A delay e^(-T s) in G works too.",
        "bode(10/(s*(s + 1)*(s + 5)), s)"
    ),
    e!(
        "nyquist",
        "Control",
        "nyquist(L, s)",
        "Nyquist plot of the loop transfer function L(s): the curve L(i w) in the complex plane for w > 0, its mirror image for w < 0, and the point -1. By the Nyquist criterion the closed loop 1/(1 + L) is stable when the curve circles -1 counterclockwise as many times as L has poles in the right half plane.",
        "nyquist(10/((s + 1)*(s + 2)*(s + 3)), s)"
    ),
    e!(
        "rlocus",
        "Control",
        "rlocus(L, s), rlocus(L, s, kmax)",
        "Root locus: the poles of the closed loop, the roots of 1 + K L(s) = 0, drawn as the gain K runs from 0 to kmax (by default far enough to show where they go). The branches start at the poles of L and end at its zeros or run off to infinity.",
        "rlocus(1/(s*(s + 1)*(s + 5)), s)"
    ),
    e!(
        "margin",
        "Control",
        "margin(L, s)",
        "Gain and phase margins of the loop transfer function L(s), as a record: gm (the factor by which the gain can grow before the loop goes unstable) and gmdb (the same in dB), measured at the phase crossover frequency wpc where the phase of L is -180 degrees; pm (the phase margin in degrees, 180 plus the phase of L) at the gain crossover frequency wgc where |L(i w)| = 1. A margin with no crossover is Inf, its frequency NaN.",
        "m = margin(10/(s*(s + 1)*(s + 5)), s); m.pm"
    ),
    e!(
        "pade",
        "Control",
        "pade(T, s), pade(T, s, n)",
        "Padé approximation of the delay e^(-T s): a ratio of two polynomials of degree n (default 1) that agrees with the delay's series up to s^(2n) and, like the delay, has gain 1 at every frequency. It turns a loop with a delay into one with finitely many poles, for rlocus or ilaplace.",
        "pade(T, s, 2)"
    ),
    e!(
        "place",
        "Control",
        "place(A, B, poles)",
        "Pole placement: the state feedback gain K (a row) for which u = -K x gives the closed loop x' = (A - B K) x the chosen poles, by Ackermann's formula (one input, so B is a column). Complex poles come in conjugate pairs. Exact for exact entries. Fails when (A, B) is not controllable.",
        "place([0 1; 0 0], [0; 1], [-2 -3])"
    ),
    e!(
        "lqr",
        "Control",
        "lqr(A, B, Q, R)",
        "Linear-quadratic regulator: the gain K of u = -K x that minimizes the integral of x' Q x + u' R u, so Q weighs the errors in the states and R the control effort. K = R^-1 B' P with P the solution of the Riccati equation A' P + P A - P B R^-1 B' P + Q = 0 (computed numerically; the note shows P).",
        "lqr([0 1; 0 0], [0; 1], eye(2), 1)"
    ),
    e!(
        "c2d",
        "Control",
        "c2d(G, s, z, T), c2d(G, s, z, T, \"tustin\")",
        "A continuous transfer function G(s) as a discrete one in z, for sampling every T: by default with a zero-order hold (the input held constant between samples), G(z) = (z - 1)/z Z{y(k T)} with y the step response; with \"tustin\" by the bilinear transform s = (2/T)(z - 1)/(z + 1). A pole p becomes e^(p T) under the hold.",
        "c2d(1/(s + 1), s, z, 1/2)"
    ),
    e!(
        "polylog",
        "Special functions",
        "polylog(s, z)",
        "Polylogarithm Li_s(z), the sum of z^k/k^s over k = 1, 2, 3, ... for |z| <= 1, continued to the rest of the plane. Li_1(z) = -log(1 - z); for whole s <= 0 a rational function of z; Li_s(1) = zeta(s). Numeric for complex z (whole s >= 1; s = 2 everywhere). sum turns series like x^k/k^2 and k^2 x^k into it; polylog(2, z) is the dilogarithm.",
        "polylog(2, 1/2)"
    ),
    e!(
        "besselj",
        "Special functions",
        "besselj(n, x), bessely(n, x), besseli(n, x)",
        "Bessel functions of whole order n: J_n and Y_n solve x^2 y'' + x y' + (x^2 - n^2) y = 0 (J_n is the one finite at 0); I_n is the modified Bessel function.",
        "plot(besselj(0, x), besselj(1, x), x, 0, 20)"
    ),
    e!(
        "legendre",
        "Special functions",
        "legendre(n, x), hermite(n, x), laguerre(n, x), chebyshev(n, x), chebyshevu(n, x), legendre(l, m, x), laguerre(n, a, x)",
        "Classical orthogonal polynomials of degree n: Legendre P_n, Hermite H_n (physicists'), Laguerre L_n, Chebyshev T_n and U_n. legendre(l, m, x) is the associated Legendre function P_l^m(x) = (-1)^m (1 - x^2)^(m/2) d^m P_l/dx^m (with the (-1)^m phase; m from -l to l), and laguerre(n, a, x) the generalized Laguerre polynomial L_n^(a)(x), as in the hydrogen atom.",
        "legendre(3, x)"
    ),
    e!(
        "airyai",
        "Special functions",
        "airyai(x), airybi(x), airyaiprime(x), airybiprime(x)",
        "The Airy functions Ai and Bi, the solutions of y'' = x y (Ai decays for x > 0, Bi grows), and their derivatives. They describe a quantum particle in a uniform field and the light near a caustic. Exact at 0: airyai(0) = 1/(3^(2/3) gamma(2/3)); numeric for all real x.",
        "plot(airyai(x), airybi(x), x, -10, 2)"
    ),
    e!(
        "elliptick",
        "Special functions",
        "elliptick(m), elliptice(m), ellipticf(phi, m), elliptice(phi, m), ellipticpi(n, m), ellipticpi(n, phi, m)",
        "Elliptic integrals with parameter m = k^2: F(phi | m) = integral from 0 to phi of dt/sqrt(1 - m sin(t)^2), E(phi | m) = integral of sqrt(1 - m sin(t)^2), Pi(n; phi | m) = integral of dt/((1 - n sin(t)^2) sqrt(1 - m sin(t)^2)); the complete integrals K(m), E(m), Pi(n | m) go up to phi = pi/2. A pendulum of amplitude a swings with period 4 sqrt(L/g) elliptick(sin(a/2)^2); 4 elliptice(m) is the perimeter of an ellipse with semi-axes 1 and sqrt(1 - m). Exact values at m = 0 and m = 1/2, derivatives in phi and m.",
        "eval(elliptick(1/2))"
    ),
    e!(
        "sn",
        "Special functions",
        "sn(u, m), cn(u, m), dn(u, m)",
        "Jacobi elliptic functions with parameter m: if u = ellipticf(phi, m) then sn(u, m) = sin(phi), cn(u, m) = cos(phi) and dn(u, m) = sqrt(1 - m sin(phi)^2). sn^2 + cn^2 = 1, d(sn(u, m), u) = cn dn. For m = 0 they are sin, cos and 1; for m = 1, tanh, sech and sech. sn gives the exact swing of a pendulum.",
        "plot(sn(x, 0.9), cn(x, 0.9), x, 0, 10)"
    ),
    e!(
        "hyp2f1",
        "Special functions",
        "hyp2f1(a, b, c, z), hyp1f1(a, b, z), hyp0f1(b, z)",
        "Hypergeometric functions: the sums of (a)_k (b)_k/(c)_k z^k/k! (Gauss, for z <= 1), (a)_k/(b)_k z^k/k! (Kummer's confluent function M) and z^k/((b)_k k!), with rising factorials (a)_k = a(a + 1)...(a + k - 1). A top parameter 0, -1, -2, ... gives a polynomial; hyp2f1(a, b, b, z) = (1 - z)^(-a), hyp1f1(a, a, z) = e^z, and hyp2f1 at z = 1 is Gauss's product of gamma values. Numeric for real arguments.",
        "hyp2f1(-3, 2, 1, z)"
    ),
    e!(
        "lambertw",
        "Special functions",
        "lambertw(x), lambertw(k, x)",
        "The Lambert W function: the w with w e^w = x, real for x >= -1/e. lambertw(x) is the principal branch (w >= -1); lambertw(-1, x) the other real branch (w <= -1, for -1/e <= x < 0). It solves x e^x = c (x = lambertw(c)) and a^x = b x. Exact for x = u e^u with a number u: lambertw(2*exp(2)) = 2.",
        "eval(lambertw(1))"
    ),
    e!(
        "ylm",
        "Special functions",
        "ylm(l, m, theta, phi)",
        "The spherical harmonic Y_l^m(theta, phi) = (-1)^m sqrt((2l + 1)/(4 pi) (l - m)!/(l + m)!) P_l^m(cos(theta)) e^(i m phi) for m >= 0, and Y_l^(-m) = (-1)^m conj(Y_l^m); theta is measured from the z axis, phi around it. They are orthonormal on the sphere and are the angular parts of the states with angular momentum l and L_z = m.",
        "ylm(2, 1, theta, phi)"
    ),
    e!(
        "ket",
        "Quantum",
        "ket(k, d), ket(\"01+\"), bra(k, d), bra(\"01\")",
        "Basis states as column vectors: ket(k, d) is |k> among d levels (k from 0 to d - 1); ket(\"0110\") is a state of qubits, one character per qubit (0, 1, + or -, where |+> = (|0> + |1>)/sqrt(2)), the kron product of the single kets. bra gives the row psi', the conjugate transpose. States are plain matrices: add them, scale them, multiply them by operators.",
        "ket(\"01\")"
    ),
    e!(
        "braket",
        "Quantum",
        "braket(phi, psi), braket(phi, A, psi)",
        "The inner product <phi|psi> = phi' * psi as a number, or the matrix element <phi|A|psi> = phi' * A * psi.",
        "braket(ket(\"+\"), ket(\"0\"))"
    ),
    e!(
        "expect",
        "Quantum",
        "expect(A, psi), expect(A, rho)",
        "The expectation value <A> = psi' * A * psi / (psi' * psi) in the state psi, or trace(A * rho) for a density matrix rho: the average of many measurements of A.",
        "expect(pauli(\"z\"), ket(\"+\"))"
    ),
    e!(
        "normalize",
        "Quantum",
        "normalize(psi)",
        "psi divided by its length sqrt(psi' * psi), so the probabilities |amplitude|^2 add up to 1.",
        "normalize(ket(\"00\") + ket(\"11\"))"
    ),
    e!(
        "density",
        "Quantum",
        "density(psi)",
        "The density matrix rho = psi * psi' / (psi' * psi) of a pure state. Mixtures are sums of density matrices with weights that add up to 1; entropy(rho) is the von Neumann entropy.",
        "density(ket(\"+\"))"
    ),
    e!(
        "ptrace",
        "Quantum",
        "ptrace(rho, k), ptrace(rho, [k1 k2], [d1 d2 d3])",
        "Partial trace: the density matrix of a part of a system, summed over the states of subsystem k (counted from 1, left to right as in kron). Without sizes, rho is a register of qubits; give the subsystem sizes as a row for other systems. A ket is turned into its density matrix first.",
        "ptrace(normalize(ket(\"00\") + ket(\"11\")), 2)"
    ),
    e!(
        "comm",
        "Quantum",
        "comm(A, B), acomm(A, B)",
        "The commutator [A, B] = A*B - B*A and the anticommutator {A, B} = A*B + B*A of two matrices.",
        "comm(pauli(\"x\"), pauli(\"y\"))"
    ),
    e!(
        "pauli",
        "Quantum",
        "pauli(\"x\"), pauli(\"y\"), pauli(\"z\"), pauli(k)",
        "The Pauli matrices sigma_x, sigma_y, sigma_z (pauli(1), pauli(2), pauli(3); pauli(0) is the identity). The spin-1/2 operators are S = sigma/2 in units of hbar.",
        "pauli(\"y\")"
    ),
    e!(
        "spin",
        "Quantum",
        "S = spin(s), then S.x, S.y, S.z, S.plus, S.minus",
        "The spin matrices for spin s = 1/2, 1, 3/2, ... in units of hbar, on the 2s + 1 states m = s, s - 1, ..., -s (top to bottom), as a record: S.z is diagonal, S.plus and S.minus raise and lower m, and [S.x, S.y] = i S.z. Entries are exact.",
        "S = spin(1); S.x"
    ),
    e!(
        "destroy",
        "Quantum",
        "destroy(n), create(n)",
        "The harmonic-oscillator lowering operator a (a|k> = sqrt(k)|k-1>) and raising operator a' on the lowest n levels. a'*a is the number operator; x = (a + a')/sqrt(2) and p = i (a' - a)/sqrt(2) in natural units.",
        "a = destroy(4); a' * a"
    ),
    e!(
        "gate",
        "Quantum",
        "gate(name), gate(name, theta)",
        "Quantum gates as unitary matrices: one-qubit \"h\" (Hadamard), \"x\", \"y\", \"z\", \"s\", \"t\"; two-qubit \"cnot\" (first qubit controls), \"cz\", \"swap\"; rotations \"rx\", \"ry\", \"rz\" by an angle and \"phase\". A circuit is a product of matrices; kron(gate(\"h\"), eye(2)) acts on the first of two qubits.",
        "gate(\"cnot\") * kron(gate(\"h\"), eye(2)) * ket(\"00\")"
    ),
    e!(
        "cg",
        "Quantum",
        "cg(j1, m1, j2, m2, J, M), threej(j1, j2, j3, m1, m2, m3), sixj(j1, j2, j3, j4, j5, j6)",
        "Angular momentum coupling, exact: the Clebsch-Gordan coefficient <j1 m1; j2 m2 | J M> (the amplitude of |j1 m1>|j2 m2> in the state |J M>), the Wigner 3j symbol and the Wigner 6j symbol. Arguments are whole or half-whole numbers; the result is 0 when the selection rules (m1 + m2 = M, the triangle rule) fail.",
        "cg(1/2, 1/2, 1/2, -1/2, 1, 0)"
    ),
    e!(
        "hydrogen",
        "Quantum",
        "hydrogen(n, l, m), hydrogen(n, l, m, [r theta phi])",
        "The hydrogen wave function psi_nlm = R_nl(r) Y_l^m(theta, phi), with r in Bohr radii (n >= 1, 0 <= l < n, -l <= m <= l), normalized so the integral of |psi|^2 r^2 sin(theta) over all space is 1. Its energy is -13.6 eV/n^2.",
        "hydrogen(2, 1, 0)"
    ),
    e!(
        "graph",
        "Graphs",
        "graph(edges), graph(edges, n), graph(edges, {names}), digraph(edges)",
        "A graph (network) as a value: one edge per row, [1, 2; 2, 3; 3, 1], with a third column for weights (distances, costs, capacities): [\"A\", \"B\", 4; \"B\", \"C\", 2]. Vertices are the numbers 1..n (graph(edges, n) adds isolated ones) or names in quotes. digraph makes the edges one-way arrows. A graph prints as the call that rebuilds it and shows as a drawing in notebooks. order(G) counts vertices, size(G) edges.",
        "G = graph([1, 2; 2, 3; 3, 1; 3, 4])"
    ),
    e!(
        "complete",
        "Graphs",
        "complete(n), complete(m, n), cycle(n), path(n), star(n), wheel(n), grid(m, n), hypercube(d), petersen(), randgraph(n, p)",
        "Ready-made graphs: every pair joined (K_n), the complete bipartite K_(m,n), a ring, a line, a hub with n spokes, a hub inside a ring, a lattice of m rows of n, the d-dimensional cube (2^d vertices), the Petersen graph, and a random graph (each pair joined with probability p, or randgraph(n, m) with m edges; seed(k) first to repeat it).",
        "chromatic(petersen())"
    ),
    e!(
        "vertices",
        "Graphs",
        "vertices(G), edges(G), degree(G), degree(G, v), neighbors(G, v), adjacency(G), graphlaplacian(G), subgraph(G, {vs}), complement(G)",
        "Looking at a graph: the vertex list, the edge rows (with weights), the degree of every vertex (as a row) or of one, the neighbours of v, the adjacency matrix A (A^k counts walks of length k), the Laplacian L = D - A (its zero eigenvalues count components; a cofactor counts spanning trees), the graph on some vertices with the edges between them, and the graph of the missing edges.",
        "graphlaplacian(cycle(4))"
    ),
    e!(
        "components",
        "Graphs",
        "isconnected(G), components(G), isbipartite(G), istree(G), bfs(G, s), dfs(G, s), toposort(G)",
        "Structure: whether every vertex can reach every other, the connected components (strongly connected ones for a digraph), whether the vertices split in two sides with every edge across (no odd cycle), whether G is a tree, the breadth-first and depth-first orders from s, and an order of a digraph's vertices with every arrow pointing forward (a schedule for tasks with prerequisites).",
        "components(graph([1, 2; 3, 4], 5))"
    ),
    e!(
        "shortest",
        "Graphs",
        "shortest(G, s, t), dist(G, s, t), dist(G), diameter(G)",
        "Shortest paths: the vertices of a shortest path from s to t (fewest edges, or least total weight), its length, the matrix of all distances (inf where there is no path), and the largest distance. Dijkstra's algorithm for weights of 0 or more, Bellman-Ford when a digraph has negative weights.",
        "shortest(grid(3, 3), 1, 9)"
    ),
    e!(
        "mst",
        "Graphs",
        "mst(G), spanningtrees(G), maxflow(G, s, t), mincut(G, s, t)",
        "A minimum spanning tree: the cheapest set of edges that connects every vertex (Kruskal); spanningtrees counts all the spanning trees (Kirchhoff's matrix-tree theorem). maxflow is the most that can flow from s to t when each edge's weight is its capacity (Edmonds-Karp; the note shows the flow on each edge), and mincut the cheapest set of edges whose removal separates s from t; the two numbers are equal (max-flow min-cut theorem).",
        "maxflow(digraph([1, 2, 3; 1, 3, 2; 2, 3, 1; 2, 4, 2; 3, 4, 3]), 1, 4)"
    ),
    e!(
        "matching",
        "Graphs",
        "matching(G), coloring(G), chromatic(G), chromaticpoly(G, k)",
        "matching: the largest set of edges with no shared vertex, one pair per row (Edmonds' blossom algorithm, any graph). coloring: a color 1, 2, ... for each vertex (as a row) so that joined vertices differ, with as few colors as possible; chromatic is that number; chromaticpoly is the number of such colorings with k colors, a polynomial in k (deletion-contraction, up to 45 edges).",
        "chromaticpoly(cycle(4), k)"
    ),
    e!(
        "eulerian",
        "Graphs",
        "eulerian(G), hamiltonian(G)",
        "Tours: a walk that uses every edge exactly once (an Euler circuit or trail; it exists when the graph is connected and at most two vertices have odd degree), and a cycle through every vertex exactly once (Hamiltonian; up to 22 vertices). Each gives the vertices in order, or false when there is none.",
        "eulerian(complete(5))"
    ),
    e!(
        "centrality",
        "Graphs",
        "centrality(G), centrality(G, \"closeness\"), centrality(G, \"degree\"), pagerank(G), pagerank(G, d)",
        "How central each vertex is, as a row: betweenness (how many shortest paths between other vertices pass through it), closeness (1 over the average distance to the others), degree, or PageRank (the share of time a random surfer spends there, following a random arrow with probability d = 0.85 and jumping anywhere otherwise).",
        "centrality(path(5))"
    ),
    e!(
        "draw",
        "Graphs",
        "draw(G, path), draw(G, H), draw(G, edges), draw(G, coloring(G))",
        "A drawing of G with something marked: a path or cycle such as shortest(G, s, t) or hamiltonian(G), a graph on the same vertices such as mst(G), edge rows such as matching(G) or mincut(G, s, t), or a coloring from coloring(G). Graphs that come from cycle, grid, petersen and the like keep their own layout; others are drawn as trees, circles or with a spring layout.",
        "G = grid(3, 4); draw(G, shortest(G, 1, 12))"
    ),
    e!(
        "stationary",
        "Random processes",
        "stationary(P), absorption(P), hitting(P, targets)",
        "Markov chains with transition matrix P (P(i, j) is the chance of going from state i to state j; rows add up to 1), exactly in fractions. stationary(P) is the long-run share of time in each state (pi P = pi; one row per closed class when there are several). absorption(P): for chains with absorbing states (P(i, i) = 1), row i holds the chances of ending in each absorbing state from state i, and the note gives the expected number of steps. hitting(P, targets): the expected number of steps to first reach one of the target states, from each state (inf where it may never happen). Powers P^n give the n-step chances.",
        "stationary([1/2, 1/2, 0; 1/4, 1/2, 1/4; 0, 1/3, 2/3])"
    ),
    e!(
        "randchain",
        "Random processes",
        "randchain(P, start, n), randwalk(n), randwalk(n, d), arrivals(rate, T), brownian(T, n), brownian(T, n, paths)",
        "Random paths (seed(k) first to repeat them): n steps of a Markov chain from a start state; a walk of n steps of +1 or -1 from 0 (or on the d-dimensional grid, one row per position, d up to 3); the arrival times of a Poisson process up to time T; and Brownian motion at the times 0, T/n, ..., T (several paths: one per row).",
        "seed(1); randwalk(10)"
    ),
    e!(
        "sde",
        "Random processes",
        "sde(f, g, x0, T, n), sde(f, g, x0, T, n, paths)",
        "Solves the stochastic differential equation dx = f(x, t) dt + g(x, t) dW from x(0) = x0 up to time T in n steps (the Euler-Maruyama method): a row of n + 1 values at the times linspace(0, T, n + 1), or one row per path. f and g are expressions in x and t, for example sde(0.1*x, 0.2*x, 100, 1, 250) for a stock price (geometric Brownian motion).",
        "seed(1); sde(-x, 1, 2, 1, 10)"
    ),
    e!(
        "ising",
        "Random processes",
        "ising(n, T, sweeps)",
        "The Ising model of a magnet: spins +1 or -1 on an n by n grid that wraps around, each wanting to agree with its four neighbours, at temperature T, simulated by the Metropolis method for the given number of sweeps (n^2 flip attempts each). The result is a record: m (the average |magnetization| per spin), e (the average energy per spin), both over the second half of the sweeps, and spins (the final grid). Below Onsager's critical temperature 2.269 the spins line up.",
        "seed(1); r = ising(10, 1.5, 100); r.m"
    ),
    e!(
        "bscall",
        "Finance",
        "bscall(S, K, r, sigma, T), bsput(S, K, r, sigma, T)",
        "Black-Scholes prices of a European call and put option: stock price S, strike price K, interest rate r, volatility sigma (per year) and T years to expiry. The note gives d1, d2 and put-call parity.",
        "bscall(100, 100, 0.05, 0.2, 1)"
    ),
    e!(
        "npv",
        "Finance",
        "npv(r, cashflows) or npv(r, cashflows, times)",
        "Net present value: the cash flows discounted at the yearly rate r and added up, the sum of c/(1 + r)^t. The cash flows come at times 0, 1, 2, ... years unless a vector of times is given (0.5 for half a year). A money outflow is negative. With a symbolic r the answer is an expression in r, so d(npv(r, c), r) and solve work on it.",
        "npv(0.05, [-100 30 40 50])"
    ),
    e!(
        "irr",
        "Finance",
        "irr(cashflows) or irr(cashflows, times)",
        "Internal rate of return: the yearly rate r at which npv(r, cashflows) is 0, found numerically between -99% and 1000%. Cash flows that change sign more than once can have several such rates; then all are given, smallest first.",
        "irr([-100 30 40 50])"
    ),
    e!(
        "bondprice",
        "Finance",
        "bondprice(c, y, T) or bondprice(c, y, T, m)",
        "The price per 100 of face value of a bond with yearly coupon rate c, paid m times a year (default once), yield y compounded m times a year, and T years to maturity: 100*c/y*(1 - (1 + y/m)^(-m T)) + 100*(1 + y/m)^(-m T). With numbers the note gives the Macaulay and modified duration and the convexity; with a symbolic y the answer is an expression, so -d(P, y)/P is the modified duration.",
        "bondprice(0.05, 0.04, 10, 2)"
    ),
    e!(
        "gbm",
        "Finance",
        "gbm(S0, mu, sigma, T, n) or gbm(S0, mu, sigma, T, n, paths)",
        "Simulated share prices following geometric Brownian motion, dS = mu S dt + sigma S dW: a row with the price at the n + 1 times 0, T/n, ..., T, starting at S0, with drift mu and volatility sigma a year; with paths, one path per row. Each step is exact, S(t) = S0 exp((mu - sigma^2/2) t + sigma W(t)), so prices stay positive. seed(k) makes the paths repeatable.",
        "seed(1); gbm(100, 0.08, 0.2, 1, 4)"
    ),
    e!(
        "schrodinger",
        "Quantum",
        "schrodinger(V, x, a, b), schrodinger(V, x, a, b, N)",
        "Energy levels and wavefunctions of a particle in the potential V(x) between walls at x = a and x = b (hbar = m = 1), from the matrix of -1/2 psi'' + V psi on N grid points (default 200). Gives a record: x the grid points, E the energies from the lowest up, psi the wavefunctions in columns (sum of |psi|^2 h is 1, each starting with a positive lobe) and H the matrix, for evolve.",
        "s = schrodinger(x^2/2, x, -8, 8, 300); s.E(1:4)"
    ),
    e!(
        "evolve",
        "Quantum",
        "evolve(psi0, H, t), evolve(psi0, s, t)",
        "The state psi0 after time t, psi(t) = e^(-i H t) psi0 (hbar = 1), for a real symmetric matrix H or the record s from schrodinger. psi0 is written in the eigenvectors of H and each part turns at its own rate e^(-i E t). With a list of times, one row per time.",
        "evolve([1; 0], [0 1; 1 0], pi/2)"
    ),
    e!(
        "heat",
        "Partial differential equations",
        "heat(f, x, a, b, T) or heat(f, x, a, b, T, {k: ..., left: ..., right: ..., source: ..., n: 100, frames: 50})",
        "Solves the heat equation u_t = k u_xx on a <= x <= b up to time T, starting from u = f(x), by Crank-Nicolson. The ends hold u = 0 unless left or right give a value, an expression in t, or \"insulated\" (no heat flows through); source adds a heat source in x and t. Returns a record {x, t, u} with one row of u per snapshot; show it with pdeplot.",
        "s = heat(sin(pi*x), x, 0, 1, 0.1); pdeplot(s, \"lines\")"
    ),
    e!(
        "wave",
        "Partial differential equations",
        "wave(f, g, x, a, b, T) or wave(f, g, x, a, b, T, {c: ..., left: ..., right: ..., damping: ..., n: 200, frames: 50})",
        "Solves the wave equation u_tt = c^2 u_xx on a <= x <= b up to time T, starting from u = f(x) and u_t = g(x), by the leapfrog scheme (Courant number 0.9 or less). The ends are held at 0 unless left or right give a value, an expression in t, or \"free\"; damping adds - damping u_t. Returns a record {x, t, u}; show it with pdeplot.",
        "s = wave(exp(-100*(x - 1/2)^2), 0, x, 0, 1, 1); pdeplot(s)"
    ),
    e!(
        "poisson",
        "Partial differential equations",
        "poisson(f, g, x, a, b, y, c, d), with a last record {left: ..., right: ..., bottom: ..., top: ..., n: 40}",
        "Solves u_xx + u_yy = f (Laplace's equation when f = 0) on the rectangle a <= x <= b, c <= y <= d with u = g(x, y) on its edge, by the five-point formula and successive over-relaxation. left and right (expressions in y) or bottom and top (in x) set single edges. Returns a record {x, y, u} with u(j, i) the value at (x(i), y(j)); show it with pdeplot.",
        "s = poisson(0, 0, x, 0, 1, y, 0, 1, {top: sin(pi*x)}); pdeplot(s)"
    ),
    e!(
        "pdeplot",
        "Partial differential equations",
        "pdeplot(s) or pdeplot(s, \"animate\" | \"lines\" | \"map\" | \"surface\")",
        "Shows a result of heat, wave, laplace or poisson: an animation in time (the default for heat and wave), snapshots side by side, a color map (the default for laplace and poisson, with level curves) or a surface. Any record {x, y, u} works, such as {x: xs, y: ys, u: r.spins} for the spins of ising; a grid of only two values is drawn without level curves.",
        "pdeplot(heat(x*(1 - x), x, 0, 1, 0.2), \"map\")"
    ),
    e!(
        "eulerlagrange",
        "Calculus of variations",
        "eulerlagrange(L, y, x) or eulerlagrange(L, [q1 q2], t)",
        "The Euler–Lagrange equation d/dx(dL/dy') = dL/dy of a Lagrangian L in x, y and y': a path that makes the integral of L smallest (or stationary) between fixed end points satisfies it. Written as d(y, x, 2) == ... when it can be solved for the second derivative. Several unknowns give one equation each (Lagrangian mechanics). The note names conserved quantities: dL/dq' when L does not contain q, and energy(L, ...) when L does not contain x.",
        "eulerlagrange(sqrt(1 + d(y, x)^2), y, x)"
    ),
    e!(
        "energy",
        "Calculus of variations",
        "energy(L, y, x) or energy(L, [q1 q2], t)",
        "The sum of q' dL/dq' over the unknowns minus L. When L does not contain x (or t), it is constant along every solution of the Euler–Lagrange equations: the total energy in mechanics, Beltrami's first integral in geometry.",
        "energy(m*d(x, t)^2/2 - k*x^2/2, x, t)"
    ),
    e!(
        "action",
        "Calculus of variations",
        "action(L, y, x, f, a, b)",
        "The value of the functional: the integral of L(x, y, y') from x = a to b along the path y = f(x), exactly when possible, otherwise numerically. For several unknowns give a row of unknowns and a row of paths.",
        "action(sqrt(1 + d(y, x)^2), y, x, x^2, 0, 1)"
    ),
    e!(
        "extremal",
        "Calculus of variations",
        "extremal(L, y, x, a, b, ya, yb) or with a last argument n (pieces, default 100)",
        "Finds numerically the path y(x) from (a, ya) to (b, yb) that makes the integral of L(x, y, y') smallest: the path is cut into n straight pieces (crowded near the ends) and Newton's method lowers the integral. Returns a record {x, y, J} with J the value of the integral.",
        "s = extremal(sqrt((1 + d(y, x)^2)/y), y, x, 0, pi, 0, 2); s.J"
    ),
    e!(
        "motion",
        "Calculus of variations",
        "motion(L, q, t, q0, v0, T) or motion(L, [q1 q2], t, [..], [..], T) with a last argument steps (2000)",
        "Solves the equations of motion of a Lagrangian L(q, q', t) numerically (Runge–Kutta) from positions q0 and velocities v0 up to time T. Returns a record {t, q, v}: one row per coordinate. The note reports how well the energy was kept.",
        "s = motion(d(x, t)^2/2 - x^2/2, x, t, 1, 0, 2*pi); s.q"
    ),
];

/// other names for a command: (alias, the entry it is described under)
pub const ALIASES: &[(&str, &str)] = &[
    ("characteristic", "gf"),
    ("structure", "gellmann"),
    ("roots", "cartan"),
    ("dim", "cartan"),
    ("casimir", "cartan"),
    ("weights", "rep"),
    ("decompose", "rep"),
    ("modulus", "gf"),
    ("lift", "gf"),
    ("weightdist", "mindist"),
    ("dual", "mindist"),
    ("circulant", "mindist"),
    ("isfield", "gf"),
    ("zerodivisors", "isunit"),
    ("minpoly", "numfield"),
    ("julia", "mandelbrot"),
    ("orth", "gramschmidt"),
    ("dirac", "heaviside"),
    ("sign", "heaviside"),
    ("forget", "assume"),
    ("unassume", "assume"),
    ("assumptions", "assume"),
    ("apart", "partfrac"),
    ("median", "mean"),
    ("mode", "mean"),
    ("var", "mean"),
    ("std", "mean"),
    ("summary", "mean"),
    ("quantile", "mean"),
    ("sort", "tally"),
    ("numel", "tally"),
    ("cumsum", "tally"),
    ("unique", "tally"),
    ("diffs", "tally"),
    ("vector", "tally"),
    ("dropnan", "isnan"),
    ("corr", "cov"),
    ("linfit", "cov"),
    ("randn", "seed"),
    ("randint", "seed"),
    ("randbin", "seed"),
    ("randpois", "seed"),
    ("normcdf", "normpdf"),
    ("norminv", "normpdf"),
    ("binopdf", "normpdf"),
    ("binocdf", "normpdf"),
    ("poisspdf", "normpdf"),
    ("poisscdf", "normpdf"),
    ("tpdf", "normpdf"),
    ("tcdf", "normpdf"),
    ("tinv", "normpdf"),
    ("chi2pdf", "normpdf"),
    ("chi2cdf", "normpdf"),
    ("chi2inv", "normpdf"),
    ("ttest", "ci"),
    ("chi2test", "ci"),
    ("histogram", "hist"),
    ("bar", "hist"),
    ("poles", "residue"),
    ("cmap", "cplot"),
    ("cholesky", "chol"),
    ("isposdef", "posdef"),
    ("rank", "rref"),
    ("null", "rref"),
    ("cols", "rows"),
    ("cd", "ls"),
    ("break", "for"),
    ("continue", "for"),
    ("end", "for"),
    ("in", "for"),
    ("return", "function"),
    ("elseif", "if"),
    ("else", "if"),
    ("disp", "print"),
    ("str", "strings"),
    ("num", "strings"),
    ("uppercase", "strings"),
    ("lowercase", "strings"),
    ("trim", "strings"),
    ("split", "strings"),
    ("join", "strings"),
    ("replace", "strings"),
    ("contains", "strings"),
    ("format", "strings"),
    ("append", "list"),
    ("concat", "list"),
    ("map", "list"),
    ("filter", "list"),
    ("reverse", "list"),
    ("fields", "record"),
    ("has", "record"),
    (".*", "elementwise"),
    ("./", "elementwise"),
    (".^", "elementwise"),
    ("word", "letters"),
    ("decode", "encode"),
    ("whos", "who"),
    ("cos", "sin"),
    ("tan", "sin"),
    ("acos", "asin"),
    ("atan", "asin"),
    ("min", "max"),
    ("or", "and"),
    ("xor", "and"),
    ("not", "and"),
    ("zeros", "ones"),
    ("diff", "deriv"),
    ("gradient", "grad"),
    ("divergence", "div"),
    ("surfint", "flux"),
    ("maximize", "minimize"),
    ("vectorfield", "fieldplot"),
    ("erfc", "erf"),
    ("iztrans", "ztrans"),
    ("deconv", "conv"),
    ("erfi", "erf"),
    ("logint", "expint"),
    ("sinint", "expint"),
    ("cosint", "expint"),
    ("sinhint", "expint"),
    ("coshint", "expint"),
    ("fresnelc", "fresnels"),
    ("beta", "gamma"),
    ("digamma", "gamma"),
    ("polygamma", "gamma"),
    ("bessely", "besselj"),
    ("besseli", "besselj"),
    ("hermite", "legendre"),
    ("laguerre", "legendre"),
    ("chebyshev", "legendre"),
    ("chebyshevu", "legendre"),
    ("airybi", "airyai"),
    ("airyaiprime", "airyai"),
    ("airybiprime", "airyai"),
    ("elliptice", "elliptick"),
    ("ellipticf", "elliptick"),
    ("ellipticpi", "elliptick"),
    ("cn", "sn"),
    ("dn", "sn"),
    ("hyp1f1", "hyp2f1"),
    ("hyp0f1", "hyp2f1"),
    ("bra", "ket"),
    ("acomm", "comm"),
    ("create", "destroy"),
    ("threej", "cg"),
    ("sixj", "cg"),
    ("int", "integrate"),
    ("series", "taylor"),
    ("prod", "sum"),
    ("product", "sum"),
    ("degree", "coeff"),
    ("denom", "numer"),
    ("binomial", "factorial"),
    ("ceil", "floor"),
    ("round", "floor"),
    ("gcd", "mod"),
    ("bezout", "mod"),
    ("any", "all"),
    ("setdiff", "all"),
    ("intersect", "all"),
    ("union", "all"),
    ("lcm", "mod"),
    ("size", "trace"),
    ("charpoly", "eig"),
    ("cross", "dot"),
    ("xlabel", "title"),
    ("ylabel", "title"),
    ("zlabel", "title"),
    ("labels", "title"),
    ("cosh", "sinh"),
    ("tanh", "sinh"),
    ("asinh", "sinh"),
    ("acosh", "sinh"),
    ("atanh", "sinh"),
    ("lower", "raise"),
    ("christoffelfirst", "christoffel"),
    ("christoffelsecond", "christoffel"),
    ("riemannfirst", "riemannsecond"),
    ("riemann", "riemannsecond"),
    ("ricciscalar", "riccitensor"),
    ("einsteinscalar", "einsteintensor"),
    ("schoutentensor", "weyltensor"),
    (":=", "define"),
    ("==", "equations"),
    ("imag", "real"),
    ("conj", "real"),
    ("arg", "real"),
    ("polar", "rect"),
    ("trigreduce", "trigexpand"),
    ("nextprime", "isprime"),
    ("semifactors", "semiprime"),
    ("nfs", "gnfs"),
    ("prevprime", "isprime"),
    ("factors", "ifactor"),
    ("prime", "primes"),
    ("primepi", "primes"),
    ("sigma", "divisors"),
    ("totient", "divisors"),
    ("eulerphi", "divisors"),
    ("modinv", "powmod"),
    ("primroot", "multorder"),
    ("isqrt", "pollard"),
    ("composeforms", "reduceform"),
    ("formpow", "reduceform"),
    ("cycles", "perm"),
    ("pinverse", "compose"),
    ("psign", "porder"),
    ("cayley", "generate"),
    ("digraph", "graph"),
    ("cycle", "complete"),
    ("path", "complete"),
    ("star", "complete"),
    ("wheel", "complete"),
    ("grid", "complete"),
    ("hypercube", "complete"),
    ("petersen", "complete"),
    ("randgraph", "complete"),
    ("edges", "vertices"),
    ("neighbors", "vertices"),
    ("adjacency", "vertices"),
    ("meancurvature", "secondform"),
    ("principal", "secondform"),
    ("spinconnection", "tetrad"),
    ("graphlaplacian", "vertices"),
    ("complement", "vertices"),
    ("isconnected", "components"),
    ("isbipartite", "components"),
    ("istree", "components"),
    ("bfs", "components"),
    ("dfs", "components"),
    ("toposort", "components"),
    ("dist", "shortest"),
    ("diameter", "shortest"),
    ("maxflow", "mst"),
    ("spanningtrees", "mst"),
    ("mincut", "mst"),
    ("coloring", "matching"),
    ("chromatic", "matching"),
    ("chromaticpoly", "matching"),
    ("hamiltonian", "eulerian"),
    ("pagerank", "centrality"),
    ("absorption", "stationary"),
    ("hitting", "stationary"),
    ("randwalk", "randchain"),
    ("arrivals", "randchain"),
    ("brownian", "randchain"),
    ("bsput", "bscall"),
    ("econ", "ec"),
    ("ecpoint", "ec"),
    ("ecpoints", "ec"),
    ("ecplot", "ec"),
    ("ecneg", "ecadd"),
    ("ecmul", "ecadd"),
    ("ecorder", "eccount"),
    ("ecweakproblem", "ecproblem"),
    ("ecscoreplot", "ecscoreboard"),
];

/// all names help knows about, for completion
pub fn names() -> Vec<&'static str> {
    let mut v: Vec<&str> = ENTRIES
        .iter()
        .map(|e| e.name)
        .chain(ALIASES.iter().map(|a| a.0))
        .collect();
    v.retain(|n| !matches!(*n, "functions" | "index" | "range" | "backslash"));
    v.sort();
    v.dedup();
    v
}

pub fn plain(e: &Entry) -> String {
    format!("{}\n  {}\n  Example: {}", e.usage, e.description, e.example)
}

pub fn markdown(e: &Entry) -> String {
    format!(
        "**`{}`**\n\n{}\n\nExample: `{}`",
        e.usage, e.description, e.example
    )
}

pub fn entry(name: &str) -> Option<&'static Entry> {
    let n = name.trim();
    let key = ALIASES.iter().find(|(a, _)| *a == n).map_or(n, |(_, k)| *k);
    ENTRIES.iter().find(|e| e.name == key)
}

pub fn topics() -> Vec<(&'static str, Vec<&'static Entry>)> {
    let mut out: Vec<(&str, Vec<&Entry>)> = vec![];
    for e in ENTRIES {
        match out.iter_mut().find(|(t, _)| *t == e.topic) {
            Some(t) => t.1.push(e),
            None => out.push((e.topic, vec![e])),
        }
    }
    out
}

pub fn help(name: Option<&str>) -> String {
    match name {
        None | Some("") => {
            let mut s = String::from("Galileo commands (help(name) for details):\n");
            for (t, es) in topics() {
                s += &format!(
                    "  {}: {}\n",
                    t,
                    es.iter().map(|e| e.name).collect::<Vec<_>>().join(", ")
                );
            }
            s + "Operators: + - * / ^ \\ .* ./ .^ && || == ~= < > <= >=. Constants: pi, e, i (or j), eulergamma, catalan. End a line with ; to hide its result."
        }
        Some(n) => match entry(n) {
            Some(e) => plain(e),
            None => {
                let close: Vec<&str> = ENTRIES
                    .iter()
                    .map(|e| e.name)
                    .filter(|c| c.starts_with(&n[..n.len().min(2)]))
                    .collect();
                if close.is_empty() {
                    format!("help: no command called '{}'. Type help for a list.", n)
                } else {
                    format!(
                        "help: no command called '{}'. Did you mean: {}?",
                        n,
                        close.join(", ")
                    )
                }
            }
        },
    }
}

/// The command reference, docs/builtins.md: every entry by topic, as Markdown.
/// tests/reference.rs keeps the file equal to this.
pub fn reference_markdown() -> String {
    let anchor = |s: &str| s.to_lowercase().replace(' ', "-");
    let mut s = String::from(
        "<!-- Generated from src/help.rs: GALILEO_BLESS=1 cargo test --test reference -->\n\n\
         # Galileo commands\n\n\
         Every built-in command, by topic. Inside Galileo, `help` lists them and `help(name)` \
         shows the same text as here. How statements, operators, functions, matrices, \
         strings, lists and blocks are written is described in the \
         [language reference](language.md).\n\n",
    );
    let topics = topics();
    s += &topics
        .iter()
        .map(|(t, _)| format!("[{}](#{})", t, anchor(t)))
        .collect::<Vec<_>>()
        .join(" · ");
    s += "\n";
    for (t, es) in &topics {
        s += &format!("\n## {}\n", t);
        for e in es {
            s += &format!(
                "\n### {}\n\n`{}`\n\n{}\n\nExample: `{}`\n",
                e.name, e.usage, e.description, e.example
            );
            let also: Vec<String> = ALIASES
                .iter()
                .filter(|(_, k)| *k == e.name)
                .map(|(a, _)| format!("`{}`", a))
                .collect();
            if !also.is_empty() {
                s += &format!("\nAlso found as {}.\n", also.join(", "));
            }
        }
    }
    s
}
