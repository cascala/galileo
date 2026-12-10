//! Fourier transform and inverse, z-transform and inverse, convolution.

use galileo_rs::Output;
use galileo_rs::eval::Session;
use galileo_rs::print::show;

fn one(code: &str) -> String {
    let mut s = Session::tidy();
    let mut last = String::new();
    for r in s.run(code) {
        last = match r {
            Ok(Output::Value(v)) => show(&v),
            Ok(o) => format!("{:?}", o),
            Err(e) => format!("ERROR {}", e),
        };
    }
    last.replace('\n', "")
}

fn check(cases: &[(&str, &str)]) {
    for (code, want) in cases {
        assert_eq!(one(code), *want, "{}", code);
    }
}

#[test]
fn fourier_transform() {
    check(&[
        ("fourier(exp(-t^2), t, w)", "sqrt(pi)*exp(-w^2/4)"),
        ("fourier(exp(-a*t^2), t, w)", "exp(-w^2/(4*a))*sqrt(pi/a)"),
        ("fourier(exp(-abs(t)), t, w)", "2/(w^2+1)"),
        ("fourier(heaviside(t)*exp(-t), t, w)", "1/(1+i*w)"),
        ("fourier(1/(1+t^2), t, w)", "pi*exp(-abs(w))"),
        ("fourier(1, t, w)", "2*pi*dirac(w)"),
        ("fourier(cos(3*t), t, w)", "pi*(dirac(w-3)+dirac(w+3))"),
        ("fourier(dirac(t-2), t, w)", "exp(-2*i*w)"),
        (
            "fourier(heaviside(t+1) - heaviside(t-1), t, w)",
            "2*sin(w)/w",
        ),
        ("fourier(sin(t)/t, t, w)", "pi*(sign(w+1)-sign(w-1))/2"),
        (
            "fourier(exp(-t^2)*cos(2*t), t, w)",
            "sqrt(pi)*(exp(-(w+2)^2/4)+exp(-(w-2)^2/4))/2",
        ),
        ("ifourier(1/(1+w^2), w, t)", "exp(-abs(t))/2"),
        // rational functions: repeated poles, odd parts with sign(w), shifted poles as a phase
        ("fourier(1/(t^2+1)^2, t, w)", "pi*exp(-abs(w))*(abs(w)+1)/2"),
        ("fourier(t/(t^2+1)^2, t, w)", "-pi*exp(-abs(w))*i*w/2"),
        ("fourier(t/(t^2+1), t, w)", "-pi*exp(-abs(w))*i*sign(w)"),
        ("fourier(1/(t^2+2*t+5), t, w)", "pi*exp(-2*abs(w)+i*w)/2"),
        (
            "fourier(t/(t^4+5*t^2+4), t, w)",
            "pi*exp(-2*abs(w))*i*sign(w)*(1-exp(abs(w)))/3",
        ),
        ("fourier(sign(t)*exp(-abs(t)), t, w)", "-2*i*w/(w^2+1)"),
        ("fourier(exp(-abs(t))*cos(t), t, w)", "2*(w^2+2)/(w^4+4)"),
        ("ifourier(pi*exp(-2*abs(w)+i*w)/2, w, t)", "1/((t+1)^2+4)"),
        ("ifourier(-pi*exp(-abs(w))*i*sign(w), w, t)", "t/(t^2+1)"),
        ("ifourier(exp(-w^2), w, t)", "exp(-t^2/4)/(2*sqrt(pi))"),
    ]);
    // four arguments: still the Fourier series
    assert!(one("fourierseries(x^2, x, 1, 3)").contains("cos(pi*x)"));
}

#[test]
fn z_transform() {
    check(&[
        ("ztrans(1, n, z)", "z/(z-1)"),
        ("ztrans(2^n, n, z)", "z/(z-2)"),
        ("ztrans(n, n, z)", "z/(z-1)^2"),
        ("ztrans(cos(n*t), n, z)", "z*(z-cos(t))/(z^2-2*z*cos(t)+1)"),
        ("ztrans(2^n*sin(pi*n/2), n, z)", "2*z/(z^2+4)"),
        ("ztrans(a^n/factorial(n), n, z)", "exp(a/z)"),
        ("iztrans(z/(z-2), z, n)", "2^n"),
        ("iztrans(z/(z-1)^2, z, n)", "n"),
        ("iztrans(z/(z^2+1), z, n)", "cos(pi*(n-1)/2)"),
        ("iztrans(z^2/((z-1)*(z-1/2)), z, n)", "2-(1/2)^n"),
    ]);
}

#[test]
fn convolution() {
    check(&[
        ("conv([1, 2, 3], [1, 1])", "[1, 3, 5, 3]"),
        ("conv(exp(-t), sin(t), t)", "(exp(-t)+sin(t)-cos(t))/2"),
        ("deconv([1, 3, 5, 3], [1, 1])", "{[1, 2, 3], [0, 0, 0, 0]}"),
    ]);
}
