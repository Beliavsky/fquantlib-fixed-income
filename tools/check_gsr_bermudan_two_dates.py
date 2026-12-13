"""Independent integration for a one-fixed-payment, two-exercise Bermudan."""
from math import exp, expm1, log, sqrt
from scipy.integrate import quad
from scipy.special import ndtr

kappa, sigma, rate = .03, .014, .025
s1, s2 = (sigma*sqrt(-expm1(-2*kappa*t)/(2*kappa)) for t in (1, 2))
b1, b2 = (s*(-expm1(-kappa*h))/kappa for s,h in ((s1,2), (s2,1)))
rho = exp(-kappa)*s1/s2
sd = sqrt(1-rho*rho)
a1, a2, cost = 100*exp(-rate), 100*exp(-2*rate), 106*exp(-3*rate)
z2 = log(cost/a2)/b2+b2/2


def calc(z, side):
    mu = rho*z
    tilt = a2*exp(b2*mu-.5*b2*b2*rho*rho)
    continuation = side*(tilt*ndtr(side*(mu+b2*sd*sd-z2)/sd)-cost*ndtr(side*(mu-z2)/sd))
    exercise = side*(a1*exp(b1*(z-b1/2))-cost)
    return max(continuation,exercise)*exp(-z*z/2)/sqrt(2*3.141592653589793)


for side in [1,-1]:
    v = quad(calc, -12, 12, args=(side,), epsabs=1e-12, epsrel=1e-12)[0]
    last = side*(a2*ndtr(side*(b2-z2))-cost*ndtr(-side*z2))
    print(side, v, last, v-last)
