"""Independent closed-form check of a one-payment, one-exercise dual-curve swaption."""
from math import erfc, exp, expm1, log, sqrt

e, start, end, pay = 1., 1.2, 6.2, 7.2
kappa, sigma, rd, rp = .03, .06, .025, .038
nominal, pay_accrual, index_accrual, spread, coupon = 100., 4.9, 5., .002, 21.


def cdf(z):
    return .5*erfc(-z/sqrt(2))


sd = sigma*sqrt(-expm1(-2*kappa*e)/(2*kappa))
df = exp(-rd*pay)
ratio = exp(rp*(end-start))
g = lambda maturity: -expm1(-kappa*(maturity-e))/kappa
b = sd*(g(end)-g(start))
a = nominal*pay_accrual/index_accrual*df*ratio
k = df*(coupon+nominal*pay_accrual*(1/index_accrual-spread))
for label, shift in (("exact", sd*(g(end)-g(pay))*b), ("incorrect no tilt", 0.)):
    f = a*exp(shift)
    z = log(k/f)/b+.5*b
    call = f*cdf(b-z)-k*cdf(-z)
    print(label, "payer", call, "receiver", call-f+k)
