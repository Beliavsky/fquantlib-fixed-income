"""Closed-form two-reset benchmark: payment-measure tilt of a Gaussian state."""
from math import erfc, exp, expm1, sqrt
from statistics import NormalDist

t,u,kappa=1.,1.5,.10
delta,f1,f2,sd1,sd2,sh1,sh2=.5,.03,.035,.15,.40,.01,.02
df_end=.96
rho=exp(-kappa*(u-t))*sqrt(expm1(-2*kappa*t)/expm1(-2*kappa*u))
b=sd2*rho
num=(1-delta*sh2,delta*(f2+sh2))
cdf=lambda z: .5*erfc(-z/sqrt(2))

for z in (-1.,.25,1.):
    p=(num[0]*cdf(z)+num[1]*cdf(z-b))/sum(num)
    rate=(f1+sh1)*exp(-.5*sd1**2+sd1*NormalDist().inv_cdf(p))-sh1
    next_b=num[0]+num[1]*exp(b*z-.5*b*b)
    bond=1/((1+delta*rate)*next_b)
    naive=(f1+sh1)*exp(-.5*sd1**2+sd1*z)-sh1
    print(z, "earlier rate",rate,"naive rate",naive,"terminal bond",bond)
print("curve",df_end*(1+delta*f2)*(1+delta*f1),df_end*(1+delta*f2),df_end)
