"""Closed-form one-coupon checks with separate flat forecast/discount curves."""
from math import erfc, exp, expm1, log, sqrt


def cdf(x):
    return .5*erfc(-x/sqrt(2))


def call(f,k,sd,discount):
    d=log(f/k)/sd+sd/2
    return 100*discount*(f*cdf(d)-k*cdf(d-sd))


previous=0
variances=[]
for sigma in (.01,.018):
    previous=exp(-.12)*previous-sigma**2*expm1(-.12)/.12
    variances.append(previous)
for i,e,s,u,strike in ((0,1,1.25,2.25,.04),(1,2,2.25,3.25,.04),
                        (0,1,1.25,1.75,.05),(1,2,2.25,3.75,.055)):
    f=1.04**(u-s)
    k=1+strike*(u-s)
    d=exp(-.025*u)
    b=-exp(-.06*(s-e))*expm1(-.06*(u-s))/.06
    p=call(f,k,b*sqrt(variances[i]),d)
    print("Expiry, start, end and strike:",e,s,u,strike,"payer and receiver:",p,p-100*d*(f-k))
print("Wrong curve receiver floor:",100*exp(-.025*2.25)*(1.04-exp(.025)))
for sigma in (.066342789040,.420814084779):
    v=2*sigma**2
    lag=call(1.04*exp(-2*v),1.06,sqrt(v),exp(-.025*5.25))
    holdout=call(1.04,1.06,sqrt(v),exp(-.025*3.25))
    print("Lagged premium and zero-lag holdout at sigma",sigma,":",lag,holdout)
