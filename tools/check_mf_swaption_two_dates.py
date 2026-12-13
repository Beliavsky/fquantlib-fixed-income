"""Independent two-date state-zero check; standard library only."""
from math import erfc, exp, sqrt

t, u, end, kappa = 1., 2., 3., .15
d1, d2, dh = (exp(.01*x) for x in (t,u,end))
shift, s1, s2 = .04, .31, .42
f1, f2 = (d1-dh)/(d2+dh), d2/dh-1
rho = exp(-kappa*(u-t))*sqrt((1-exp(-2*kappa*t))/(1-exp(-2*kappa*u)))
a0, a1 = 2-shift, f2+shift
load = s2*rho
cdf = lambda z: .5*erfc(-z/sqrt(2))
tail = (a0*.5+a1*cdf(load))/(a0+a1)
annuity = a0+a1*exp(-load**2/2)
# An explicit two-lognormal mixture with the same weighted forward.
weights = (.7,.3)
means = ((f1+shift)*.9,(f1+shift)*(1+.1*.7/.3))
deviations = (s1,.47)
def digital(k):
    from math import log
    return sum(w*cdf(-(log(k/m)+s*s/2)/s) for w,m,s in zip(weights,means,deviations))
def rate(p):
    lo,hi=0.,1.
    for _ in range(60):
        mid=(lo+hi)/2
        if digital(mid)>p: lo=mid
        else: hi=mid
    return (lo+hi)/2-shift
r=rate(tail)
print("tail, rate, naive rate", tail,r,rate(.5))
print("exercise-to-terminal bond",1/(1+annuity*r))
print("exercise-to-intermediate bond",(annuity-1)/(1+annuity*r))
