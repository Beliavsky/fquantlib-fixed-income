"""Independent continuous-state two-date rollback, Python standard library."""
from math import erfc, exp, log, pi, sqrt
from statistics import NormalDist

t,u,H,kappa=1.,2.,3.,.15
D1,D2,DH=(exp(.01*x) for x in (t,u,H))
f1,f2=(D1-DH)/(D2+DH),D2/DH-1
shift,s1,s2=.04,.31,.42
rho=exp(-kappa*(u-t))*sqrt((1-exp(-2*kappa*t))/(1-exp(-2*kappa*u)))
sd=sqrt(1-rho*rho)
load=rho*s2
a0,a1=2-shift,f2+shift
Phi=lambda z:.5*erfc(-z/sqrt(2))
N=NormalDist()

def payoff(z,k,side):
    a=a0+a1*exp(load*z-load**2/2)
    # Annuity-weighted CDF at z, not the terminal-measure CDF.
    p=(a0*Phi(z)+a1*Phi(z-load))/(a0+a1)
    p=min(1-1e-16,max(1e-50,p))
    r1=(f1+shift)*exp(s1*N.inv_cdf(p)-s1*s1/2)-shift
    immediate=side*a*(r1-k)
    f=a1*exp(load*z-load**2/2)
    kp=k+shift
    if kp<=0:
        later=(f-kp) if side>0 else 0.
    else:
        std=s2*sd
        d1=log(f/kp)/std+std/2
        d2=d1-std
        later=side*(f*Phi(side*d1)-kp*Phi(side*d2))
    return max(immediate,later)*exp(-z*z/2)/sqrt(2*pi)

for k in (-.01,0.,.02):
    for side in (1,-1):
        n=20000
        dx=18/n
        terms=(payoff(-9+i*dx,k,side)*(1 if i in (0,n) else 2 if i%2==0 else 4) for i in range(n+1))
        print(k,side,100*DH*dx/3*sum(terms))
