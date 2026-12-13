"""Independent Gaussian expectation for the wide-grid reference stress."""
from datetime import date
from math import exp, sqrt, pi

today = date(2026,1,15)
dates = [date(2027+i,1,15) for i in range(5)]
t = [(d-today).days/365 for d in dates]
ac = [(e-s).days/360 for s,e in zip(dates,dates[1:])]
a,sigma,rate,strike = .2,.025,.027,-.02
df = [exp(-rate*x) for x in t]
sd = sigma*sqrt((1-exp(-2*a*t[0]))/(2*a))
loads = [sd*(exp(-a*(x-t[0]))-exp(-a*(t[-1]-t[0])))/a for x in t]

def payoff(z,side):
    bp = [d*exp(l*z-l*l/2) for d,l in zip(df,loads)]
    return max(side*(bp[0]-df[-1]-strike*sum(u*v for u,v in zip(ac,bp[1:]))),0)*exp(-z*z/2)/sqrt(2*pi)

for side in (1,-1):
    n=100000
    dx=18/n
    values=(payoff(-9+i*dx,side)*(1 if i in (0,n) else 2 if i%2==0 else 4) for i in range(n+1))
    print(side,100*dx/3*sum(values))
