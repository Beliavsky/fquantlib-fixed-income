"""Independent static replication for a synthetic nonflat normal CMS smile."""
import math
import numpy as np
from scipy.integrate import quad
from scipy.special import ndtr

f, t, alpha, rate = .031, 2., .03, .027
strikes=np.array([-.10,.01,.031,.05,.16])
vols=np.array([.020,.014,.010,.011,.018])
lo, hi = strikes[0], strikes[-1]
payment=912/365
swap_times=np.arange(3.,13.)
discount=np.exp(-rate*swap_times)
g=lambda time: -np.expm1(-alpha*(time-t))/alpha
gbar=np.dot(discount,g(swap_times))
slope=(gbar-discount.sum()*g(payment))/(discount[-1]*g(swap_times[-1])+f*gbar)
def otm(k):
    s=np.interp(k,strikes,vols)*math.sqrt(t)
    d=abs(k-f)/s
    return s*math.exp(-.5*d*d)/math.sqrt(2*math.pi)-abs(k-f)*ndtr(-d)
def integral(a,b):
    points=[k for k in strikes if a<k<b]
    return quad(otm,a,b,points=points,epsabs=1e-15,epsrel=1e-12)[0]
adj=2*slope*integral(lo,hi)
c,floor=.043,.018
caplet=(1+slope*(c-f))*otm(c)+2*slope*integral(c,hi)
floorlet=(1+slope*(floor-f))*otm(floor)-2*slope*integral(lo,floor)
print(f"{slope:.17g} {adj:.17g} {caplet:.17g} {floorlet:.17g} {f+adj-caplet+floorlet:.17g}")
