"""QuantLib 1.44 and independent forward-measure quadrature comparisons."""
import argparse
import csv
import io
from math import exp, expm1, log, pi, sqrt
import subprocess

import QuantLib as ql
from scipy.integrate import quad


def reference(a,sigma,t,s,u,ds,du,side,k):
    v=sigma*sqrt(t if a==0 else -expm1(-2*a*t)/(2*a))
    v*=((u-s) if a==0 else -expm1(-a*(u-s))/a)*exp(-a*(s-t))
    f=du/ds
    if not v or not k:
        return ds*max(0.,side*(f-k)),v
    z=(log(k/f)+v*v/2)/v

    def integrand(x):
        return max(0.,side*(f*exp(v*x-v*v/2)-k))*exp(-x*x/2)/sqrt(2*pi)

    # Truncated only in the negligible far tails for this test grid.
    z=max(-14.,min(14.,z))
    lo,hi=(z,14.) if side==1 else (-14.,z)
    return ds*quad(integrand,lo,hi,epsabs=1e-14)[0],v


def main(exe):
    today=ql.Date(15,1,2026)
    dc=ql.Actual365Fixed()
    horizons=[0,365,1095,2555,5475,10950]
    dates=[today+d for d in horizons]
    curves=[ql.FlatForward(today,r,dc) for r in (-.009,.035)]
    curves.append(ql.DiscountCurve(dates,[1.,.995,.970,.84,.64,.38],dc,ql.NullCalendar()))
    inputs=[]
    targets=[]
    for curve in curves:
        for a in (.025,.10,.70):
            for sigma in (.004,.020,.034):
                q=ql.HullWhite(ql.YieldTermStructureHandle(curve),a,sigma)
                for t,s,u in [(0.,0.,8.),(.25,.25,5.),(2.,2.,10.),(2.,4.,10.),(8.,11.,24.),(4.,6.,6.)]:
                    ds=curve.discount(s)
                    du=curve.discount(u)
                    for side in (1,-1):
                        for k in [.85*du/ds,du/ds,1.15*du/ds]:
                            args=(a,sigma,t,s,u,ds,du,side,k)
                            if t==s:
                                p=q.discountBondOption(side,k,t,u)
                            else:
                                p=None  # The Python wrapper exposes only the immediate-delivery overload.
                            inputs.append(args)
                            targets.append((*reference(*args),p))
    nq=sum(q is not None for _,_,q in targets)
    for a in (0.,1e-15,1e-8):
        for sigma in (0.,.01):
            for side in (1,-1):
                x=(a,sigma,2.,5.,10.,.85,.68,side,.80)
                inputs.append(x)
                targets.append((*reference(*x),None))
    payload=str(len(inputs))+"\n"+"\n".join(" ".join(map(str,row)) for row in inputs)+"\n"
    r=subprocess.run([exe],input=payload,text=True,check=True,capture_output=True)
    rows=list(csv.DictReader(io.StringIO(r.stdout)))
    assert len(rows)==len(targets)
    eq,er,ev=0.,0.,0.
    for row,(p,v,q) in zip(rows,targets):
        assert int(row["status"])==0,row
        price=float(row["price"])
        er=max(er,abs(price-p))
        ev=max(ev,abs(float(row["total_stddev"])-v))
        if q is not None:
            eq=max(eq,abs(price-q))
    assert eq<2e-11 and er<1e-12 and ev<1e-14,(eq,er,ev)
    print(f"{nq} QuantLib comparisons, max price error {eq:.8g}")
    print(f"{len(rows)} independent quadrature/limit comparisons, max price error {er:.8g}, width {ev:.8g}")


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    main(p.parse_args().exe)
