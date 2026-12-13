"""QuantLib G2 reference cases and separate nested Gaussian integration."""
import argparse
import csv
import io
from math import exp, pi, sqrt
from pathlib import Path
import subprocess

import QuantLib as ql
from scipy.integrate import quad
from scipy.optimize import brentq


def nested(params,e,s,ts,df0,dfs,cash,side):
    a,sigma,b,eta,rho=params
    # Independent covariance integration, followed by numerical integration of the payoff itself.
    vx=quad(lambda u:sigma*sigma*exp(-2*a*(e-u)),0,e)[0]
    vy=quad(lambda u:eta*eta*exp(-2*b*(e-u)),0,e)[0]
    cov=quad(lambda u:rho*sigma*eta*exp(-(a+b)*(e-u)),0,e)[0]
    load_x=[quad(lambda u:exp(-a*u),s-e,t-e)[0] for t in ts]
    load_y=[quad(lambda u:exp(-b*u),s-e,t-e)[0] for t in ts]
    cx=[x*sqrt(vx)+y*cov/sqrt(vx) for x,y in zip(load_x,load_y)]
    cy=[y*sqrt(vy-cov*cov/vx) for y in load_y]
    norm=1/sqrt(2*pi)
    a0=[c*d/df0*exp(-(x*x+y*y)/2) for c,d,x,y in zip(cash,dfs,cx,cy)]
    a0[-1]+=100*dfs[-1]/df0*exp(-(cx[-1]**2+cy[-1]**2)/2)

    def inner(x):
        c=[z*exp(l*x) for z,l in zip(a0,cx)]

        def payoff(y):
            return 100-sum(q*exp(l*y) for q,l in zip(c,cy))

        lo,hi=-12.,12.
        if payoff(lo)*payoff(hi)<0:
            split=brentq(payoff,lo,hi)
            lo,hi=(lo,split) if side==1 else (split,hi)
        return quad(lambda y: max(side*payoff(y),0)*norm*exp(-y*y/2),lo,hi,epsabs=1e-11)[0]*norm*exp(-x*x/2)

    return df0*quad(inner,-12,12,epsabs=1e-10)[0]


def main(exe,write):
    t=ql.Date(15,1,2026)
    ql.Settings.instance().evaluationDate=t
    dc,cal=ql.Actual365Fixed(),ql.NullCalendar()
    dates=[t+ql.Period(y,ql.Years) for y in [0,3,8,15,25]]
    curves=[ql.FlatForward(t,r,dc) for r in [-.006,.038]]
    curves.append(ql.DiscountCurve(dates,[1.,.94,.80,.63,.4],dc,cal))
    tasks,refs=[],[]
    for curve in curves:
        h=ql.YieldTermStructureHandle(curve)
        index=ql.IborIndex("g26m",ql.Period(6,ql.Months),0,ql.USDCurrency(),cal,ql.Unadjusted,False,dc,h)
        for pars in [(.08,.015,.27,.021,-.72),(.17,.024,.06,.011,.45)]:
            model=ql.G2(h,*pars)
            engine=ql.G2SwaptionEngine(model,10,256)
            for ex_years in [1,4]:
                ex=t+ql.Period(ex_years,ql.Years)
                e=dc.yearFraction(t,ex)
                for bond_years in [1,5,12]:
                    u=e+bond_years
                    de,du=curve.discount(e),curve.discount(u)
                    for side in [1,-1]:
                        for strike in [.86*du/de,du/de,1.12*du/de]:
                            rows=[("bond",*pars,side),(e,u,de,du,strike)]
                            tasks.append("\n".join(" ".join(map(str,row)) for row in rows))
                            refs.append(("bond",model.discountBondOption(side,strike,e,u)))
                for years in [4,9]:
                    for delay in [0,3]:
                        s=ex+ql.Period(delay,ql.Months)
                        u=dc.yearFraction(t,s)
                        end=s+ql.Period(years,ql.Years)
                        fixed=ql.Schedule(s,end,ql.Period(ql.Annual),cal,ql.Unadjusted,ql.Unadjusted,
                                          ql.DateGeneration.Backward,False)
                        floating=ql.Schedule(s,end,ql.Period(ql.Semiannual),cal,ql.Unadjusted,ql.Unadjusted,
                                             ql.DateGeneration.Backward,False)
                        for side in [1,-1]:
                            for coupon in [.008,.043]:
                                swap=ql.VanillaSwap(side,100.,fixed,coupon,dc,floating,index,0.,dc,ql.Unadjusted)
                                times=[dc.yearFraction(t,c.date()) for c in swap.fixedLeg()]
                                cash=[c.amount() for c in swap.fixedLeg()]
                                dfs=[curve.discount(x) for x in times]
                                df0=curve.discount(s)
                                rows=[("swaption",*pars,side),(e,u,df0,100.,len(cash)),*zip(times,dfs,cash)]
                                if delay==0:
                                    swaption=ql.Swaption(swap,ql.EuropeanExercise(ex))
                                    swaption.setPricingEngine(engine)
                                    refs.append(("swaption",swaption.NPV()))
                                elif years==4 and coupon==.008 and side==1:
                                    refs.append(("forward",nested(pars,e,u,times,df0,dfs,cash,side)))
                                else:
                                    continue
                                tasks.append("\n".join(" ".join(map(str,row)) for row in rows))
    payload=str(len(tasks))+"\n"+"\n".join(tasks)+"\n"
    r=subprocess.run([exe],input=payload,text=True,capture_output=True,check=True)
    rows=list(csv.DictReader(io.StringIO(r.stdout)))
    assert len(rows)==len(refs)
    errors={"bond":0.,"swaption":0.,"forward":0.}
    for row,(kind,p) in zip(rows,refs):
        assert int(row["status"])==0,row
        errors[kind]=max(errors[kind],abs(float(row["price"])-p))
    print([(k,sum(x[0]==k for x in refs),v) for k,v in errors.items()])
    assert errors["bond"]<1e-10 and errors["swaption"]<2e-4 and errors["forward"]<1e-9
    if write:
        inds=[0,19,18,27]
        write.write_text(str(len(inds))+"\n"+"\n".join(tasks[i] for i in inds)+"\n")


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    a=p.parse_args()
    main(a.exe,a.write)
