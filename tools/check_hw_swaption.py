"""Matched QuantLib Jamshidian inputs and independent forward-measure integration."""
import argparse
import csv
import io
from math import exp, expm1, pi, sqrt
from pathlib import Path
import subprocess

import QuantLib as ql
from scipy.integrate import quad
from scipy.optimize import brentq


def direct(a,sigma,exercise,start,times,df_start,dfs,nominal,coupons,side):
    amplitudes=coupons[:]
    amplitudes[-1]+=nominal
    vol=sigma*sqrt(exercise if a==0 else -expm1(-2*a*exercise)/(2*a))*exp(-a*(start-exercise))
    widths=[vol*((t-start) if a==0 else -expm1(-a*(t-start))/a) for t in times]

    def underlying(x):
        return nominal-sum(c*d/df_start*exp(w*x-w*w/2) for c,d,w in zip(amplitudes,dfs,widths))

    l,r=-14.,14.
    if underlying(l)*underlying(r)<0:
        root=brentq(underlying,l,r)
        l,r=(l,root) if side==1 else (root,r)
    price=df_start*quad(lambda x:max(0.,side*underlying(x))*exp(-x*x/2)/sqrt(2*pi),l,r,epsabs=1e-12)[0]
    parity=nominal*df_start-sum(c*d for c,d in zip(amplitudes,dfs))
    return price,parity


def main(exe,write):
    today=ql.Date(15,1,2026)
    ql.Settings.instance().evaluationDate=today
    dc,cal=ql.Actual365Fixed(),ql.NullCalendar()
    ds=[today+ql.Period(y,ql.Years) for y in [0,3,7,12,25]]
    curves=[ql.FlatForward(today,r,dc) for r in [-.005,.038]]
    curves.append(ql.DiscountCurve(ds,[1.,.94,.82,.72,.45],dc,cal))
    tasks,refs=[],[]
    for curve in curves:
        h=ql.YieldTermStructureHandle(curve)
        index=ql.IborIndex("qf6m",ql.Period(6,ql.Months),0,ql.USDCurrency(),cal,ql.Unadjusted,False,dc,h)
        for expiry_years in [1,3]:
            exercise=today+ql.Period(expiry_years,ql.Years)
            t=dc.yearFraction(today,exercise)
            for delay in [0,3]:
                start=exercise+ql.Period(delay,ql.Months)
                u=dc.yearFraction(today,start)
                for years in [3,9]:
                    end=start+ql.Period(years,ql.Years)
                    fixed=ql.Schedule(start,end,ql.Period(ql.Annual),cal,ql.Unadjusted,ql.Unadjusted,
                                      ql.DateGeneration.Backward,False)
                    floating=ql.Schedule(start,end,ql.Period(ql.Semiannual),cal,ql.Unadjusted,ql.Unadjusted,
                                         ql.DateGeneration.Backward,False)
                    for a,sigma in [(.06,.014),(.23,.028)]:
                        engine=ql.JamshidianSwaptionEngine(ql.HullWhite(h,a,sigma))
                        for coupon in [.004,.032,.07]:
                            for side in [1,-1]:
                                swap=ql.VanillaSwap(side,100.,fixed,coupon,dc,floating,index,0.,dc,ql.Unadjusted)
                                swaption=ql.Swaption(swap,ql.EuropeanExercise(exercise))
                                swaption.setPricingEngine(engine)
                                p=swaption.NPV()
                                coupons=[cf.amount() for cf in swap.fixedLeg()]
                                times=[dc.yearFraction(today,cf.date()) for cf in swap.fixedLeg()]
                                discounts=[curve.discount(x) for x in times]
                                df0=curve.discount(start)
                                rows=[(a,sigma,t,u,df0,100.,side,len(coupons)),*zip(times,discounts,coupons)]
                                tasks.append("\n".join(" ".join(map(str,row)) for row in rows))
                                refs.append((p,*direct(a,sigma,t,u,times,df0,discounts,100.,coupons,side)))
    payload=str(len(tasks))+"\n"+"\n".join(tasks)+"\n"
    r=subprocess.run([exe],input=payload,text=True,capture_output=True,check=True)
    rows=list(csv.DictReader(io.StringIO(r.stdout)))
    assert len(rows)==len(refs)
    err=[0.]*3
    for row,(p,q,pv) in zip(rows,refs):
        assert int(row["status"])==0,row
        x=float(row["price"])
        err=[max(y,abs(z)) for y,z in zip(err,[x-p,x-q,float(row["payer_swap_pv"])-pv])]
    print(len(rows),"matched swaptions; max QuantLib, quadrature and swap PV error",err)
    assert err[0]<1.e-6 and err[1]<1.e-10 and err[2]<1.e-10
    if write:
        write.write_text("4\n"+"\n".join(tasks[i] for i in (24,25,106,107))+"\n")


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    a=p.parse_args()
    main(a.exe,a.write)
