"""Contiguous Markov-functional caplet smiles, QuantLib 1.44 reference."""
from itertools import product
from math import exp, sqrt
from pathlib import Path

import QuantLib as q

assert q.__version__=="1.44"
today=q.Date(15,1,2026)
q.Settings.instance().evaluationDate=today
cal,dc,ac=q.NullCalendar(),q.Actual365Fixed(),q.Actual360()
tenor=q.Period(6,q.Months)
cases=list(product((-.006,.027),(2,3),(False,True)))
p=Path(__file__).resolve().parents[1]/"fixtures/mf_curve.txt"
with p.with_suffix(".tmp").open("w") as out:
    print(len(cases),file=out)
    for rate,n,mix in cases:
        curve=q.YieldTermStructureHandle(q.FlatForward(today,rate,dc))
        ix=q.IborIndex("MF consecutive",tenor,0,q.USDCurrency(),cal,q.Unadjusted,False,ac,curve)
        dt=[today+365]
        for _ in range(n):
            dt.append(ix.maturityDate(dt[-1]))
        t=[dc.yearFraction(today,x) for x in dt]
        kappa=.11 if mix else 0.
        shift=.04
        w=(.65,.35) if mix else (1.,)
        ks=[-shift+.0005+i*.00025 for i in range(1600)]
        data=[]
        smiles=[]
        for i in range(n+1):
            end=dt[i+1] if i<n else ix.maturityDate(dt[-1])
            a=ac.yearFraction(dt[i],end)
            d=curve.discount(end)
            f=(curve.discount(dt[i])/d-1)/a
            fw=((f+shift)*.92,(f+shift)*(1+.08*.65/.35)) if mix else (f+shift,)
            sig=(.18+.01*i,.32+.01*i) if mix else (.22+.02*i,)
            v=[s*sqrt(t[i]) for s in sig]
            def pv(k,side):
                return sum(wi*q.blackFormula(side,k+shift,fi,si) for wi,fi,si in zip(w,fw,v))
            row=[]
            for k in ks:
                side=q.Option.Call if k>=f else q.Option.Put
                s=q.blackFormulaImpliedStdDev(side,k+shift,f+shift,pv(k,side))/sqrt(t[i]) if mix else sig[0]
                row.append(q.QuoteHandle(q.SimpleQuote(s)))
            smiles.append(row)
            data.append((f,a,d,fw,v))
        stripped=q.StrippedOptionlet(0,cal,q.Unadjusted,ix,dt,ks,smiles,dc,q.ShiftedLognormal,shift)
        vol=q.StrippedOptionletAdapter(stripped)
        vol.enableExtrapolation()
        settings=q.MarkovFunctionalSettings(640,7.5,64,2.e-6,5.e-9,0.,.5,q.MarkovFunctionalSettings.AdjustNone)
        model=q.MarkovFunctional(curve,kappa,[],[.01],q.OptionletVolatilityStructureHandle(vol),dt[:-1],ix,settings)
        engine=q.Gaussian1dCapFloorEngine(model,2048,8.5,True,False,curve)
        print(n,kappa,len(w),shift,file=out)
        print(*t,file=out)
        print(*w,file=out)
        for i,(f,a,d,fw,v) in enumerate(data[:n]):
            print(f,a,d,file=out)
            print(*(fi-shift for fi in fw),file=out)
            print(*v,file=out)
            for z in (-1.5,0.,1.5):
                r=model.forwardRate(dt[i],dt[i],z,ix)
                print(z,r,model.zerobond(dt[i+1],dt[i],z),model.zerobond(dt[n],dt[i],z),file=out)
            sched=q.Schedule(dt[i],dt[i+1],tenor,cal,q.Unadjusted,q.Unadjusted,q.DateGeneration.Forward,False)
            leg=q.IborLeg([100.],sched,ix,ac,q.Unadjusted,[0])
            for off in (-.01,0.,.01,.025):
                k=f+off
                cap=q.Cap(leg,[k]); floor=q.Floor(leg,[k])
                cap.setPricingEngine(engine); floor.setPricingEngine(engine)
                expected=100*a*d*sum(wi*q.blackFormula(q.Option.Call,k+shift,fi,si)
                                     for wi,fi,si in zip(w,fw,v))
                print(k,cap.NPV(),floor.NPV(),expected,file=out)
p.with_suffix(".tmp").replace(p)
print(len(cases),"multi-expiry QuantLib models")
