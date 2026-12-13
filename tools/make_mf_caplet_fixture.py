"""Compare to the actual QuantLib 1.44 one-reset MarkovFunctional model."""
from itertools import product
from math import erfc, log, sqrt
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
today=q.Date(15,1,2026)
q.Settings.instance().evaluationDate=today
cal,dc,ac=q.NullCalendar(),q.Actual365Fixed(),q.Actual360()


def cdf(z):
    return .5*erfc(-z/sqrt(2))


cases=list(product((-.006,.027),(1,2),(False,True)))
p=Path(__file__).resolve().parents[1]/"fixtures/mf_caplet.txt"
pending=p.with_suffix(".tmp")
with pending.open("w") as out:
    print(len(cases),file=out)
    for rate,year,mix in cases:
        curve=q.YieldTermStructureHandle(q.FlatForward(today,rate,dc))
        tenor=q.Period(6,q.Months)
        ix=q.IborIndex("MF6",tenor,0,q.USDCurrency(),cal,q.Unadjusted,False,ac,curve)
        expiry=today+365*year
        pay=ix.maturityDate(expiry)
        a=ac.yearFraction(expiry,pay)
        df=curve.discount(pay)
        f=(curve.discount(expiry)/df-1)/a
        shift=.04
        w=(.6,.4) if mix else (1.,)
        fw=((f+shift)*.91,(f+shift)*1.135) if mix else (f+shift,)
        vols=(.20,.34) if mix else (.25,)

        def black(k,t,side):
            return sum(qw*q.blackFormula(side,k+shift,fi,si*sqrt(t)) for qw,fi,si in zip(w,fw,vols))

        # Use a stripped surface to preserve displacement in the smile section.
        strikes=[-shift+.0005+i*.00025 for i in range(1600)]
        def smile(t):
            result=[]
            for k in strikes:
                side=q.Option.Call if k>=f else q.Option.Put
                price=black(k,t,side)
                v=q.blackFormulaImpliedStdDev(side,k+shift,f+shift,price)/sqrt(t) if mix else vols[0]
                result.append(q.QuoteHandle(q.SimpleQuote(v)))
            return result
        stripped=q.StrippedOptionlet(0,cal,q.Unadjusted,ix,[expiry,expiry+365],strikes,
                                      [smile(year),smile(year+1)],dc,q.ShiftedLognormal,shift)
        vol=q.StrippedOptionletAdapter(stripped)
        vol.enableExtrapolation()
        vh=q.OptionletVolatilityStructureHandle(vol)
        settings=q.MarkovFunctionalSettings(768,7.5,64,2.e-6,5.e-9,0.,.5,q.MarkovFunctionalSettings.AdjustNone)
        model=q.MarkovFunctional(curve,.04,[],[.01],vh,[expiry],ix,settings)
        engine=q.Gaussian1dCapFloorEngine(model,2048,8.5,True,False,curve)
        schedule=q.Schedule(expiry,pay,tenor,cal,q.Unadjusted,q.Unadjusted,q.DateGeneration.Forward,False)
        leg=q.IborLeg([100.],schedule,ix,ac,q.Unadjusted,[0])
        print(f,a,df,shift,len(w),file=out)
        for v in (w,[fi-shift for fi in fw],[si*sqrt(year) for si in vols]):
            print(*v,file=out)
        for x in (-2.,-1.,0.,1.,2.):
            r=model.forwardRate(expiry,expiry,x,ix)
            print(x,r,model.zerobond(pay,expiry,x),file=out)
        for off in (-.020,-.012,-.006,0.,.006,.012,.024,.045):
            k=f+off
            cap,floor=q.Cap(leg,[k]),q.Floor(leg,[k])
            cap.setPricingEngine(engine)
            floor.setPricingEngine(engine)
            survival=sum(wi*cdf((log(fi/(k+shift))-.5*si*si*year)/(si*sqrt(year)))
                         for wi,fi,si in zip(w,fw,vols))
            print(k,cap.NPV(),floor.NPV(),100*a*df*black(k,year,q.Option.Call),survival,file=out)
pending.replace(p)
print(len(cases),"Markov-functional caplet calibrations")
