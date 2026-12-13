"""QuantLib 1.44 iterative GSR fits to dual-curve European swaption premiums."""
from itertools import product
from math import exp
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
today = q.Date(15, 1, 2026)
q.Settings.instance().evaluationDate = today
dc, act360, cal = q.Actual365Fixed(), q.Actual360(), q.NullCalendar()
index_tenor, fixed_tenor = q.Period(3, q.Months), q.Period(6, q.Months)
expiries = [today+q.Period(i,q.Years) for i in (1,2,4,6)]


def t(d):
    return dc.yearFraction(today,d)


def hs(seq):
    return [q.QuoteHandle(q.SimpleQuote(x)) for x in seq]


def helper(date, years, vol, strike, ix, disc):
    return q.SwaptionHelper(date,q.Period(years,q.Years),hs([vol])[0],ix,fixed_tenor,
                            act360,act360,disc,q.BlackCalibrationHelper.PriceError,
                            strike,100.,q.Normal)


def dump(f,h,disc,proj,ix,price):
    s=h.underlying()
    fixed,floating=s.fixedLeg(),s.floatingLeg()
    print(int(s.type()),t(h.swaptionExpiryDate()),s.nominal(),price,len(fixed),len(floating),file=f)
    for cf in fixed:
        d=cf.date()
        print(t(d),disc.discount(d),cf.amount(),file=f)
    for cf in floating:
        c=q.as_floating_rate_coupon(cf)
        a=ix.valueDate(c.fixingDate())
        b=ix.maturityDate(a)
        assert b==c.date(), (a,b,c.date())
        print(t(a),t(b),t(c.date()),proj.discount(a),proj.discount(b),disc.discount(c.date()),
              act360.yearFraction(a,b),c.accrualPeriod(),c.spread(),file=f)


cases=list(product((-.006,.032),(-.003,.011),(False,True)))
p=Path(__file__).resolve().parents[1]/"fixtures/gsr_dual_calibration.txt"
with p.open("w") as f:
    print(len(cases),file=f)
    for rate,basis,piecewise in cases:
        ys=(0,1,3,6,10,40)
        ds=[today+365*y for y in ys]
        disc=q.DiscountCurve(ds,[exp(-y*(rate+.004*min(y/6,1))) for y in ys],dc)
        proj=q.DiscountCurve(ds,[disc.discount(d)*exp(-y*(basis-.001*min(y,4))) for d,y in zip(ds,ys)],dc)
        dh,ph=map(q.YieldTermStructureHandle,(disc,proj))
        ix=q.IborIndex("Calibration Term 3M",index_tenor,0,q.USDCurrency(),cal,q.Unadjusted,False,act360,ph)
        kappa=[.035,.075,.045,.095] if piecewise else [.045]*4
        model=q.Gsr(dh,expiries[:-1],hs([.01]*4),hs(kappa),30.)
        engine=q.Gaussian1dSwaptionEngine(model,2048,8.5,True,False,dh)
        helpers=[helper(d,n,v,q.nullDouble(),ix,dh)
                 for d,n,v in zip(expiries,(4,3,5,4),(.0095,.0102,.0113,.0108))]
        for h in helpers:
            h.setPricingEngine(engine)
        model.calibrateVolatilitiesIterative(helpers,q.LevenbergMarquardt(1e-12,1e-12,1e-12),
                                             q.EndCriteria(200,20,1e-12,1e-12,1e-12))
        assert max(abs(h.marketValue()-h.modelValue()) for h in helpers)<3e-9
        print(len(helpers),3,file=f)
        print(*map(t,expiries[:-1]),file=f)
        print(*kappa,file=f)
        print(*list(model.params())[-len(helpers):],file=f)
        for h in helpers:
            dump(f,h,disc,proj,ix,h.marketValue())
        for months,length,bump in ((18,6,-.006),(36,2,.004),(78,3,.003)):
            d=today+q.Period(months,q.Months)
            h=helper(d,length,.01,q.nullDouble(),ix,dh)
            h=helper(d,length,.01,h.swaptionStrike()+bump,ix,dh)
            h.setPricingEngine(engine)
            dump(f,h,disc,proj,ix,h.modelValue())
print(len(cases),"QuantLib dual-curve iterative fits")
