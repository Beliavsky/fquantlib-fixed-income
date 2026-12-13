"""Synthetic matched-pillar mixed SOFR curve panels from QuantLib 1.44."""
from pathlib import Path
import math
import QuantLib as ql
from make_sofr_futures_fixture import day, row, boundaries

ROOT=Path(__file__).resolve().parents[1]


def panel(out, lag, rate, buffer):
    asof=ql.Date(12,7,2024)
    ql.Settings.instance().evaluationDate=asof
    ql.IndexManager.instance().clearHistories()
    dc=ql.Actual365Fixed()
    cal=ql.Sofr().fixingCalendar()
    idx=ql.Sofr()
    specs=[(1,7,2024),(1,9,2024),(1,10,2024),(3,9,2024),(3,12,2024),(3,3,2025),
           (3,6,2025),(3,9,2025)]
    fd=boundaries(ql.Date(1,7,2024),ql.Date(1,8,2024))
    fix=[rate+(i%3)*.001 for i,d in enumerate(fd[:-1]) if d<asof]
    idx.addFixings(fd[:len(fix)],fix)
    prices=[100*(1-rate-.00052*i+.0007*math.sin(i)) for i in range(len(specs))]
    c=[.00007*i for i in range(len(specs))]
    fhs=[ql.SofrFutureRateHelper(p,m,y,ql.Monthly if k==1 else ql.Quarterly,ca)
         for (k,m,y),p,ca in zip(specs,prices,c)]
    maturity=fhs[-1].maturityDate()
    tenors=["3M","1Y","15M","18M","2Y","3Y","5Y","10Y","20Y","30Y"]
    swaps=[rate+.0059+.00024*i for i in range(len(tenors))]
    ohs=[ql.OISRateHelper(2,ql.Period(t),r,idx,paymentLag=lag,paymentCalendar=cal)
         for t,r in zip(tenors,swaps)]
    # Fixing/accrual cutoffs must not be driven by later payments.
    flags=[3 if h.maturityDate()<=maturity else (2 if h.maturityDate()<=maturity+buffer else 1) for h in ohs]
    curve=ql.PiecewiseLogLinearDiscount(asof,fhs+[h for h,m in zip(ohs,flags) if m==1],dc)
    curve.discount(ohs[-1].pillarDate())
    row(out,[day(asof),len(fhs),len(ohs),buffer])
    fs=list(zip(fhs,specs,prices,c))
    for j,(h,(k,_,_),p,ca) in reversed(list(enumerate(fs))):
        start,end=h.earliestDate(),h.maturityDate()
        dates=boundaries(start,end)
        if k==1:
            assert dates[-1]==end
        known=fix if j==0 else []
        row(out,[k,day(start),day(end),len(dates),len(known),p,ca,curve.discount(end)])
        row(out,map(day,dates))
        if known:
            row(out,known)
    handle=ql.YieldTermStructureHandle(curve)
    for h,r,flag in reversed(list(zip(ohs,swaps,flags))):
        src=h.swap()
        dates=list(src.fixedSchedule())
        assert dates==list(src.floatingSchedule())
        pay=[x.date() for x in src.fixedLeg()]
        tau=[src.fixedDayCount().yearFraction(x,y) for x,y in zip(dates,dates[1:])]
        independent=ql.OvernightIndexedSwap(ql.OvernightIndexedSwap.Payer,1.,src.fixedSchedule(),r,
                                            src.fixedDayCount(),ql.Sofr(handle),0.,lag,ql.Following,cal)
        independent.setPricingEngine(ql.DiscountingSwapEngine(handle))
        assert [x.date() for x in independent.fixedLeg()]==pay
        row(out,[len(pay),flag,r,independent.fairRate(),curve.discount(pay[-1])])
        row(out,map(day,dates))
        row(out,map(day,pay))
        row(out,tau)
    queries=[asof+i for i in (1,7,30,75,110,140,270,415,460,550,730,1000,3650,7777)]
    row(out,[len(queries)])
    for d in queries:
        row(out,[day(d),curve.discount(d)])


if __name__=="__main__":
    if ql.__version__!="1.44":
        raise RuntimeError("Fixture production requires QuantLib 1.44")
    cases=[(lag,r,b) for lag in (0,3) for r in (-.012,.041) for b in (0,35)]
    with (ROOT/"fixtures"/"combined_sofr.txt").open("w",encoding="utf-8",newline="\n") as out:
        print("# QuantLib 1.44 mixed SR1/SR3 and OIS curves; synthetic quotes",file=out)
        row(out,[len(cases)])
        for c in cases:
            panel(out,*c)
