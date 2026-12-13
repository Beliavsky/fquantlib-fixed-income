"""Dated single-curve term structures and European GSR swaptions, QuantLib 1.44."""
from itertools import product
from math import exp
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
today = q.Date(15, 1, 2026)
q.Settings.instance().evaluationDate = today
q.Settings.instance().enforcesTodaysHistoricFixings = False
cal = q.NullCalendar()
dc = q.Actual365Fixed()
act360 = q.Actual360()
knots = [today + 365, today + 821]
horizons = (8.,30.)


def t(d):
    return dc.yearFraction(today,d)


def hs(xs):
    return [q.QuoteHandle(q.SimpleQuote(x)) for x in xs]


def curve(base, tilted):
    if not tilted:
        return q.FlatForward(today,base,dc)
    years = (0,1,3,6,10,40)
    dfs = [exp(-y*(base + .005*min(y/5,1))) for y in years]
    return q.DiscountCurve([today+365*y for y in years],dfs,dc)


cases=[]
for tilted, rate, start_lag, exercise_days, length, shift, scenario in product(
        (False,True),(-.007,.037),(0,3),(365,638),(2,4),(-.008,.009),range(2)):
    kappa,sigma=(([0.,.13,.04],[.010,.018,.006]) if scenario==0
                 else ([.055,.055,.055],[.012,.012,.012]))
    yield_curve=curve(rate,tilted)
    handle=q.YieldTermStructureHandle(yield_curve)
    expiry=today+exercise_days
    start=expiry+q.Period(start_lag,q.Months)
    end=start+q.Period(length,q.Years)
    schedule=q.Schedule(start,end,q.Period(6,q.Months),cal,q.Unadjusted,q.Unadjusted,q.DateGeneration.Backward,False)
    index=q.IborIndex("Fixture 6M",q.Period(6,q.Months),0,q.USDCurrency(),cal,q.Unadjusted,False,act360,handle)
    fixed_accrual=[act360.yearFraction(a,b) for a,b in zip(list(schedule),list(schedule)[1:])]
    nominal=100.
    fixed=sum(a*yield_curve.discount(d) for a,d in zip(fixed_accrual,list(schedule)[1:]))
    atmf=(yield_curve.discount(start)-yield_curve.discount(end))/fixed
    strike=atmf+shift
    prices=[]
    vs=[]
    means=[]
    for h in horizons:
        model=q.Gsr(handle,knots,hs(sigma),hs(kappa),h)
        proc=model.stateProcess()
        vs.append(proc.variance(0.,0.,t(expiry)))
        means.append(proc.expectation(0.,0.,t(expiry)))
        engine=q.Gaussian1dSwaptionEngine(model,4096,8.5,True,False)
        for side in (q.VanillaSwap.Payer,q.VanillaSwap.Receiver):
            swap=q.VanillaSwap(side,nominal,schedule,strike,act360,schedule,index,0.,act360,q.Unadjusted,True)
            option=q.Swaption(swap,q.EuropeanExercise(expiry))
            option.setPricingEngine(engine)
            prices.append(option.NPV())
    header=[t(expiry),t(start),yield_curve.discount(start),nominal,len(fixed_accrual),scenario]
    payments=list(schedule)[1:]
    cases.append([header,list(map(t,knots)),kappa,sigma,list(map(t,payments)),
                  [yield_curve.discount(d) for d in payments],
                  [strike*nominal*a for a in fixed_accrual], vs,means,prices])

with (Path(__file__).resolve().parents[1]/"fixtures"/"gsr_swaption.txt").open("w") as f:
    print(len(cases),*horizons,file=f)
    for case in cases:
        for row in case:
            print(*row,file=f)
print(len(cases),"dated QuantLib cases on two numeraires")
