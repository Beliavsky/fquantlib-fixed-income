"""Generate synthetic QuantLib 1.44 TreeSwaptionEngine fixtures."""
from itertools import product
from pathlib import Path
import math
import QuantLib as ql


def row(out, values):
    print(*(f"{x:.17g}" if isinstance(x,float) else x for x in values), file=out)


def main():
    if ql.__version__!="1.44":
        raise RuntimeError("QuantLib 1.44 needed to regenerate the fixture")
    asof=ql.Date(2,ql.January,2024)
    ql.Settings.instance().evaluationDate=asof
    cal=ql.WeekendsOnly()
    dc=ql.Actual365Fixed()
    days=[asof,asof+366,asof+1096,asof+2557,asof+3653]
    datesfixed=ql.Schedule(asof+366,asof+2557,ql.Period(1,ql.Years),cal,ql.ModifiedFollowing,
                          ql.ModifiedFollowing,ql.DateGeneration.Forward,False)
    datesfloat=ql.Schedule(datesfixed[0],datesfixed[-1],ql.Period(6,ql.Months),cal,ql.ModifiedFollowing,
                          ql.ModifiedFollowing,ql.DateGeneration.Forward,False)
    dates=sorted(set(list(datesfixed)+list(datesfloat)))
    clock=[dc.yearFraction(asof,d) for d in dates]
    anchor=[dc.yearFraction(asof,d) for d in days]
    cases=list(product((-.015,.023),(.04,.22),(.008,.021),(-.012,.021,.042),(1,-1),(32,160)))
    cases = [(0,*c) for c in cases]+[(1,*c) for c in
             product((.023,),(.04,.22),(.10,.30),(.021,.042),(1,-1),(32,160))]
    path=Path(__file__).resolve().parents[1]/"fixtures"/"hw_bermudan.txt"
    with path.open("w",encoding="utf-8",newline="\n") as out:
        print("# QuantLib 1.44 Hull-White Bermudan swaptions, unit notional",file=out)
        row(out,[len(cases)])
        for bk,rate,a,sigma,k,side,steps in cases:
            discounts=[math.exp(-t*(rate+i*.002)) for i,t in enumerate(anchor)]
            yts=ql.YieldTermStructureHandle(ql.DiscountCurve(days,discounts,dc))
            index=ql.IborIndex("SyntheticAligned6M",ql.Period(6,ql.Months),0,ql.EURCurrency(),cal,
                               ql.ModifiedFollowing,False,ql.Actual360(),yts)
            swap=ql.VanillaSwap(ql.VanillaSwap.Payer if side==1 else ql.VanillaSwap.Receiver,1.,
                               datesfixed,k,dc,datesfloat,index,0.,index.dayCounter(),
                               ql.Unadjusted)
            listed=[datesfixed[0],datesfixed[2],datesfixed[4]]
            option=ql.Swaption(swap,ql.BermudanExercise(listed))
            model=(ql.BlackKarasinski if bk else ql.HullWhite)(yts,a,sigma)
            engine=ql.TreeSwaptionEngine(model,ql.TimeGrid(clock,steps))
            option.setPricingEngine(engine)
            europ=ql.Swaption(swap,ql.EuropeanExercise(listed[0]))
            europ.setPricingEngine(engine)
            cash={c.date():c.amount() for c in swap.fixedLeg()}
            row(out,[len(days),len(dates),side,steps,bk,a,sigma,option.NPV(),europ.NPV()])
            row(out,anchor)
            row(out,discounts)
            row(out,clock)
            row(out,[cash.get(d,0.) for d in dates])
            row(out,[1 if d in listed else 0 for d in dates])
    print(path)


if __name__=="__main__":
    main()
