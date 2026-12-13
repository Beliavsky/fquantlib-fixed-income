"""Black-Karasinski calibration and held-out swaption premiums from QuantLib 1.44."""
from pathlib import Path
from math import exp
import QuantLib as q

assert q.__version__=="1.44"
today=q.Date(15,1,2026)
q.Settings.instance().evaluationDate=today
cal,dc,ac=q.NullCalendar(),q.Actual365Fixed(),q.Actual360()
yr=q.Period(1,q.Years)
anchors=[today]+[cal.advance(today,i*yr,q.Unadjusted) for i in (1,3,7,12)]
t=[dc.yearFraction(today,d) for d in anchors]
dest=Path(__file__).resolve().parent.parent/"fixtures/bk_calibration.txt"
panels=[(.026,.0000,.078,.215),(.038,.0006,.192,.331)]
train=[(1,2,0.,1),(1,5,.005,-1),(2,3,-.004,1),(3,5,0.,-1),(4,4,.004,1),(5,5,-.003,-1)]
test=[(1,4,0.,1),(2,5,0.,-1),(3,3,0.,1),(4,6,-.002,-1)]
steps=32
with dest.with_suffix(".tmp").open("w") as out:
    print(len(panels),file=out)
    for rate,slope,a,sigma in panels:
        d=[exp(-(rate+slope*x)*x) for x in t]
        curve=q.YieldTermStructureHandle(q.DiscountCurve(anchors,d,dc))
        ix=q.IborIndex("BK calibration",yr,0,q.USDCurrency(),cal,q.Unadjusted,False,ac,curve)
        model=q.BlackKarasinski(curve,a,sigma)
        print(len(t),len(train),len(test),steps,a,sigma,file=out)
        print(*t,file=out)
        print(*d,file=out)
        for i,(start,tenor,off,side) in enumerate(train+test):
            startdate=cal.advance(today,start*yr,q.Unadjusted)
            enddate=cal.advance(today,(start+tenor)*yr,q.Unadjusted)
            sched=q.Schedule(startdate,enddate,yr,cal,q.Unadjusted,q.Unadjusted,q.DateGeneration.Forward,False)
            listed=list(sched)
            clock=[dc.yearFraction(today,d) for d in listed]
            tau=[ac.yearFraction(d,e) for d,e in zip(listed,listed[1:])]
            fair=(curve.discount(startdate)-curve.discount(enddate))/sum(w*curve.discount(x) for w,x in zip(tau,listed[1:]))
            strike=fair+off
            payer=q.VanillaSwap.Payer if side>0 else q.VanillaSwap.Receiver
            underlying=q.VanillaSwap(payer,1.,sched,strike,ac,sched,ix,0.,ac)
            dates=[listed[0]] if i<len(train) else [listed[0],listed[2]]
            exercise=q.EuropeanExercise(dates[0]) if len(dates)==1 else q.BermudanExercise(dates)
            sw=q.Swaption(underlying,exercise)
            sw.setPricingEngine(q.TreeSwaptionEngine(model,q.TimeGrid(clock,steps)))
            print(len(listed),side,sw.NPV(),.005+.001*(i%3),file=out)
            print(*clock,file=out)
            print(0.,*(strike*w for w in tau),file=out)
            print(*(int(x in dates) for x in listed),file=out)
dest.with_suffix(".tmp").replace(dest)
