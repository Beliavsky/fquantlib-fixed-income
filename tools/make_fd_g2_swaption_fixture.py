"""QuantLib 1.44 finite-difference G2++ swaption benchmarks."""
from itertools import product
from pathlib import Path
import QuantLib as q

assert q.__version__ == "1.44"
today = q.Date(15, 1, 2026)
q.Settings.instance().evaluationDate = today
cal, dc, ac = q.NullCalendar(), q.Actual365Fixed(), q.Actual360()
yr = q.Period(1, q.Years)
cases = list(product((-.006,.027),(-.65,0.,.55)))
dest=Path(__file__).resolve().parents[1]/"fixtures/fd_g2_swaption.txt"
with dest.with_suffix(".tmp").open("w") as out:
    print(len(cases),file=out)
    for rate,rho in cases:
        a,sigma,b,eta=.08,.013,.31,.018
        curve = q.YieldTermStructureHandle(q.FlatForward(today,rate,dc))
        model = q.G2(curve,a,sigma,b,eta,rho)
        engine = q.FdG2SwaptionEngine(model,400,201,201,2,1.e-8)
        ibor = q.IborIndex("FD test",yr,0,q.USDCurrency(),cal,q.Unadjusted,False,ac,curve)
        d = [cal.advance(today,i*yr,q.Unadjusted) for i in range(1,6)]
        sched = q.Schedule(d[0],d[-1],yr,cal,q.Unadjusted,q.Unadjusted,q.DateGeneration.Forward,False)
        print(a,sigma,b,eta,rho,file=out)
        print(*(dc.yearFraction(today,x) for x in d),file=out)
        print(*(curve.discount(x) for x in d),file=out)
        print(*(ac.yearFraction(s,e) for s,e in zip(d,d[1:])),file=out)
        for strike in (-.004,.027):
            pv=[]
            for dates in ([d[0]],[d[0],d[1],d[3]]):
                for side in (q.VanillaSwap.Payer,q.VanillaSwap.Receiver):
                    swap=q.VanillaSwap(side,100.,sched,strike,ac,sched,ibor,0.,ac)
                    exercise=q.EuropeanExercise(dates[0]) if len(dates)==1 else q.BermudanExercise(dates)
                    opt=q.Swaption(swap,exercise)
                    opt.setPricingEngine(engine)
                    pv.append(opt.NPV())
            print(strike,*pv,file=out)
dest.with_suffix(".tmp").replace(dest)
print(len(cases),"QuantLib G2++ finite-difference panels")
