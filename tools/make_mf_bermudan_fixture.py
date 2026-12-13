"""Co-terminal Bermudan Markov-functional swaptions, QuantLib 1.44."""
from itertools import product
from math import sqrt
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
today = q.Date(15, 1, 2026)
q.Settings.instance().evaluationDate = today
cal, dc, ac = q.NullCalendar(), q.Actual365Fixed(), q.Actual360()
yr = q.Period(1, q.Years)
cases = list(product((-.006, .027), (2, 3), (0., .15)))
dest = Path(__file__).resolve().parents[1] / "fixtures/mf_bermudan.txt"
with dest.with_suffix(".fixturetmp").open("w") as out:
    print(len(cases), file=out)
    for rate, n, kappa in cases:
        curve = q.YieldTermStructureHandle(q.FlatForward(today, rate, dc))
        ibor = q.IborIndex("MF coterminal", yr, 0, q.USDCurrency(), cal, q.Unadjusted, False, ac, curve)
        ix = q.SwapIndex("MF coterminal swaps", yr, 0, q.USDCurrency(), cal, yr, q.Unadjusted, ac, ibor)
        dt = [cal.advance(today, (i+1)*yr, q.Unadjusted) for i in range(n+1)]
        t = [dc.yearFraction(today, d) for d in dt]
        df = [curve.discount(d) for d in dt]
        accrual = [ac.yearFraction(dt[i], dt[i+1]) for i in range(n)]
        shift, vol = .04, .24
        volstruct = q.ConstantSwaptionVolatility(today, cal, q.Unadjusted, vol, dc, q.ShiftedLognormal, shift)
        settings = q.MarkovFunctionalSettings(640, 7.5, 64, 2.e-6, 5.e-9, 0., .5, q.MarkovFunctionalSettings.AdjustNone)
        tenors = [(n-i)*yr for i in range(n)]
        model = q.MarkovFunctional(curve, kappa, [], [.01], q.SwaptionVolatilityStructureHandle(volstruct),
                                   dt[:-1], tenors, ix, settings)
        engine = q.Gaussian1dSwaptionEngine(model, 160, 8.5, True, False, curve)
        print(n, kappa, shift, vol, file=out)
        print(*t, file=out)
        print(*df, file=out)
        print(*accrual, file=out)
        schedules = [list(range(n))]
        if n==3:
            schedules.append([0,2])
        print(len(schedules),file=out)
        sched = q.Schedule(dt[0],dt[-1],yr,cal,q.Unadjusted,q.Unadjusted,q.DateGeneration.Forward,False)
        for dates in schedules:
            print(len(dates),*(i+1 for i in dates),file=out)
            for strike in (-.025,rate,.01,.04):
                pv = []
                for side in (q.VanillaSwap.Payer,q.VanillaSwap.Receiver):
                    swap = q.VanillaSwap(side,100.,sched,strike,ac,sched,ibor,0.,ac)
                    opt = q.Swaption(swap,q.BermudanExercise([dt[i] for i in dates]))
                    opt.setPricingEngine(engine)
                    pv.append(opt.NPV())
                print(strike,*pv,file=out)
dest.with_suffix(".fixturetmp").replace(dest)
print(len(cases), "QuantLib co-terminal models")
