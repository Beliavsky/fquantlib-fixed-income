"""Generate QuantLib 1.44 Gaussian1d two-curve swaption comparisons."""
from itertools import product
from math import exp
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
today = q.Date(15, 1, 2026)
q.Settings.instance().evaluationDate = today
cal, dc, act360 = q.NullCalendar(), q.Actual365Fixed(), q.Actual360()
quarter = q.Period(3, q.Months)
halfyear = q.Period(6, q.Months)
knots = [today+465, today+902]


def t(d):
    return dc.yearFraction(today, d)


def hs(seq):
    return [q.QuoteHandle(q.SimpleQuote(x)) for x in seq]


def schedule(start, finish, period):
    return q.Schedule(start, finish, period, cal, q.Unadjusted, q.Unadjusted,
                      q.DateGeneration.Forward, False)


cases = list(product((-.006, .029), (-.004, .011), (False, True),
                     (False, True), (q.VanillaSwap.Payer, q.VanillaSwap.Receiver)))
p = Path(__file__).resolve().parents[1] / "fixtures/gsr_dual_curve.txt"
with p.open("w") as f:
    print(len(cases), file=f)
    for rate, basis, bermudan, stub, side in cases:
        years = (0, 1, 3, 6, 10, 40)
        ds = [today+365*y for y in years]
        discount = q.DiscountCurve(ds, [exp(-y*(rate+.006*min(y/6,1))) for y in years], dc)
        project = q.DiscountCurve(ds, [discount.discount(d)*exp(-y*(basis-.001*min(y,5)))
                                       for d,y in zip(ds,years)], dc)
        dh, ph = map(q.YieldTermStructureHandle, (discount,project))
        index = q.IborIndex("Fixture Term 3M", quarter, 0, q.USDCurrency(), cal,
                            q.Unadjusted, False, act360, ph)
        kappa = [0., .12, .035]
        sigma = [.011, .017, .008]
        model = q.Gsr(dh, knots, hs(sigma), hs(kappa), 15.)
        engine = q.Gaussian1dSwaptionEngine(model, 640 if bermudan else 2048, 8.5, True, False, dh)
        start = today+q.Period(1, q.Years)
        end = start+q.Period(4, q.Years)+(42 if stub else 0)
        fixed, floating = schedule(start,end,halfyear), schedule(start,end,quarter)
        ks = (0, 2, 4, 6) if bermudan else (0,)
        exs = [fixed[k]-13 for k in ks]
        fs = [list(floating).index(fixed[k])+1 for k in ks]
        strike = rate+basis+(-.002 if stub else .002)
        spread = .0015 if stub else 0.
        swap = q.VanillaSwap(side, 100., fixed, strike, act360, floating,
                             index, spread, act360, q.Unadjusted, True)
        opt = q.Swaption(swap,q.BermudanExercise(exs) if bermudan else q.EuropeanExercise(exs[0]))
        opt.setPricingEngine(engine)
        fix, flt = swap.fixedLeg(), swap.floatingLeg()
        print(len(exs),len(fix),len(flt),int(side),swap.nominal(),opt.NPV(),file=f)
        for seq in (map(t,knots),kappa,sigma,map(t,exs),(k+1 for k in ks),fs):
            print(*seq,file=f)
        for c in fix:
            print(t(c.date()),discount.discount(c.date()),c.amount(),file=f)
        for cash in flt:
            c = q.as_floating_rate_coupon(cash)
            idx_start = index.valueDate(c.fixingDate())
            idx_end = index.maturityDate(idx_start)
            print(t(idx_start),t(idx_end),t(c.date()),project.discount(idx_start),
                  project.discount(idx_end),discount.discount(c.date()),
                  act360.yearFraction(idx_start,idx_end),c.accrualPeriod(),spread,file=f)
print(len(cases), "QuantLib dual-curve cases")
