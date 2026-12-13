"""Generate dated Gaussian1dSwaptionEngine comparisons using QuantLib 1.44."""
from itertools import product
from math import exp
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
today = q.Date(15, 1, 2026)
q.Settings.instance().evaluationDate = today
cal, dc, act360 = q.NullCalendar(), q.Actual365Fixed(), q.Actual360()
halfyear = q.Period(6, q.Months)
knots = [today+440, today+943]


def t(d):
    return dc.yearFraction(today, d)


def hs(seq):
    return [q.QuoteHandle(q.SimpleQuote(x)) for x in seq]


s = q.Schedule(today+365, today+q.Period(5, q.Years), halfyear, cal,
               q.Unadjusted, q.Unadjusted, q.DateGeneration.Forward, False)
dates = list(s)
cases = list(product((-.006, .033), (False, True), (-.004, .007), (False, True),
                     (q.VanillaSwap.Payer, q.VanillaSwap.Receiver)))
p = Path(__file__).resolve().parents[1] / "fixtures/gsr_bermudan.txt"
with p.open("w") as f:
    print(len(cases), file=f)
    for rate, tilted, bump, stagger, side in cases:
        years = (0, 1, 3, 6, 10, 40)
        curve = (q.DiscountCurve([today+365*y for y in years],
                                 [exp(-y*(rate+.008*min(y/6, 1))) for y in years], dc)
                 if tilted else q.FlatForward(today, rate, dc))
        yc = q.YieldTermStructureHandle(curve)
        index = q.IborIndex("Bermudan 6M", halfyear, 0, q.USDCurrency(), cal,
                            q.Unadjusted, False, act360, yc)
        kappa = [.01, .12, .035] if tilted else [.04]*3
        sigma = [.011, .017, .008] if tilted else [.012]*3
        model = q.Gsr(yc, knots, hs(sigma), hs(kappa), 15.)
        engine = q.Gaussian1dSwaptionEngine(model, 512, 8.5, True, False)
        ks = (0, 2, 3, 6) if stagger else (0, 2, 4, 6)
        starts = [dates[k] for k in ks]
        exs = [d-24 if stagger else d for d in starts]
        annuity = sum(act360.yearFraction(a,b)*curve.discount(b) for a,b in zip(dates,dates[1:]))
        strike = (curve.discount(dates[0])-curve.discount(dates[-1]))/annuity+bump
        swap = q.VanillaSwap(side, 100., s, strike, act360, s, index, 0., act360, q.Unadjusted, True)
        opt = q.Swaption(swap, q.BermudanExercise(exs))
        opt.setPricingEngine(engine)
        print(len(exs), len(dates)-1, int(side), swap.nominal(), opt.NPV(), file=f)
        print(*map(t,knots), file=f)
        print(*kappa, file=f)
        print(*sigma, file=f)
        print(*map(t,exs), file=f)
        print(*map(t,starts), file=f)
        print(*(k+1 for k in ks), file=f)
        print(*map(curve.discount,starts), file=f)
        print(*map(t,dates[1:]), file=f)
        print(*map(curve.discount,dates[1:]), file=f)
        print(*(cf.amount() for cf in swap.fixedLeg()), file=f)
print(len(cases), "QuantLib Bermudan cases")
