"""Dated European GSR calibration using QuantLib 1.44's iterative helper."""
from itertools import product
from math import exp
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
today = q.Date(15, 1, 2026)
q.Settings.instance().evaluationDate = today
dc, act360 = q.Actual365Fixed(), q.Actual360()
cal = q.NullCalendar()
tenor = q.Period(6, q.Months)
days = (365, 730, 1460, 2190)
expiries = [today+d for d in days]


def t(d):
    return dc.yearFraction(today, d)


def hs(seq):
    return [q.QuoteHandle(q.SimpleQuote(x)) for x in seq]


def make_helper(date, years, vol, strike, index, handle):
    return q.SwaptionHelper(date, q.Period(years, q.Years), hs([vol])[0],
                            index, tenor, act360, act360, handle,
                            q.BlackCalibrationHelper.PriceError, strike, 100., q.Normal)


def dump(f, helper, curve, premium):
    swap = helper.underlying()
    fixed = swap.fixedLeg()
    dates = [cf.date() for cf in fixed]
    print(int(swap.type()), t(helper.swaptionExpiryDate()), t(swap.startDate()),
          curve.discount(swap.startDate()), swap.nominal(), premium, len(fixed), file=f)
    print(*map(t, dates), file=f)
    print(*map(curve.discount, dates), file=f)
    print(*(cf.amount() for cf in fixed), file=f)


cases = list(product((-.005, .032), (False, True), (False, True)))
with (Path(__file__).resolve().parents[1] / "fixtures/gsr_calibration.txt").open("w") as f:
    print(len(cases), file=f)
    for rate, tilted, piecewise in cases:
        years = (0, 1, 3, 6, 10, 40)
        curve = (q.DiscountCurve([today+365*y for y in years],
                                 [exp(-y*(rate+.006*min(y/6, 1))) for y in years], dc)
                 if tilted else q.FlatForward(today, rate, dc))
        handle = q.YieldTermStructureHandle(curve)
        index = q.IborIndex("Cal 6M", tenor, 0, q.USDCurrency(),
                            cal, q.Unadjusted, False, act360, handle)
        kappa = [.035, .075, .045, .095] if piecewise else [.045]*4
        model = q.Gsr(handle, expiries[:-1], hs([.01]*4), hs(kappa), 30.)
        engine = q.Gaussian1dSwaptionEngine(model, 2048, 8.5, True, False)
        helpers = [make_helper(d, y, v, q.nullDouble(), index, handle)
                   for d, y, v in zip(expiries, (4, 3, 5, 4), (.0095, .0102, .0113, .0108))]
        for h in helpers:
            h.setPricingEngine(engine)
        model.calibrateVolatilitiesIterative(helpers, q.LevenbergMarquardt(1e-12, 1e-12, 1e-12),
                                             q.EndCriteria(200, 20, 1e-12, 1e-12, 1e-12))
        assert max(abs(h.marketValue()-h.modelValue()) for h in helpers) < 2e-9
        print(len(helpers), 3, file=f)
        print(*map(t, expiries[:-1]), file=f)
        print(*kappa, file=f)
        print(*list(model.params())[-len(helpers):], file=f)
        for h in helpers:
            dump(f, h, curve, h.marketValue())
        for day, length, bump in ((548, 6, -.006), (1095, 2, .004), (2373, 3, .003)):
            d = today+day
            h = make_helper(d, length, .01, q.nullDouble(), index, handle)
            h = make_helper(d, length, .01, h.swaptionStrike()+bump, index, handle)
            h.setPricingEngine(engine)
            dump(f, h, curve, h.modelValue())
print(len(cases), "iterative QuantLib calibrations")
