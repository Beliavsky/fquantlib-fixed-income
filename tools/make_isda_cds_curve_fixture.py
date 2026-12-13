"""Build reference curves with QuantLib 1.44's actual CDS helpers."""
from datetime import date
from itertools import product
from pathlib import Path
import QuantLib as q

assert q.__version__ == "1.44"
today = q.Date(4, 1, 2027)
settings = q.Settings.instance()
settings.evaluationDate = today
settings.includeReferenceDateEvents = False
settings.includeTodaysCashFlows = False
dc = q.Actual365Fixed()
coupon_dc = q.Actual360()
last_dc = q.Actual360(True)
claim = q.FaceValueClaim()

def ordinal(d):
    return date.fromisoformat(d.ISO()).toordinal()

panels = []
rolled = 0
for rule, rate, recovery, profile, mode, cash_lag in product(
        (q.DateGeneration.Backward, q.DateGeneration.CDS2015), (-.013, .035), (.2, .6),
        ((.012, .035, .04, .02), (.045, .032, .017, .029)), range(3), (0, 3)):
    cal = q.WeekendsOnly() if rule == q.DateGeneration.CDS2015 else q.NullCalendar()
    is_cds2015 = rule == q.DateGeneration.CDS2015
    lag = int(is_cds2015 and cash_lag>0)
    ps = today + lag
    rebate_on = is_cds2015
    conv = q.Following
    disc = q.FlatForward(today, rate, dc)
    handle = q.YieldTermStructureHandle(disc)
    tenors = [q.Period(k, q.Years) for k in (1, 2, 4, 5)]
    maturity = [q.cdsMaturity(today, t, rule) if is_cds2015 else ps+t for t in tenors]
    pillars = [cal.adjust(d, conv) + 1 for d in maturity]
    rolled += sum(int(p != d + 1) for d, p in zip(maturity, pillars))
    curve = q.HazardRateCurve([today, *pillars], [profile[0], *profile], dc)
    credit = q.DefaultProbabilityTermStructureHandle(curve)
    fixtures, helpers = [], []
    for i, (t, d, pillar) in enumerate(zip(tenors, maturity, pillars)):
        upcoming = q.Schedule(ps, d, q.Period(q.Quarterly), cal, conv, q.Unadjusted, rule, False)
        is_upfront = mode == 1 or (mode == 2 and i % 2 == 1)
        # A high fixed running coupon creates signed negative upfront in some panels.
        running = (.01, .05, .01, .03)[i] if is_upfront else .01
        # Fix the same trade date in helpers and manually specified CDSs.
        cash_day = cal.advance(today, cash_lag, q.Days, conv)
        if is_upfront:
            cds = q.CreditDefaultSwap(q.Protection.Buyer, 100., .01, running, upcoming, conv,
                                       coupon_dc, True, True, ps, cash_day, claim,
                                       last_dc, rebate_on, today)
        else:
            cds = q.CreditDefaultSwap(q.Protection.Buyer, 100., running, upcoming, conv,
                                       coupon_dc, True, True, ps, claim, last_dc, rebate_on, today)
        cds.setPricingEngine(q.IsdaCdsEngine(credit, recovery, handle, False))
        if is_upfront:
            settings.includeTodaysCashFlows = True
            cds.recalculate()
            quote = cds.fairUpfront()
            settings.includeTodaysCashFlows = False
            helper = q.UpfrontCdsHelper(quote, running, t, lag, cal, q.Quarterly, conv,
                                        rule, coupon_dc, recovery, handle, cash_lag, True, True,
                                        q.Date(), last_dc, rebate_on, q.CreditDefaultSwap.ISDA, today)
        else:
            quote = cds.fairSpread()
            helper = q.SpreadCdsHelper(quote, t, lag, cal, q.Quarterly, conv,
                                       rule, coupon_dc, recovery, handle, True, True,
                                       q.Date(), last_dc, rebate_on, q.CreditDefaultSwap.ISDA, today)
        assert helper.latestDate() == pillar
        coupons = [q.as_coupon(c) for c in cds.coupons()]
        boundaries = [coupons[0].accrualStartDate(), *[c.accrualEndDate() for c in coupons]]
        assert [c.accrualStartDate() for c in coupons] == boundaries[:-1]
        assert cds.protectionStartDate() == ps
        cf = cds.accrualRebate()
        rebate_day, rebate_years = (ordinal(cf.date()), cf.amount() / (100.*running)) if cf else (0, 0.)
        fixtures.append(([1+int(is_upfront), ordinal(ps), ordinal(pillar), len(coupons), quote,
                          running, ordinal(cash_day) if is_upfront else 0, rebate_day, rebate_years],
                         list(map(ordinal, boundaries)), [ordinal(c.date()) for c in coupons]))
        helpers.append(helper)

    fitted = q.PiecewiseFlatHazardRate(today, helpers, dc)
    hazards = [fitted.hazardRate(p) for p in pillars]
    survival = [fitted.survivalProbability(p) for p in pillars]
    assert max(abs(a-b) for a,b in zip(hazards,profile)) < 5.e-11, (mode, cash_lag, hazards, profile)
    assert max(abs(h.impliedQuote()-f[0][4]) for h,f in zip(helpers,fixtures)) < 1.e-11
    holdouts = []
    for m in (18, 36, 54):
        tenor = q.Period(m, q.Months)
        end = q.cdsMaturity(today, tenor, rule) if is_cds2015 else ps + tenor
        assert today < end < pillars[-1] and end not in pillars
        sched = q.Schedule(ps, end, q.Period(q.Quarterly), cal, conv, q.Unadjusted, rule, False)
        cashday = cal.advance(today, cash_lag, q.Days, conv)
        cds = q.CreditDefaultSwap(q.Protection.Buyer, 100., .01, .01, sched, conv, coupon_dc,
                                   True, True, ps, cashday, claim, last_dc, rebate_on, today)
        cds.setPricingEngine(q.IsdaCdsEngine(q.DefaultProbabilityTermStructureHandle(fitted), recovery, handle, False))
        settings.includeTodaysCashFlows = True
        cds.recalculate()
        up = cds.fairUpfront()
        settings.includeTodaysCashFlows = False
        cds.recalculate()
        spread = cds.fairSpread()
        coupons = [q.as_coupon(c) for c in cds.coupons()]
        boundaries = [coupons[0].accrualStartDate(), *[c.accrualEndDate() for c in coupons]]
        cf = cds.accrualRebate()
        rd, ry = (ordinal(cf.date()), cf.amount()) if cf else (0, 0.)
        holdouts.append(([ordinal(ps),len(coupons),ordinal(cashday),rd,ry,up,spread,
                          fitted.survivalProbability(end)], list(map(ordinal,boundaries)),
                         [ordinal(c.date()) for c in coupons]))
    panels.append(([rate,recovery,ordinal(today),ordinal(pillars[-1]+45),len(pillars),len(holdouts)],
                   list(zip(fixtures,hazards,survival)), holdouts))

path = Path(__file__).resolve().parents[1] / "fixtures" / "isda_cds_curve.txt"
with path.open("w") as f:
    print(len(panels), file=f)
    for panel, instruments, holdouts in panels:
        print(*panel, file=f)
        for (instrument, accrual, payment), hazard, survival in instruments:
            print(*instrument, hazard, survival, file=f)
            print(*accrual, file=f)
            print(*payment, file=f)
        for header, accrual, payment in holdouts:
            print(*header, file=f)
            print(*accrual, file=f)
            print(*payment, file=f)
assert rolled > 0
print(len(panels), "QuantLib curves,", sum(len(i) for _, i, _ in panels), "pillars;",
      sum(len(h) for _, _, h in panels), "held-out contracts;", rolled, "rolled-maturity pillars")
