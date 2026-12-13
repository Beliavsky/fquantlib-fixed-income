"""Generate CDS references by calling QuantLib 1.44, not by reusing port arithmetic."""
from datetime import date
from itertools import product
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
ref = q.Date(4, 1, 2027)
nodes = [ref, ref + 51, ref + 209, ref + 550]
notional = 1e7
spread = .0125
dc = q.Actual365Fixed()
cal = q.WeekendsOnly()
settings = q.Settings.instance()
settings.includeReferenceDateEvents = False
settings.includeTodaysCashFlows = False

def ordinal(d):
    return date.fromisoformat(d.ISO()).toordinal()

rows = []
for style, buyer, settles, pays, rate, recovery, h, last in product(
        range(3), (False, True), (False, True), (False, True), (-.015, .04),
        (.2, .65), ((.035, .035, .035), (.09, .015, .13)), (False, True)):
    if style == 2 and last:
        continue
    offsets = [(12, 49, 145, 302), (-41, 49, 145, 302), (-200, -41, 145, 302)][style]
    dates = [ref + d for d in offsets]
    today = ref + (0, 13, 70)[style]
    settings.evaluationDate = today
    ps = dates[0] - 4 if style == 0 else dates[0]
    upfront_date = today + 14
    upfront = (-.035, .062, .015)[style]
    day_count = q.Actual360() if style != 2 else q.Actual365Fixed()
    last_dc = q.Actual360(True) if last else day_count
    schedule = q.Schedule(dates, cal, q.Unadjusted)
    cds = q.CreditDefaultSwap(q.Protection.Buyer if buyer else q.Protection.Seller, notional,
                             upfront, spread, schedule, q.Preceding if style == 2 else q.Following,
                             day_count, settles, pays,
                             ps, upfront_date, q.FaceValueClaim(), last_dc, style == 1, today)
    discount = q.FlatForward(ref, rate, dc)
    hazard = q.HazardRateCurve(nodes, [h[0], *h], dc)
    cds.setPricingEngine(q.MidPointCdsEngine(q.DefaultProbabilityTermStructureHandle(hazard),
                                           recovery, q.YieldTermStructureHandle(discount)))
    rebate = cds.accrualRebate()
    rebate_day, rebate_years = (ordinal(rebate.date()), rebate.amount() / (notional * spread)) if rebate else (0, 0.)
    coupons = [q.as_coupon(c) for c in cds.coupons()]
    assert [c.accrualStartDate() for c in coupons] == dates[:-1]
    assert [c.accrualEndDate() for c in coupons] == dates[1:]
    assert cds.protectionStartDate() == ps
    rows.append(([ordinal(today), ordinal(ps), 1 if buyer else -1, int(settles), int(pays),
                  rate, recovery, *[hazard.survivalProbability(d) for d in nodes],
                  360 if style != 2 else 365, 360 if last else 0,
                  ordinal(cds.upfrontPayment().date()), upfront, rebate_day, rebate_years,
                  cds.NPV(), cds.defaultLegNPV(), cds.couponLegNPV(), cds.upfrontNPV(),
                  cds.accrualRebateNPV(), cds.couponLegBPS(), cds.fairSpread(), cds.fairUpfront()],
                 [ordinal(d) for d in dates],
                 [ordinal(c.date()) for c in coupons]))
path = Path(__file__).resolve().parents[1] / "fixtures" / "midpoint_cds.txt"
with path.open("w") as f:
    print(len(rows), *map(ordinal, nodes), file=f)
    for data, accrual, payment in rows:
        print(*data, file=f)
        print(*accrual, *payment, file=f)
print(len(rows), "direct QuantLib CDS comparisons")
