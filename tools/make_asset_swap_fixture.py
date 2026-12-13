"""Generate dated par and market asset-swap cases with QuantLib 1.44."""
from datetime import date
from itertools import product
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
ref = q.Date(16, 3, 2026)
maturity = q.Date(16, 9, 2029)
cal = q.NullCalendar()
act365 = q.Actual365Fixed()
act360 = q.Actual360()
q.Settings.instance().evaluationDate = ref
q.Settings.instance().enforcesTodaysHistoricFixings = False
q.IborCoupon.createIndexedCoupons()
issue = q.Date(16, 9, 2025)
bond_schedule = q.Schedule(issue, maturity, q.Period(q.Semiannual), cal,
                           q.Unadjusted, q.Unadjusted, q.DateGeneration.Backward, False)
face = 1_000_000.
bond = q.FixedRateBond(0, face, bond_schedule, [.046],
                       q.ActualActual(q.ActualActual.Bond), q.Unadjusted)


def ordinal(d):
    return date.fromisoformat(d.ISO()).toordinal()


items = []
for forward_lag, overnight, par, receiver, clean, rate, report_lag in product(
        (0, 17), (False, True), (False, True), (False, True), (93., 106.), (-.011, .039), (0, 5)):
    start = ref + forward_lag
    report_day = ref + report_lag
    discount_rate = rate + .009
    dc = q.FlatForward(ref, discount_rate, act365)
    projection = q.FlatForward(ref, rate, act365)
    forecast_handle = q.YieldTermStructureHandle(projection)
    index = (q.OvernightIndex("Synthetic ON", 0, q.USDCurrency(), cal, act360, forecast_handle)
             if overnight else q.IborIndex("Synthetic 3M", q.Period(3, q.Months), 0, q.USDCurrency(),
                                            cal, q.Unadjusted, False, act360, forecast_handle))
    sched = q.Schedule(start, maturity, q.Period(6 if overnight else 3, q.Months), cal,
                       q.Unadjusted, q.Unadjusted, q.DateGeneration.Backward, False)
    spread = -.0012 if rate < 0 else .0038
    swap = q.AssetSwap(receiver, bond, clean, index, spread, sched, act360, par)
    swap.setPricingEngine(q.DiscountingSwapEngine(q.YieldTermStructureHandle(dc), True, ref, report_day))
    leg0 = {}
    for cf in swap.leg(0):
        leg0[ordinal(cf.date())] = leg0.get(ordinal(cf.date()), 0.) + cf.amount()*100/face
    amount = [leg0[d] for d in sorted(leg0)]
    f = [q.as_floating_rate_coupon(cf) for cf in swap.leg(1)]
    f = [c for c in f if c is not None]
    dates = [c.date() for c in f]
    tau = [c.accrualPeriod() for c in f]
    rates = [c.rate() - spread for c in f]
    starts = [c.accrualStartDate() for c in f] if overnight else [index.valueDate(c.fixingDate()) for c in f]
    ends = [c.accrualEndDate() for c in f] if overnight else [index.maturityDate(a) for a in starts]
    ix_tau = [act360.yearFraction(a,b) for a,b in zip(starts,ends)]
    if not overnight:
        for a,b,t,r in zip(starts,ends,ix_tau,rates):
            assert abs((projection.discount(a)/projection.discount(b)-1)/t-r)<1e-12
    accrual_bounds = [f[0].accrualStartDate(),*[c.accrualEndDate() for c in f]]
    accrued = bond.accruedAmount(start)
    qprice = clean + accrued
    result = [swap.NPV(), swap.legNPV(0), swap.legNPV(1), swap.legBPS(1), swap.fairSpread(),
              swap.fairCleanPrice(), qprice, face*(1 if par else qprice/100)]
    header = [ordinal(ref),ordinal(start),ordinal(report_day),1 if par else 2,1 if receiver else -1,
              int(overnight),len(leg0),len(f),clean,face,accrued,rate,discount_rate,spread]
    items.append([header, result, sorted(leg0),amount,list(map(ordinal,dates)),tau,rates,
                  list(map(ordinal,starts)),list(map(ordinal,ends)),ix_tau,list(map(ordinal,accrual_bounds))])

out = Path(__file__).resolve().parents[1]/"fixtures"/"asset_swap.txt"
with out.open("w") as f:
    print(len(items),file=f)
    for item in items:
        for row in item:
            print(*row,file=f)
print(len(items),"direct QuantLib asset swaps")
