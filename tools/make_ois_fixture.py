"""Rebuild the offline qf_ois fixtures using QuantLib 1.44 (no market data)."""
from pathlib import Path
import datetime as dt
import math
import QuantLib as ql


def day(d):
    return dt.date(d.year(), int(d.month()), d.dayOfMonth()).toordinal()


def record(out, data):
    print(*(format(x, ".17g") if isinstance(x, float) else x for x in data), file=out)


def coupon_cases(out):
    cal = ql.UnitedStates(ql.UnitedStates.SOFR)
    dc = ql.Actual360()
    # Includes July 4 and weekends, as determined by the supplied calendar.
    start, end = ql.Date(1, 7, 2024), ql.Date(15, 7, 2024)
    cases = [(ql.Date(1, 7, 2024)+i, take_today, r)
             for i in range(17) for take_today in (False, True) for r in (-.013, .046)]
    record(out, [len(cases)])
    for asof, take_today, r in cases:
        ql.Settings.instance().evaluationDate = asof
        ql.IndexManager.instance().clearHistories()
        last = asof+365
        forecast = ql.DiscountCurve([asof, last], [1., math.exp(-r)], ql.Actual365Fixed())
        index = ql.Sofr(ql.YieldTermStructureHandle(forecast))
        coupon = ql.OvernightIndexedCoupon(end, 1., start, end, index)
        fixing = []
        for i, d in enumerate(coupon.fixingDates()):
            if d < asof or (d == asof and take_today):
                fixing.append(r + ((i % 5)-2)*.002)
                index.addFixing(d, fixing[-1])
        dates = list(coupon.valueDates())
        # Independent direct product, forecasting each interval separately.
        terms = [(math.log1p(fixing[i]*dc.yearFraction(a, b)) if i < len(fixing)
                  else math.log(forecast.discount(a)/forecast.discount(b)))
                 for i, (a,b) in enumerate(zip(dates, dates[1:]))]
        expected = math.expm1(math.fsum(terms))
        assert abs(expected-coupon.amount()) < 2e-14
        record(out, [day(asof), day(last), forecast.discount(last), len(dates), len(fixing),
                     coupon.amount(), coupon.rate()])
        record(out, map(day, dates))
        if fixing:
            record(out, fixing)
    ql.IndexManager.instance().clearHistories()


def curve_cases(out):
    cal = ql.UnitedStates(ql.UnitedStates.SOFR)
    tenors = ["1W", "1M", "3M", "6M", "1Y", "2Y", "3Y", "5Y", "10Y"]
    cases = [(lag, level, settlement) for lag in (0, 2, 7)
             for level in (-.02, .0001, .046) for settlement in (0, 2)]
    record(out, [len(cases)])
    for lag, level, settlement in cases:
        asof = ql.Date(2, 1, 2024)
        ql.Settings.instance().evaluationDate = asof
        rates = [level + .0008*math.sin(i) + .0001*i for i in range(len(tenors))]
        index = ql.Sofr()
        helpers = [ql.OISRateHelper(settlement, ql.Period(t), r, index, paymentLag=lag,
                                    paymentCalendar=cal)
                   for t, r in zip(tenors, rates)]
        curve = ql.PiecewiseLogLinearDiscount(asof, helpers, ql.Actual365Fixed())
        curve.discount(helpers[-1].pillarDate())
        record(out, [day(asof), len(helpers)])
        for h,r in reversed(list(zip(helpers, rates))):  # unsorted input
            swap=h.swap()
            dates=list(swap.fixedSchedule())
            assert dates==list(swap.floatingSchedule())
            pay=[x.date() for x in swap.fixedLeg()]
            assert pay[-1]==h.pillarDate()
            tau=[swap.fixedDayCount().yearFraction(a,b) for a,b in zip(dates,dates[1:])]
            record(out, [len(pay), r, curve.discount(pay[-1]), h.impliedQuote()])
            record(out, map(day, dates))
            record(out, map(day, pay))
            record(out, tau)
        dates = [asof+days for days in (1, 8, 18, 72, 184, 330, 550, 800, 1234, 3200)]
        record(out, [len(dates)])
        for d in dates:
            record(out, [day(d),curve.discount(d)])


def swap_cases(out):
    asof = ql.Date(2, 1, 2024)
    ql.Settings.instance().evaluationDate = asof
    cal = ql.UnitedStates(ql.UnitedStates.SOFR)
    dc = ql.Actual360()
    cases = [(years, lag, r, d) for years in (1, 3, 7) for lag in (0, 2, 7)
             for r in (-.015, .005, .041) for d in (-.01, .06)]
    record(out, [len(cases)])
    nodes=[asof,asof+380,asof+875,asof+3650]
    for years,lag,r,d in cases:
        forecast_dfs=[1.]+[math.exp(-(r+i*.003)*(day(x)-day(asof))/365.)
                           for i,x in enumerate(nodes[1:])]
        discount_dfs=[1.]+[math.exp(-(d-i*.002)*(day(x)-day(asof))/365.)
                           for i,x in enumerate(nodes[1:])]
        fc=ql.DiscountCurve(nodes,forecast_dfs,ql.Actual365Fixed())
        ds=ql.DiscountCurve(nodes,discount_dfs,ql.Actual365Fixed())
        index=ql.Sofr(ql.YieldTermStructureHandle(fc))
        start=cal.advance(asof,2,ql.Days)
        end=cal.advance(start,ql.Period(years,ql.Years))
        sched=ql.Schedule(start,end,ql.Period(1,ql.Years),cal,ql.ModifiedFollowing,
                          ql.ModifiedFollowing,ql.DateGeneration.Backward,False)
        fixed=.03
        swap=ql.OvernightIndexedSwap(ql.OvernightIndexedSwap.Payer,1.,sched,fixed,dc,
                                     index,0.,lag,ql.Following,cal)
        swap.setPricingEngine(ql.DiscountingSwapEngine(ql.YieldTermStructureHandle(ds)))
        dates=list(sched)
        pay=[x.date() for x in swap.fixedLeg()]
        tau=[dc.yearFraction(a,b) for a,b in zip(dates,dates[1:])]
        record(out,[len(nodes),len(pay),fixed,swap.NPV(),swap.fairRate(),
                    swap.overnightLegNPV(),-10000*swap.fixedLegBPS()])
        record(out,map(day,nodes))
        record(out,forecast_dfs)
        record(out,discount_dfs)
        record(out,map(day,dates))
        record(out,map(day,pay))
        record(out,tau)


def main():
    if ql.__version__ != "1.44":
        raise RuntimeError("Fixture production requires QuantLib 1.44")
    path=Path(__file__).resolve().parents[1]/"fixtures"/"ois.txt"
    with path.open("w", encoding="utf-8", newline="\n") as out:
        print("# QuantLib 1.44 synthetic SOFR coupons and OIS bootstrap", file=out)
        coupon_cases(out)
        curve_cases(out)
        swap_cases(out)
    print(path)


if __name__=="__main__":
    main()
