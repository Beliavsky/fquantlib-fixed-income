"""Regenerate direct QuantLib 1.44 market-volatility cap/floor references."""
from itertools import product
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
asof = q.Date(15, 1, 2027)
q.Settings.instance().evaluationDate = asof
cal, dc, act = q.NullCalendar(), q.Actual365Fixed(), q.Actual360()
end = q.Date(15, 1, 2029)
panels = []
for rr, model, smile, kind in product((-.018, .035), (1, 2), (1, 2, 3), (1, 2, 3)):
    # Negative forwards: use shifted Black, or additive normal.
    if rr < 0 and model == 1 and smile == 3:
        continue
    shift = (.05 if (rr < 0 or smile == 2) else 0.) if model == 1 else 0.
    vol = ((.27 if smile == 1 else .43) if model == 1 else (.0075 if smile == 1 else .015))
    proj = q.YieldTermStructureHandle(q.FlatForward(asof, rr, dc))
    disc = q.YieldTermStructureHandle(q.FlatForward(asof, .021 if smile == 1 else -.004, dc))
    index = q.IborIndex("Fixture3m", q.Period(3, q.Months), 0, q.USDCurrency(),
                        cal, q.Unadjusted, False, act, proj)
    leg = []
    for i in range(5):
        start = cal.advance(asof, q.Period(3*(i-1),q.Months),q.Unadjusted)
        accrual_end = cal.advance(start, q.Period(3,q.Months),q.Unadjusted)
        pay = accrual_end + 2  # payment lag
        gear = (1.0 if smile == 1 else (1.2+.25*i))
        spread = (0.0 if smile == 1 else -.0015+.0003*i)
        coupon = q.IborCoupon(pay, 1_000_000-100_000*i, start, accrual_end, 0, index,
                              gear, spread, q.Date(), q.Date(), act)
        if start <= asof:
            index.addFixing(start, rr + .002*(i+1), True)
        leg.append(coupon)
    q.setCouponPricer(leg, q.BlackIborCouponPricer())
    cap = [rr+.007-.001*i for i in range(len(leg))]
    floor = [rr-.007+.001*i for i in range(len(leg))]
    obj = q.Cap(leg,cap) if kind==1 else q.Floor(leg,floor) if kind==2 else q.Collar(leg,cap,floor)
    handle = q.QuoteHandle(q.SimpleQuote(vol))
    engine = q.BlackCapFloorEngine(disc,handle,dc,shift) if model == 1 else q.BachelierCapFloorEngine(disc,handle)
    obj.setPricingEngine(engine)
    rows = []
    for i, c in enumerate(leg):
        df = obj.optionletsDiscountFactor()[i]
        scaled_delta = df*c.nominal()*c.gearing()*c.accrualPeriod()*obj.optionletsDelta()[i]
        rows.append([c.fixingDate().ISO(), c.date().ISO(), c.nominal(), c.accrualPeriod(),
                     c.gearing(), c.spread(), obj.optionletsAtmForward()[i],
                     max(0.,dc.yearFraction(asof,c.fixingDate())), cap[i], floor[i],
                     obj.optionletsPrice()[i], obj.optionletsVega()[i], scaled_delta, df])
    panels.append(([model,kind,shift,vol,disc.discount(end),obj.NPV(),obj.vega()], rows))
path = Path(__file__).resolve().parents[1] / "fixtures/market_capfloor.txt"
def line(seq):
    return " ".join(format(v,".17g") if isinstance(v,float) else str(v) for v in seq)
with path.open("w") as f:
    print(len(panels),asof.ISO(),end.ISO(),file=f)
    for p, rows in panels:
        print(line(p),file=f)
        for row in rows:
            print(line(row),file=f)
