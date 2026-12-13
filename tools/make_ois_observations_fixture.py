"""Compare ACT/360 SOFR coupons directly against QuantLib 1.44."""
from datetime import date
from itertools import product
from pathlib import Path
import QuantLib as q

assert q.__version__ == "1.44"
out = Path(__file__).resolve().parents[1] / "fixtures/ois_observations.txt"
dc = q.Actual360()
cal = q.Sofr().fixingCalendar()
cal_start, cal_end = q.Date(14,6,2019), q.Date(31,7,2019)
dates = list(cal.businessDayList(cal_start,cal_end))
dates_num = [date.fromisoformat(d.ISO()).toordinal() for d in dates]
ref, end = dates[0], dates[-1]
curve = q.YieldTermStructureHandle(q.FlatForward(ref,.032,q.Actual365Fixed()))
rows = []
for look,lock,shift,(start,finish),asof in product(
    (0,2,5),(0,2),(False,True),
    ((q.Date(1,7,2019),q.Date(9,7,2019)),(q.Date(4,7,2019),q.Date(14,7,2019))),
    (ref,q.Date(28,6,2019),q.Date(9,7,2019),q.Date(15,7,2019))):
    if look == 0 and shift:
        continue
    q.Settings.instance().evaluationDate = asof
    idx = q.Sofr(curve)
    idx.clearFixings()
    known = [(d,.022 + .00013*(i%13)) for i,d in enumerate(dates) if d < asof]
    for day,rate in known:
        idx.addFixing(day,rate)
    coupon = q.OvernightIndexedCoupon(finish+8,1.,start,finish,idx,1.,0.,q.Date(),q.Date(),dc,
                                      False,q.RateAveraging.Compound,look,lock,shift)
    def ordinal(d):
        return date.fromisoformat(d.ISO()).toordinal()
    rows.append(([ordinal(asof),ordinal(start),ordinal(finish),look,lock,int(shift),len(known),
                  coupon.rate(),coupon.amount()],[(ordinal(d),v) for d,v in known],
                 [ordinal(d) for d in coupon.fixingDates()]))
with out.open("w") as f:
    print(len(rows),len(dates),curve.discount(end),file=f)
    print(*dates_num,file=f)
    for values,known,expected in rows:
        print(*values,file=f)
        for d,x in known:
            print(d,x,file=f)
        print(len(expected),*expected,file=f)
print(len(rows),"direct QuantLib convention cases")
