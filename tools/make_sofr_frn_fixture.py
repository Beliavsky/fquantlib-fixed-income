"""QuantLib 1.44 generic bond holding explicit compounded SOFR coupons."""
from pathlib import Path
from itertools import product
from datetime import date
import QuantLib as q

assert q.__version__ == "1.44"
dc=q.Actual360()
dates=lambda ds: [q.Date(x,7,2019) for x in ds]
proj_ref=q.Date(21,6,2019)
disc_ref=q.Date(1,7,2019)
curve_end=q.Date(31,7,2019)
cutoffs=dates([1,4,5,7,10,11,12])
starts=dates([1,9,15])
pay=dates([11,17,24])
ends=dates([9,15,22])
cal=q.Sofr().fixingCalendar()
business=list(cal.businessDayList(proj_ref,curve_end))
proj=q.YieldTermStructureHandle(q.FlatForward(proj_ref,.032,dc))
disc=q.YieldTermStructureHandle(q.FlatForward(disc_ref,.041,dc))
def ordinal(day):
    return date.fromisoformat(day.ISO()).toordinal()
rows=[]
for asof,lag,look,lock,gear in product(cutoffs,(0,2),(0,2,5),(0,1),(.8,1.)):
    q.Settings.instance().evaluationDate=asof
    q.Settings.instance().includeReferenceDateEvents=False
    sof=q.Sofr(proj)
    sof.clearFixings()
    known=[(day,.023+.00042*(i%8)) for i,day in enumerate(business) if day<asof]
    for day,r in known:
        sof.addFixing(day,r)
    shift=look==5
    spread=.0016
    face=1000000.
    leg=[q.OvernightIndexedCoupon(p,face,a,b,sof,gear,spread,q.Date(),q.Date(),dc,
                                  False,q.RateAveraging.Compound,look,lock,shift)
         for p,a,b in zip(pay,starts,ends)]
    # Generic bond appends redemption automatically (100 for this fixture).
    bond=q.Bond(lag,q.NullCalendar(),starts[0],leg)
    bond.setPricingEngine(q.DiscountingBondEngine(disc))
    rows.append(([ordinal(asof),ordinal(bond.settlementDate()),look,lock,int(shift),gear,spread,
                  len(known),bond.NPV(),bond.settlementValue(),bond.dirtyPrice(),bond.cleanPrice(),bond.accruedAmount()],
                 [(ordinal(d),r) for d,r in known]))
out=Path(__file__).resolve().parents[1]/"fixtures/sofr_frn.txt"
with out.open("w") as f:
    print(len(rows),len(business),ordinal(proj_ref),ordinal(disc_ref),ordinal(curve_end),proj.discount(curve_end),
          disc.discount(curve_end),file=f)
    print(*(ordinal(d) for d in business),file=f)
    print(*(ordinal(d) for d in starts+ends+pay),file=f)
    for head,tail in rows:
        print(*head,file=f)
        for d,r in tail:
            print(d,r,file=f)
print(f"{len(rows)} QuantLib comparisons")
