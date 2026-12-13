"""Direct QuantLib 1.44 and independent frozen-amount discounting comparisons."""
from datetime import date
from itertools import product
from math import exp
from pathlib import Path
import QuantLib as q

assert q.__version__ == "1.44"
dc, clock = q.Actual360(), q.Actual365Fixed()
cal=q.Sofr().fixingCalendar()
date0=q.Date(21,6,2019)
ref=q.Date(1,7,2019)
horizon=q.Date(1,8,2022)
business=list(cal.businessDayList(date0,horizon))
proj=q.YieldTermStructureHandle(q.FlatForward(date0,.028,dc))
dcurve=q.FlatForward(ref,.037,clock)
disc=q.YieldTermStructureHandle(dcurve)
def ord_(d):
    return date.fromisoformat(d.ISO()).toordinal()
rows=[]
worst=0
for (asof,settle),last,look,contract in product(
    ((q.Date(5,7,2019),q.Date(7,7,2019)),(q.Date(10,7,2019),q.Date(10,7,2019)),(q.Date(10,7,2019),q.Date(11,7,2019))),
    (q.Date(22,7,2019),q.Date(22,10,2019),q.Date(22,7,2022)),(0,5),(.001,.004)):
    q.Settings.instance().evaluationDate=asof
    sof=q.Sofr(proj)
    sof.clearFixings()
    known=[(d,.026+.00015*(i%9)) for i,d in enumerate(business) if d<asof]
    for d,r in known:
        sof.addFixing(d,r)
    starts=[ref,q.Date(9,7,2019),q.Date(15,7,2019)]
    ends=[q.Date(9,7,2019),q.Date(15,7,2019),last]
    pays=[q.Date(11,7,2019),q.Date(17,7,2019),cal.advance(last,2,q.Days)]
    face=1e6
    leg=[q.OvernightIndexedCoupon(p,face,a,b,sof,1.,contract,q.Date(),q.Date(),dc,
                                  False,q.RateAveraging.Compound,look,1,look!=0)
         for a,b,p in zip(starts,ends,pays)]
    bond=q.Bond(0,q.NullCalendar(),ref,leg)
    bond.setPricingEngine(q.DiscountingBondEngine(disc))
    accrued=bond.accruedAmount(settle)
    flows=[(cf.amount(),clock.yearFraction(settle,cf.date()),dcurve.discount(cf.date())/dcurve.discount(settle))
           for cf in bond.cashflows() if cf.date()>settle]
    for target in (-.018,0.,.0065,.031):
        quote=q.BondFunctions.cleanPrice(bond,dcurve,target,q.Continuous,q.Annual,settle)
        qz=q.BondFunctions.zSpread(bond,q.BondPrice(quote,q.BondPrice.Clean),dcurve,q.Continuous,q.Annual,settle,1e-13)
        discounted=[(amt*d*exp(-target*t),t) for amt,t,d in flows]
        pv=sum(a for a,_ in discounted)
        derivative=sum(a*t for a,t in discounted)
        duration=derivative/pv
        worst=max(worst,abs(pv*100/face-accrued-quote))
        assert abs(pv*100/face-accrued-quote)<5e-11
        assert abs(qz-target)<3e-12
        rows.append(([ord_(asof),ord_(settle),look,contract,len(known),quote,qz,accrued,pv*100/face,duration,
                      derivative*1e-4],[(ord_(d),r) for d,r in known],list(map(ord_,starts+ends+pays))))
out=Path(__file__).resolve().parents[1]/"fixtures/sofr_frn_zspread.txt"
with out.open("w") as f:
    print(len(rows),len(business),ord_(date0),ord_(ref),ord_(horizon),proj.discount(horizon),dcurve.discount(horizon),file=f)
    print(*(ord_(d) for d in business),file=f)
    for header,known,coupon_dates in rows:
        print(*header,file=f)
        print(*coupon_dates,file=f)
        for d,x in known:
            print(d,x,file=f)
print(len(rows),"direct QuantLib inversions, independent clean price max gap",worst)
