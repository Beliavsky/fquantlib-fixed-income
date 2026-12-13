"""Direct QuantLib 1.44 LinearTsrPricer reference, fixed rate bounds."""
from itertools import product
from pathlib import Path
import QuantLib as q

assert q.__version__ == "1.44"
ref=q.Date(4,1,2027)
q.Settings.instance().evaluationDate=ref
cal=q.NullCalendar()
dc=q.Actual365Fixed()
end=ref+q.Period(40,q.Years)
rows=[]
cases=product((1,2),(-.012,.035),(1,5),(2,10),(0.,.046),(False,True),(0,9))
for model,rate,fix_year,tenor,mean,dual,lag in cases:
    shift=.045 if model==1 and rate<0 else 0.
    vol=.34 if model==1 else .011
    proj=q.YieldTermStructureHandle(q.FlatForward(ref,rate,dc))
    fund=q.YieldTermStructureHandle(q.FlatForward(ref,rate+.007 if dual else rate,dc))
    cup=q.YieldTermStructureHandle(q.FlatForward(ref,rate-.004 if dual else rate,dc))
    typ=q.Normal if model==2 else q.ShiftedLognormal
    v=q.SwaptionVolatilityStructureHandle(q.ConstantSwaptionVolatility(ref,cal,q.Unadjusted,vol,dc,typ,shift))
    lower=-.25 if model==2 else .0001-shift
    upper=.32 if model==2 else .32-shift
    settings=q.LinearTsrPricerSettings()
    settings.withRateBound(lower+shift,upper+shift)
    pr=q.LinearTsrPricer(v,q.QuoteHandle(q.SimpleQuote(mean)),cup,settings)
    index=q.IborIndex("CMSIbor",q.Period("6M"),0,q.USDCurrency(),cal,q.Unadjusted,False,q.Actual360(),proj)
    si=q.SwapIndex("CMSIndex",q.Period(tenor,q.Years),0,q.USDCurrency(),cal,q.Period("1Y"),q.Unadjusted,dc,index,fund)
    start=ref+q.Period(fix_year,q.Years)
    accrual_end=start+q.Period("6M")
    pay=accrual_end+lag
    forward=si.fixing(start)
    nominal=1.e6
    gear=1.25 if dual else 1.
    spread=.0015 if dual else 0.
    cap=gear*(forward+.006)+spread
    floor=gear*(forward-.005)+spread
    raw=q.CmsCoupon(pay,nominal,start,accrual_end,0,si,gear,spread,q.Date(),q.Date(),dc)
    col=q.CappedFlooredCmsCoupon(pay,nominal,start,accrual_end,0,si,gear,spread,cap,floor,q.Date(),q.Date(),dc)
    c=q.CappedFlooredCmsCoupon(pay,nominal,start,accrual_end,0,si,gear,spread,cap,q.nullDouble(),q.Date(),q.Date(),dc)
    for coupon in [raw,col,c]:
        coupon.setPricer(pr)
    dates=[start+q.Period(k,q.Years) for k in range(tenor+1)]
    rows.append(([model,tenor,start.ISO(),pay.ISO(),vol,shift,lower,upper,forward,mean,dc.yearFraction(ref,start),
        nominal,raw.accrualPeriod(),gear,spread,cap,floor,fund.discount(end),cup.discount(end),raw.rate(),col.rate(),
        col.price(cup),raw.rate()-c.rate(),col.rate()-c.rate()],
        [[dates[k].ISO(),dc.yearFraction(dates[k-1],dates[k])] for k in range(1,len(dates))]))
def line(row):
    return " ".join(format(v,".17g") if isinstance(v,float) else str(v) for v in row)
f=Path(__file__).resolve().parents[1]/"fixtures/cms_tsr.txt"
with f.open("w") as out:
    print(len(rows),ref.ISO(),end.ISO(),file=out)
    for values,leg in rows:
        print(line(values),file=out)
        for x in leg:
            print(line(x),file=out)
