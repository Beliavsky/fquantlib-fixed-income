"""Verify explicit-payment seasoned OIS against QuantLib 1.44 and Decimal math."""
from decimal import Decimal as D, getcontext
from itertools import product
from pathlib import Path
import QuantLib as q

assert q.__version__ == "1.44"
getcontext().prec = 45
days = [q.Date(x, 6 if x == 28 else 7, 2019) for x in [28,1,2,3,5,8,9,10,11,12,15,16,17]]
dc = q.Actual360()
n, k = D("1e8"), D(".0261")
q.Settings.instance().evaluationDate = days[7]
observations = [D(v) for v in [".025",".0242",".0251",".0256",".0259",".0248",".0245"]]
discount = {8: D(1),9: D(".9999"),12: D(".99925"),13: D(".99910")}
discount[10] = (discount[9].ln()+(discount[12].ln()-discount[9].ln())/5).exp()
dh = q.YieldTermStructureHandle(q.DiscountCurve([days[i-1] for i in (8,9,12,13)],
                                               [float(discount[i]) for i in (8,9,12,13)],dc))

def growth(rates, weights):
    factor = D(1)
    for r, w in zip(rates, weights):
        factor *= 1 + r*w/360
    return factor-1

rows=[]
worst=0
for cut,nday,inc,payer,lag,r in product((8,9,12),(8,9),(False,True),(False,True),(0,1),(D(".03"),D(".04"))):
    ph = q.YieldTermStructureHandle(q.DiscountCurve(days[7:9],[1.,float(1/(1+r/360))],dc))
    sofr=q.Sofr(ph)
    sofr.clearFixings()
    for d,x in zip(days,observations):
        sofr.addFixing(d,float(x))
    fixed=[q.FixedRateCoupon(days[p-1],float(n),float(k),dc,a,b)
           for p,a,b in zip((9+lag,12),(days[1],days[6]),(days[6],days[9]))]
    floating=[q.OvernightIndexedCoupon(days[p-1],float(n),a,b,sofr,1.,0.,q.Date(),q.Date(),dc,
                                      False,q.RateAveraging.Compound,1,0,True)
              for p,a,b in zip((9,12),(days[1],days[6]),(days[6],days[9]))]
    swap=q.Swap([fixed,floating],[payer,not payer])
    swap.setPricingEngine(q.DiscountingSwapEngine(dh,inc,days[cut-1],days[nday-1]))
    sign = 1 if payer else -1
    actual = [swap.NPV(), -sign*swap.legNPV(0), sign*swap.legNPV(1), swap.legBPS(0)]
    def df(p):
        return discount[p]/discount[nday] if p>cut or (p==cut and inc) else D(0)
    annuity=n*(8*df(9+lag)+3*df(12))/360
    present=n*(growth(observations[:5],[3,1,1,2,3])*D(8)/10*df(9)+growth(observations[5:]+[r],[1,1,1])*df(12))
    expected=[sign*(present-k*annuity),k*annuity,present,-sign*annuity/10000]
    dif=max(abs(a-float(b)) for a,b in zip(actual,expected))
    worst=max(worst,dif)
    assert dif<2e-7,(cut,nday,inc,payer,lag,r,actual,expected)
    rows.append([cut,nday,int(inc),int(payer),lag,r,*actual])
out=Path(__file__).resolve().parents[1]/"fixtures/seasoned_ois.txt"
with out.open("w") as f:
    print(len(rows),file=f)
    for row in rows:
        print(*row,file=f)
print(f"{len(rows)} QuantLib and Decimal cases, worst USD gap {worst:.6g}")
