"""Direct QuantLib 1.44 RiskyBondEngine vs independent midpoint arithmetic."""
from datetime import date
from itertools import product
from pathlib import Path
from math import exp
import QuantLib as q

assert q.__version__ == "1.44"
ref=q.Date(4,1,2027)
dc=q.Actual365Fixed()
end=ref+1500
nodes=[ref,ref+260,ref+650,end]
n=6
q.Settings.instance().evaluationDate=ref
face=1e6
rows=[]
max_error=0.
def ordinal(d):
    return date.fromisoformat(d.ISO()).toordinal()
for start_offset,settle_choice,rate,recovery,hazard in product(
    (-250,-181,20),(0,1,2),(-.012,.045),(0.,.4,.75),((0.,0.,0.),(.025,.025,.025),(.14,.05,.20))):
    start=ref+start_offset
    dates=[start+x for x in (0,181,365,546,730,910,1095)]
    settle=(ref,ref+11,next(d for d in dates[1:] if d>ref))[settle_choice]
    settle=max(settle,start)
    discount=q.FlatForward(ref,rate,dc)
    default=q.HazardRateCurve(nodes,[hazard[0],*hazard],dc)
    surv=[default.survivalProbability(d) for d in nodes]
    coupons=[q.FixedRateCoupon(dates[i+1],face,.055,dc,dates[i],dates[i+1]) for i in range(n)]
    bond=q.Bond(settle-ref,q.NullCalendar(),start,coupons)
    bond.setPricingEngine(q.RiskyBondEngine(q.DefaultProbabilityTermStructureHandle(default),recovery,
                                          q.YieldTermStructureHandle(discount)))
    assert bond.settlementDate()==settle
    before=max(start,ref)
    cash_total=credit_total=settle_cf=settle_credit=0.
    for cp,d in zip(coupons,dates[1:]):
        if d<=ref:
            continue
        mid=before+(d-before)//2
        flow=cp.amount()*default.survivalProbability(d)*discount.discount(d)
        rec=face*recovery*default.defaultProbability(before,d)*discount.discount(mid)
        cash_total+=flow
        credit_total+=rec
        if d>settle:
            settle_cf+=flow
            settle_credit+=rec
        before=d
    maturity=dates[-1]
    principal=face*default.survivalProbability(maturity)*discount.discount(maturity)
    value=cash_total+principal+credit_total
    settlement=(settle_cf+settle_credit+principal)/discount.discount(settle)
    max_error=max(max_error,abs(value-bond.NPV()),abs(settlement-bond.settlementValue()))
    assert abs(value-bond.NPV())<5e-9
    assert abs(settlement-bond.settlementValue())<5e-9
    rows.append(([ordinal(start),ordinal(settle),rate,recovery,*surv,bond.accruedAmount()*face/100,
                  bond.NPV(),bond.settlementValue(),bond.dirtyPrice(),bond.cleanPrice(),cash_total,principal,credit_total,
                  settle_credit/discount.discount(settle)],
                 [(ordinal(d),cp.amount()) for d,cp in zip(dates[1:],coupons)]))
out=Path(__file__).resolve().parents[1]/"fixtures/risky_bond.txt"
with out.open("w") as f:
    print(len(rows),n,*map(ordinal,nodes),file=f)
    for header, coupons in rows:
        print(*header,file=f)
        for d,x in coupons:
            print(d,x,file=f)
print(len(rows),"QuantLib prices: independent max USD gap",max_error)
