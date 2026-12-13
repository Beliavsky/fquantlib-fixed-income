"""Generate fixed-hazard fair quotes and direct inverse-method checks with QuantLib 1.44."""
from datetime import date
from itertools import product
from pathlib import Path
import QuantLib as q

assert q.__version__ == "1.44"
ref = q.Date(4, 1, 2027)
setting = q.Settings.instance()
setting.evaluationDate = ref
setting.includeReferenceDateEvents = False
setting.includeTodaysCashFlows = False
dc = q.Actual365Fixed()
coupon_dc = q.Actual360()
last_dc = q.Actual360(True)
q_buyer = q.Protection.Buyer
face = 1e7

def ordinal(d):
    return date.fromisoformat(d.ISO()).toordinal()

rows = []
max_invert = max_spread = 0.
for style, fwd, recovery, hazard, coupon in product(range(3),(-.012,.037),(.2,.4,.6),(.005,.025,.12),(.01,.05)):
    offsets = ([0,89,180,270],[-30,90,180,365],[-51,39,129,220])[style]
    dates = [ref+x for x in offsets]
    ps = dates[0]
    schedule = q.Schedule(dates,q.WeekendsOnly(),q.Unadjusted)
    settle = ref + (5 if style == 2 else 3)
    discount = q.FlatForward(ref,fwd,dc)
    dh = q.YieldTermStructureHandle(discount)
    credit = q.FlatHazardRate(ref,q.QuoteHandle(q.SimpleQuote(hazard)),dc)
    engine = q.IsdaCdsEngine(q.DefaultProbabilityTermStructureHandle(credit),recovery,dh)
    def inst(u):
        return q.CreditDefaultSwap(q_buyer,face,u,coupon,schedule,q.Following,coupon_dc,True,True,ps,settle,
                                   q.FaceValueClaim(),last_dc,style>0,ref)
    base = inst(0.)
    base.setPricingEngine(engine)
    fair_spread = base.fairSpread()
    fair_upfront = base.fairUpfront()
    accr = base.accrualRebate()
    acc = accr.amount() if accr else 0.
    assert not accr or accr.date()==settle
    cash = face*fair_upfront-acc
    reverse = inst(fair_upfront)
    implied = reverse.impliedHazardRate(0.,dh,dc,recovery,1e-13,q.CreditDefaultSwap.ISDA)
    q_spread = reverse.conventionalSpread(recovery,dh,dc,q.CreditDefaultSwap.ISDA)
    max_invert=max(max_invert,abs(implied-hazard))
    max_spread=max(max_spread,abs(q_spread-fair_spread))
    assert abs(implied-hazard)<5e-12
    assert abs(q_spread-fair_spread)<1e-9
    rows.append(([ordinal(ps),ordinal(settle),fwd,recovery,coupon,acc/(face*coupon),hazard,
                  fair_spread,fair_upfront,acc,cash],
                 [ordinal(d) for d in dates],[ordinal(c.date()) for c in base.coupons()]))
with (Path(__file__).resolve().parents[1] / 'fixtures/cds_conversion.txt').open('w') as f:
    print(len(rows),ordinal(ref),file=f)
    for data, dates, pay in rows:
        print(*data,file=f)
        print(*dates,*pay,file=f)
print(len(rows),'fixture rows; direct QL inverse hazard and spread max residuals',max_invert,max_spread)
