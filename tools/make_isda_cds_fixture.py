"""Generate direct pinned QuantLib 1.44 references for explicit-curve ISDA pricing."""
from datetime import date
from itertools import product
from math import exp, expm1, log
from pathlib import Path
import QuantLib as q

assert q.__version__ == "1.44"
ref = q.Date(4, 1, 2027)
s = q.Settings.instance()
s.evaluationDate = ref
s.includeReferenceDateEvents = False
s.includeTodaysCashFlows = None
dc = q.Actual365Fixed()
calendar = q.WeekendsOnly()
claim = q.FaceValueClaim()
face, rate = 1e7, .0125

def ordinal(d):
    return date.fromisoformat(d.ISO()).toordinal()

def engine(credit, discount, rec, half=True, piece=True, include=False):
    return q.IsdaCdsEngine(q.DefaultProbabilityTermStructureHandle(credit), rec,
                           q.YieldTermStructureHandle(discount), include, q.IsdaCdsEngine.Taylor,
                           q.IsdaCdsEngine.HalfDayBias if half else q.IsdaCdsEngine.NoBias,
                           q.IsdaCdsEngine.Piecewise if piece else q.IsdaCdsEngine.Flat)

def instrument(schedule, side, notional, upfront, running, coupon_dc, ps, upday, last_dc, rebate, conv):
    return q.CreditDefaultSwap(side, notional, upfront, running, schedule, conv, coupon_dc,
                               True, True, ps, upday, claim, last_dc, rebate, ref)

discount_days = [ref, ref+28, ref+133, ref+420]
survival_days = [ref, ref+61, ref+160, ref+420]
rows = []
for style, disc_style, rec, buyer, half, piece, basis in product(
        range(3), (0, 1), (.20, .60), (False, True), (False, True), (False, True), (360,365)):
    accrual_offsets = ([0, 89, 180, 274], [-43, 49, 142, 233], [19, 111, 201, 296])[style]
    date_list = [ref+x for x in accrual_offsets]
    ps = date_list[0] - (2 if style == 2 else 0)
    discount_forwards = ((-.013, -.04, .023), (.028, .031, .048))[disc_style]
    hazard_forwards = ((.013, .04, .018), (.042, .016, .061))[disc_style]
    df, cs = [1.], [1.]
    for j in range(3):
        df.append(df[-1]*exp(-discount_forwards[j]*(discount_days[j+1]-discount_days[j])/365))
        cs.append(cs[-1]*exp(-hazard_forwards[j]*(survival_days[j+1]-survival_days[j])/365))
    discount = q.DiscountCurve(discount_days, df, dc)
    credit = q.HazardRateCurve(survival_days, [hazard_forwards[0], *hazard_forwards], dc)
    daycount = q.Actual360() if basis == 360 else dc
    last = style == 1 and basis == 360
    last_dc = q.Actual360(True) if last else daycount
    up = (-.023, .048, .003)[style]
    upday = ref + (0, 3, 20)[style]
    include = style == 0 and buyer
    # Omit fair upfront for excluded same-day cash. SWIG raises when that result is null.
    cds = instrument(q.Schedule(date_list, calendar, q.Unadjusted), q.Protection.Buyer if buyer else q.Protection.Seller,
                     face, up, rate, daycount, ps, upday, last_dc, style == 1, q.Following)
    e = engine(credit, discount, rec, half, piece, include)
    cds.setPricingEngine(e)
    rebate = cds.accrualRebate()
    rebate_day, rebate_years = (ordinal(rebate.date()), rebate.amount()/(face*rate)) if rebate else (0,0.)
    pay = [ordinal(c.date()) for c in cds.coupons()]
    vals = [cds.NPV(),cds.defaultLegNPV(),cds.couponLegNPV(),cds.upfrontNPV(),
            cds.accrualRebateNPV(),cds.couponLegBPS(),cds.fairSpread(),
            cds.fairUpfront() if upday>ref or include else 0.]
    rows.append(([ordinal(ps),1 if buyer else -1,int(half),int(piece),basis,int(last),int(include),
                  ordinal(upday),up,rebate_day,rebate_years,rec,*df,*cs,*vals],
                 [ordinal(d) for d in date_list],pay))

out = Path(__file__).resolve().parents[1] / "fixtures/isda_cds.txt"
with out.open("w") as f:
    print(len(rows),*map(ordinal,discount_days),*map(ordinal,survival_days),file=f)
    for params, accrual, pay in rows:
        print(*params,file=f)
        print(*accrual,*pay,file=f)

# The source-derived edge predictions are also executed against QuantLib.
for fwd, h, end, knot in [(-.05,.0025,3650,0),(-.10,.01,3650,0),(.03,.005,90,1),(.03,.005,90,2),(-.02,.02,90,0)]:
    disc = q.FlatForward(ref, fwd, dc)
    if knot:
        credit = q.HazardRateCurve([ref,ref+knot,ref+end,ref+end+1],[.50,.50,h,h],dc)
    else:
        credit = q.FlatHazardRate(ref,q.QuoteHandle(q.SimpleQuote(h)),dc)
    cds = instrument(q.Schedule([ref,ref+end]),q.Protection.Buyer,face,0.,.01,q.Actual360(),
                     ref,ref+3,q.Actual360(),False,q.Unadjusted)
    cds.setPricingEngine(engine(credit,disc,.4))
    split = [0,knot,end] if knot else [0,end]
    exact = 0.
    for a,b in zip(split,split[1:]):
        d0,d1 = [disc.discount(ref+i) for i in (a,b)]
        s0,s1 = [credit.survivalProbability(ref+i) for i in (a,b)]
        x = log(d0*s0/(d1*s1))
        exact += .6*face*d0*s0*log(s0/s1)*(-expm1(-x)/x if x else 1.)
    print("Protection edge: QuantLib, exact", cds.defaultLegNPV(), exact)
print(len(rows),"direct QuantLib prices")
