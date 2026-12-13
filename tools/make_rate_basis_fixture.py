"""Reference panels using QuantLib 1.44 OvernightIborBasisSwapRateHelper."""
from datetime import date
from itertools import product
from math import exp
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
ref = q.Date(11, 2, 2026)
q.Settings.instance().evaluationDate = ref
q.Settings.instance().enforcesTodaysHistoricFixings = False
act365 = q.Actual365Fixed()
act360 = q.Actual360()


def ordinal(d):
    return date.fromisoformat(d.ISO()).toordinal()


def swap_legs(helper, term):
    sw = helper.swap()
    on = [q.as_overnight_indexed_coupon(cf) for cf in sw.leg(0)]
    ib = [q.as_floating_rate_coupon(cf) for cf in sw.leg(1)]
    assert all(c.valueDates()[0] == c.accrualStartDate() and c.valueDates()[-1] == c.accrualEndDate() for c in on)
    starts = [term.valueDate(c.fixingDate()) for c in ib]
    ends = [term.maturityDate(d) for d in starts]
    taus = [term.dayCounter().yearFraction(a, b) for a, b in zip(starts, ends)]
    on_accrual = [on[0].accrualStartDate(), *[c.accrualEndDate() for c in on]]
    ib_accrual = [ib[0].accrualStartDate(), *[c.accrualEndDate() for c in ib]]
    on_pay, ib_pay = [c.date() for c in on], [c.date() for c in ib]
    on_tau, ib_tau = [c.accrualPeriod() for c in on], [c.accrualPeriod() for c in ib]
    assert helper.pillarDate() == max(on_pay + ib_pay + on_accrual + ib_accrual + ends)
    return on_accrual, on_pay, on_tau, ib_accrual, ib_pay, starts, ends, ib_tau, taus


def price(legs, on_curve, ib_curve, disc):
    oa, op, ot, _, ip, start, end, accrual, index = legs
    on = sum(disc.discount(p)*(on_curve.discount(a)/on_curve.discount(b)-1)
             for a, b, p in zip(oa, oa[1:], op))
    ib = sum(disc.discount(p)*t/i*(ib_curve.discount(a)/ib_curve.discount(b)-1)
             for a, b, p, t, i in zip(start, end, ip, accrual, index))
    an_on = sum(disc.discount(p)*t for p, t in zip(op, ot))
    an_ib = sum(disc.discount(p)*t for p, t in zip(ip, accrual))
    return (ib-on)/an_on, (on-ib)/an_ib, on, ib, an_on, an_ib


def flatten(legs):
    dates_i = {0, 1, 3, 4, 5, 6}
    return [list(map(ordinal, v)) if i in dates_i else v for i, v in enumerate(legs)]


def panel(holiday, rate, lag, freq, pattern):
    cal = q.UnitedStates(q.UnitedStates.GovernmentBond) if holiday else q.NullCalendar()
    on_curve = q.FlatForward(ref, rate, act365)
    disc_rate = rate + .007
    disc = q.FlatForward(ref, disc_rate, act365)
    dh = q.YieldTermStructureHandle(disc)
    on_index = q.OvernightIndex("Fixture ON", 0, q.USDCurrency(), cal, act360, q.YieldTermStructureHandle(on_curve))
    term = q.IborIndex("Fixture 3M", q.Period(3, q.Months), 2, q.USDCurrency(), cal, q.ModifiedFollowing, False, act360)
    rq = []
    helpers = []
    # Non-quarterly first/second tenors induce term value dates beyond the accrual end.
    for i, m in enumerate((5, 11, 24, 42)):
        on_term = pattern == 1 or (pattern == 2 and i % 2 == 1)
        quote = q.SimpleQuote(.002)
        helper = q.OvernightIborBasisSwapRateHelper(q.QuoteHandle(quote), q.Period(m, q.Months), 2, cal,
                                                    q.ModifiedFollowing, False, on_index, term, dh, False, lag,
                                                    freq, True, q.DateGeneration.Backward, q.RateAveraging.Compound,
                                                    False, on_term)
        rq.append((quote, on_term))
        helpers.append(helper)
    pillars = [h.pillarDate() for h in helpers]
    factors = [1.]
    prior = ref
    for d, extra in zip(pillars, (.0035, .007, -.001, .005)):
        factors.append(factors[-1] * exp(-(rate+extra)*act365.yearFraction(prior,d)))
        prior = d
    truth = q.DiscountCurve([ref, *pillars], factors, act365)
    entries = []
    for h, (quote, on_term) in zip(helpers, rq):
        legs = swap_legs(h, term)
        target = price(legs, on_curve, truth, disc)[int(on_term)]
        quote.setValue(target)
        entries.append((legs, on_term, target))
    fit = q.PiecewiseLogLinearDiscount(ref, helpers, act365)
    refs = [fit.discount(d) for d in pillars]
    assert max(abs(a-b) for a,b in zip(refs,factors[1:])) < 1e-10
    assert max(abs(h.impliedQuote()-e[2]) for h,e in zip(helpers,entries)) < 1e-11
    holdings=[]
    projected_term = term.clone(q.YieldTermStructureHandle(fit))
    for months in (8, 17, 31):
        h = q.OvernightIborBasisSwapRateHelper(q.QuoteHandle(q.SimpleQuote(.001)), q.Period(months, q.Months),
                                              2, cal, q.ModifiedFollowing, False, on_index, term, dh, False, lag,
                                              freq, True, q.DateGeneration.Backward)
        legs=swap_legs(h,term)
        x=price(legs,on_curve,fit,disc)
        def schedule(tenor):
            return q.Schedule(h.earliestDate(), h.earliestDate()+q.Period(months,q.Months), tenor, cal,
                              q.ModifiedFollowing, q.ModifiedFollowing, q.DateGeneration.Backward, False)
        ol=q.OvernightLeg([1.],schedule(q.Period(freq)),on_index,paymentLag=lag)
        tl=q.IborLeg([1.],schedule(q.Period(3,q.Months)),projected_term,paymentLag=lag,withIndexedCoupons=True)
        assert [c.date() for c in ol]==legs[1] and [c.date() for c in tl]==legs[4]
        sw=q.Swap(ol,tl)
        sw.setPricingEngine(q.DiscountingSwapEngine(dh))
        op,ip,opa,ipa=-sw.legNPV(0),sw.legNPV(1),-1e4*sw.legBPS(0),1e4*sw.legBPS(1)
        direct=((ip-op)/opa,(op-ip)/ipa,op,ip,opa,ipa)
        assert max(abs(a-b) for a,b in zip(x,direct)) < 1e-11,(x,direct,months,holiday,lag)
        holdings.append((legs,direct))
    return rate,disc_rate,entries,pillars,refs,holdings


all_panels=[panel(*p) for p in product((False,True),(-.012,.043),(0,3),(q.Quarterly,q.Semiannual,q.Annual),range(3))]
ext=0
out=Path(__file__).resolve().parents[1]/"fixtures"/"rate_basis.txt"
with out.open("w") as f:
    print(len(all_panels),file=f)
    for on,disc,items,pillars,refs,holdout in all_panels:
        print(ordinal(ref),on,disc,len(items),len(holdout),file=f)
        for (legs,on_term,target),pillar,df in zip(items,pillars,refs):
            ext+=int(max(legs[6])>max(max(legs[1]),max(legs[4])))
            print(1+int(on_term),target,ordinal(pillar),df,len(legs[1]),len(legs[4]),file=f)
            for a in flatten(legs):
                print(*a,file=f)
        for legs,expected in holdout:
            print(*expected,len(legs[1]),len(legs[4]),file=f)
            for a in flatten(legs):
                print(*a,file=f)
print(len(all_panels),"QuantLib panels, with",ext,"pillars past both final payments")
assert ext > 0
