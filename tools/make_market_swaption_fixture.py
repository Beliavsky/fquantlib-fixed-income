"""Generate synthetic QuantLib 1.44 Black/Bachelier swaption fixtures."""
from pathlib import Path
from itertools import product
import math
import QuantLib as ql


def row(out, values):
    print(*(f"{v:.17g}" if isinstance(v, float) else v for v in values), file=out)


def main():
    if ql.__version__ != "1.44":
        raise RuntimeError("QuantLib 1.44 required to regenerate the fixture")
    today = ql.Date(2, ql.January, 2024)
    ql.Settings.instance().evaluationDate = today
    cal = ql.TARGET()
    dc = ql.Actual365Fixed()
    cases = list(product((0, 2, 7), (1, 4, 10), (-.015, .023), (0., .0034),
                         (1, -1), (1, 2), (0, 1, 2)))
    filename = Path(__file__).resolve().parents[1]/"fixtures"/"market_swaption.txt"
    with filename.open("w", encoding="utf-8", newline="\n") as out:
        print("# QuantLib 1.44 quoted-volatility swaptions; per-unit prices", file=out)
        row(out, [len(cases)])
        for expiry_years, tenor, rate, spread, side, model, settlement in cases:
            days = [today, today+365, today+1096, today+3653, today+7305]
            fwds = [math.exp(-dc.yearFraction(today, d)*(rate + .002*i)) for i,d in enumerate(days)]
            dfs = [math.exp(-dc.yearFraction(today, d)*(.011 + .0007*i)) for i,d in enumerate(days)]
            fwd = ql.YieldTermStructureHandle(ql.DiscountCurve(days, fwds, dc))
            disc = ql.YieldTermStructureHandle(ql.DiscountCurve(days, dfs, dc))
            index = ql.Euribor6M(fwd)
            expiry = cal.advance(today, ql.Period(expiry_years, ql.Years)) if expiry_years else cal.advance(today, 37, ql.Days)
            start = index.valueDate(expiry)
            end = cal.advance(start, ql.Period(tenor, ql.Years))
            fixed_sched = ql.Schedule(start,end,ql.Period(1,ql.Years),cal,ql.ModifiedFollowing,
                                      ql.ModifiedFollowing,ql.DateGeneration.Backward,False)
            float_sched = ql.Schedule(start,end,ql.Period(6,ql.Months),cal,ql.ModifiedFollowing,
                                      ql.ModifiedFollowing,ql.DateGeneration.Backward,False)
            swap_type = ql.VanillaSwap.Payer if side==1 else ql.VanillaSwap.Receiver
            def swap_at(k):
                return ql.VanillaSwap(swap_type,1.,fixed_sched,k,dc,
                                      float_sched,index,spread,index.dayCounter())
            swap=swap_at(0.)
            swap.setPricingEngine(ql.DiscountingSwapEngine(disc))
            strike=swap.fairRate()+(.0028*(-1)**(tenor+settlement+(side+1)//2))
            swap=swap_at(strike)
            st,sm=[(ql.Settlement.Physical,ql.Settlement.PhysicalOTC),
                   (ql.Settlement.Cash,ql.Settlement.ParYieldCurve),
                   (ql.Settlement.Cash,ql.Settlement.CollateralizedCashPrice)][settlement]
            option=ql.Swaption(swap,ql.EuropeanExercise(expiry),st,sm)
            vol = .31 if model==1 else .0087
            shift = (.035 if rate<0 else (.012 if expiry_years==7 else 0.)) if model==1 else 0.
            handle = ql.QuoteHandle(ql.SimpleQuote(vol))
            option.setPricingEngine(ql.BlackSwaptionEngine(disc,handle,dc,shift) if model==1 else
                                    ql.BachelierSwaptionEngine(disc,handle,dc))
            ft=swap.fixedLeg()
            fl=swap.floatingLeg()
            def tau(leg):
                return [ql.as_coupon(c).accrualPeriod() for c in leg]
            row(out,[len(ft),len(fl),side,model,settlement,strike,dc.yearFraction(today,expiry),vol,
                     shift,spread,disc.discount(start),option.NPV(),option.delta(),option.vega(),
                     option.atmForward(),option.strike(),option.annuity()])
            row(out,tau(ft))
            row(out,[disc.discount(c.date()) for c in ft])
            row(out,[dc.yearFraction(start,c.date()) for c in ft])
            row(out,tau(fl))
            row(out,[disc.discount(c.date()) for c in fl])
            row(out,[ql.as_floating_rate_coupon(c).rate()-spread for c in fl])
    print(filename)


if __name__=="__main__":
    main()
