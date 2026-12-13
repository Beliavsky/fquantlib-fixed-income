"""Common-settlement clean-price spline fixtures from QuantLib 1.44."""
from datetime import date
from itertools import product
from math import exp, sin
from pathlib import Path
import QuantLib as q

assert q.__version__=="1.44"
ref=q.Date(10,2,2026)
q.Settings.instance().evaluationDate=ref
dc=q.Actual365Fixed()
ac=q.ActualActual(q.ActualActual.Bond)
cal=q.NullCalendar()
ordinal=lambda d:date.fromisoformat(d.ISO()).toordinal()
train=[12,18,24,36,48,60,72,84,96,120,144,180,216,240,300,360]
hold=[30,66,108,156,276,348]
dest=Path(__file__).resolve().parent.parent/"fixtures/exponential_spline.txt"
with dest.with_suffix(".tmp").open("w") as out:
    print(4,file=out)
    for stress,noisy in product((False,True),repeat=2):
        coefficients=(2.2,-1.3,.1) if stress else (.75,.12,.13)
        decay=.053 if stress else .043
        param=q.Array([*coefficients[1:],decay])
        method=q.ExponentialSplinesFitting(True,q.Array(),q.Array(),0.,1.e9,3)
        exact=q.FittedBondDiscountCurve(ref,method,param,q.Date(10,2,2060),dc)
        rows=[]
        helpers=[]
        weights=[]
        for i,m in enumerate(train+hold):
            start=q.Date(15,9,2025)
            sched=q.Schedule(start,start+q.Period(m,q.Months),q.Period(6,q.Months),cal,
                             q.Unadjusted,q.Unadjusted,q.DateGeneration.Backward,False)
            coupon=.013+.0037*(i%11)
            bond=q.FixedRateBond(0,100.,sched,[coupon],ac,q.Unadjusted)
            accrued=bond.accruedAmount(ref)
            assert bond.settlementDate()==ref
            cf={}
            for cash in bond.cashflows():
                if cash.date()>ref: cf[cash.date()]=cf.get(cash.date(),0.)+cash.amount()
            dates=list(cf)
            pays=list(cf.values())
            price=q.BondFunctions.cleanPrice(bond,exact,ref)
            predicted=sum(c*sum(v*exp(-(ii+1)*decay*dc.yearFraction(ref,d)) for ii,v in enumerate(coefficients))
                          for d,c in cf.items())-accrued
            assert abs(price-predicted)<1.e-11
            w=.6+.2*(i%5)
            if i<len(train):
                price+=int(noisy)*.008*sin(i*1.73)
                helper=q.FixedRateBondHelper(q.QuoteHandle(q.SimpleQuote(price)),0,100.,sched,[coupon],ac,q.Unadjusted)
                helpers.append(helper)
                weights.append(w)
            rows.append((bond,dates,pays,accrued,price,w))
        method=q.ExponentialSplinesFitting(True,q.Array(weights),q.Array(),0.,1.e9,3)
        fitted=q.FittedBondDiscountCurve(ref,helpers,dc,method,1.e-12,20000,param,.001)
        print(ordinal(ref),len(train),len(hold),int(noisy),decay,file=out)
        print(*coefficients,file=out)
        for bond,dates,pays,a,p,w in rows:
            print(len(dates),a,p,w,q.BondFunctions.cleanPrice(bond,fitted,ref),fitted.discount(dates[-1]),file=out)
            print(*map(ordinal,dates),file=out)
            print(*pays,file=out)
dest.with_suffix(".tmp").replace(dest)
