"""QuantLib callable tree and direct discount checks on matched event grids."""
import argparse
import csv
from datetime import date
import io
from math import exp
from pathlib import Path
import subprocess

import QuantLib as ql


def main(exe,write,bk=False):
    today=ql.Date(15,1,2026)
    ql.Settings.instance().evaluationDate=today
    cal=ql.NullCalendar()
    dc=ql.Actual365Fixed()
    curve_dates=[today+ql.Period(y,ql.Years) for y in (0,1,3,6,10,15)]
    curves=[[exp(-r*dc.yearFraction(today,d)) for d in curve_dates] for r in ((.008,.04) if bk else (-.005,.04))]
    curves.append([1.0,.975,.912,.80,.675,.50])
    tasks=[]
    answers=[]
    for dfs in curves:
        curve=ql.DiscountCurve(curve_dates,dfs,dc,cal)
        curve_times=[(dc.yearFraction(today,d),df) for d,df in zip(curve_dates,dfs)]
        for horizon in [5,10]:
            maturity=today+ql.Period(horizon,ql.Years)
            schedule=ql.Schedule(today,maturity,ql.Period(ql.Semiannual),cal,ql.Unadjusted,ql.Unadjusted,
                                 ql.DateGeneration.Backward,False)
            accrual=ql.ActualActual(ql.ActualActual.ISMA,schedule)
            coupon=.055
            reference=ql.FixedRateBond(0,100,schedule,[coupon],accrual,ql.Unadjusted)
            cash={}
            for cf in reference.cashflows():
                cash[cf.date()]=cash.get(cf.date(),0.)+cf.amount()
            for steps in [64,192]:
                for a,sigma in ([(.05,.20),(.14,.38)] if bk else [(.05,.012),(.14,.024)]):
                    model=(ql.BlackKarasinski if bk else ql.HullWhite)(ql.YieldTermStructureHandle(curve),a,sigma)
                    for offsets in [[],[0],[-45],[0,183]]:
                        call_dates=[today+ql.Period(2,ql.Years)+day for day in offsets]
                        schedule_calls=ql.CallabilitySchedule()
                        caps={}
                        for d in call_dates:
                            cp=100.+ql.BondFunctions.accruedAmount(reference,d)
                            caps[d]=cp
                            schedule_calls.append(ql.Callability(ql.BondPrice(100.,ql.BondPrice.Clean),
                                                                 ql.Callability.Call,d))
                        events=sorted(set(cash)|set(caps))
                        ts=[(dc.yearFraction(today,d),cash.get(d,0.),caps.get(d,-1.)) for d in events]
                        target=ql.CallableFixedRateBond(0,100,schedule,[coupon],accrual,ql.Unadjusted,
                                                       100.,today,schedule_calls)
                        target.setPricingEngine(ql.TreeCallableFixedRateBondEngine(model,steps))
                        qprice=target.dirtyPrice()
                        p0=sum(cf*curve.discount(d) for d,cf in cash.items())
                        rows=[(a,sigma,steps,0.,len(curve_times),len(ts)),*curve_times,*ts]
                        tasks.append("\n".join(" ".join(map(str,row)) for row in rows))
                        answers.append((qprice,p0,bool(call_dates)))
    payload=str(len(tasks))+"\n"+"\n".join(tasks)+"\n"
    r=subprocess.run([exe]+(["--bk"] if bk else []),input=payload,text=True,capture_output=True,check=True)
    rows=list(csv.DictReader(io.StringIO(r.stdout)))
    assert len(rows)==len(answers)
    ec,es,ef=0.,0.,0.
    for i,(row,(q,p0,is_callable)) in enumerate(zip(rows,answers)):
        assert int(row["status"])==0,(i,row)
        value=float(row["callable_dirty"])
        straight=float(row["straight_dirty"])
        ec=max(ec,abs(value-q))
        es=max(es,abs(straight-p0))
        ef=max(ef,abs(float(row["max_df_error"])))
        assert value<=straight+1e-11
        if not is_callable:
            assert abs(value-straight)<1e-11
    print(len(rows),"QuantLib comparisons; max price, straight PV and curve fitting error",ec,es,ef)
    assert ec<(1e-6 if bk else 3e-8) and es<1e-10 and ef<1e-12
    if write:
        indices=[64,65,66,67]
        write.write_text(str(len(indices))+"\n"+"\n".join(tasks[i] for i in indices)+"\n")


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    p.add_argument("--bk",action="store_true")
    a=p.parse_args()
    main(a.exe,a.write,a.bk)
