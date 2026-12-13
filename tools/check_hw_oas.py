"""Continuous OAS using matched QuantLib callable-bond trees."""
import argparse
import csv
import io
from math import exp
from pathlib import Path
import subprocess
import QuantLib as ql


def main(exe,write,bk=False):
    t=ql.Date(15,1,2026)
    ql.Settings.instance().evaluationDate=t
    cal,dc=ql.NullCalendar(),ql.Actual365Fixed()
    tasks,refs=[],[]
    for slope in ([.01,.037] if bk else [-.005,.037]):
        knots=[t,t+ql.Period(5,ql.Years),t+ql.Period(12,ql.Years)]
        dfs=[exp(-slope*dc.yearFraction(t,d)) for d in knots]
        handle=ql.YieldTermStructureHandle(ql.DiscountCurve(knots,dfs,dc,cal))
        for years in [5,10]:
            end=t+ql.Period(years,ql.Years)
            schedule=ql.Schedule(t,end,ql.Period(ql.Semiannual),cal,ql.Unadjusted,ql.Unadjusted,
                                 ql.DateGeneration.Backward,False)
            accrual=ql.ActualActual(ql.ActualActual.ISMA,schedule)
            ref=ql.FixedRateBond(0,100,schedule,[.05],accrual,ql.Unadjusted)
            cash={}
            for cf in ref.cashflows():
                cash[cf.date()]=cash.get(cf.date(),0.)+cf.amount()
            for offsets in [[],[0],[-45,183]]:
                calls=ql.CallabilitySchedule()
                cap={}
                for off in offsets:
                    d=t+ql.Period(2,ql.Years)+off
                    cap[d]=101+ql.BondFunctions.accruedAmount(ref,d)
                    calls.append(ql.Callability(ql.BondPrice(101.,ql.BondPrice.Clean),ql.Callability.Call,d))
                b=ql.CallableFixedRateBond(0,100,schedule,[.05],accrual,ql.Unadjusted,100.,t,calls)
                sigma=.27 if bk else .02
                model=(ql.BlackKarasinski if bk else ql.HullWhite)(handle,.09,sigma)
                b.setPricingEngine(ql.TreeCallableFixedRateBondEngine(model,100))
                event=sorted(set(cash)|set(cap))
                prices=lambda s: b.cleanPriceOAS(s,handle,dc,ql.Continuous,ql.Annual,t)
                for injected in [-.015,0.,.008,.033]:
                    target=prices(injected)
                    q=b.OAS(target,handle,dc,ql.Continuous,ql.Annual,t,1.e-12,250,0.)
                    up,down,center=prices(q+.0001),prices(q-.0001),prices(q)
                    refs.append((q,injected,target,(down-up)/(.0002*center),
                                 (down+up-2*center)/(1.e-8*center)))
                    rows=[(.09,sigma,100,target,len(knots),len(event))]
                    rows.extend((dc.yearFraction(t,d),df) for d,df in zip(knots,dfs))
                    rows.extend((dc.yearFraction(t,d),cash.get(d,0.),cap.get(d,-1.)) for d in event)
                    tasks.append("\n".join(" ".join(map(str,row)) for row in rows))
    payload=str(len(tasks))+"\n"+"\n".join(tasks)+"\n"
    out=subprocess.run([exe,"--bk-oas" if bk else "--oas"],input=payload,text=True,capture_output=True,check=True)
    rows=list(csv.DictReader(io.StringIO(out.stdout)))
    assert len(rows)==len(refs)
    errs=[0.]*5
    for r,(q,i,p,d,c) in zip(rows,refs):
        assert int(r["status"])==0,r
        g=float(r["oas"])
        diffs=[g-q,g-i,float(r["dirty_model"])-p,float(r["duration"])-d,float(r["convexity"])-c]
        errs=[max(x,abs(y)) for x,y in zip(errs,diffs)]
    print(len(rows),"QuantLib OAS cases: max QL spread, injected spread, price, duration, convexity errors",errs)
    assert max(errs[:2])<2.e-10 and errs[2]<1.e-8 and errs[3]<1.e-7 and errs[4]<2.e-5
    if write:
        write.write_text("3\n"+"\n".join(tasks[i] for i in (24,31,43))+"\n")


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    p.add_argument("--bk",action="store_true")
    a=p.parse_args()
    main(a.exe,a.write,a.bk)
