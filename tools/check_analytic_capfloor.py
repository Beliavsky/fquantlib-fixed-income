"""Matched full cap/floor strips against QuantLib AnalyticCapFloorEngine."""
import argparse
import csv
import io
from pathlib import Path
import subprocess
import QuantLib as ql


def main(exe,write):
    today=ql.Date(15,1,2026)
    ql.Settings.instance().evaluationDate=today
    cal,dc=ql.NullCalendar(),ql.Actual365Fixed()
    knots=[today+ql.Period(y,ql.Years) for y in [0,3,7,12,18]]
    curves=[ql.FlatForward(today,-.006,dc),ql.FlatForward(today,.035,dc),
            ql.DiscountCurve(knots,[1.,.96,.85,.73,.57],dc,cal)]
    groups=[]
    cases=[]
    for curve in curves:
        handle=ql.YieldTermStructureHandle(curve)
        index=ql.IborIndex("qfCap6m",ql.Period(6,ql.Months),0,ql.USDCurrency(),cal,ql.Unadjusted,False,
                           ql.Actual360(),handle)
        for model_name,params in [("hw",(.10,.018)),("g2",(.09,.016,.30,.024,-.62))]:
            model=(ql.HullWhite if model_name=="hw" else ql.G2)(handle,*params)
            engine=ql.AnalyticCapFloorEngine(model) if model_name=="hw" else None
            for tenor in [3,7,12]:
                start=today+ql.Period(6,ql.Months)
                end=start+ql.Period(tenor,ql.Years)
                dates=ql.Schedule(start,end,ql.Period(ql.Semiannual),cal,ql.Unadjusted,ql.Unadjusted,
                                  ql.DateGeneration.Backward,False)
                leg=ql.IborLeg([100.],dates,index,ql.Actual360(),ql.Unadjusted)
                for k in [-.02,.005,.04,.10]:
                    for side in [1,-1]:
                        instrument=(ql.Cap if side==1 else ql.Floor)(leg,[k])
                        if engine is not None:
                            instrument.setPricingEngine(engine)
                        bond_sum=0.
                        a=len(cases)
                        for cf in leg:
                            coupon=ql.as_floating_rate_coupon(cf)
                            s=coupon.accrualStartDate()
                            u=coupon.date()
                            row=(model_name,side,k,dc.yearFraction(today,s),dc.yearFraction(today,u),
                                 coupon.accrualPeriod(),100.,1.,curve.discount(s),curve.discount(u))
                            factor=1+k*coupon.accrualPeriod()
                            bond_sum+=100*factor*model.discountBondOption(-side,1/factor,dc.yearFraction(today,s),
                                                                                  dc.yearFraction(today,u))
                            cases.append("\n".join(" ".join(map(str,r)) for r in [row,params]))
                        groups.append((a,len(cases),instrument.NPV() if engine is not None else bond_sum,model_name))
    payload=str(len(cases))+"\n"+"\n".join(cases)+"\n"
    r=subprocess.run([exe],input=payload,text=True,check=True,capture_output=True)
    rows=list(csv.DictReader(io.StringIO(r.stdout)))
    assert len(rows)==len(cases)
    assert all(int(row["status"])==0 for row in rows)
    for model_name in ["hw","g2"]:
        diffs=[abs(sum(float(row["price"]) for row in rows[a:b])-p) for a,b,p,m in groups if m==model_name]
        print(model_name,len(diffs),"strip comparisons; max error",max(diffs))
        assert max(diffs)<1e-9
    print(len(cases),"optionlets")
    if write:
        write.write_text("4\n"+"\n".join(cases[i] for i in (0,6,16,30))+"\n")


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    a=p.parse_args()
    main(a.exe,a.write)
