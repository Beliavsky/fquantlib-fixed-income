"""Test held-out z-spreads against independently shifted cash flows and QuantLib."""
import argparse
from datetime import date, timedelta
from math import exp
from pathlib import Path
import subprocess

import QuantLib as ql

from check_treasury_curve import S, qdate


def main(exe,write):
    fixture = Path(__file__).resolve().parents[1]/"fixtures"/"treasury_curve.txt"
    lines=fixture.read_text().splitlines()
    today,n,m=lines[0].split()
    assert today==str(S)
    dc=ql.Actual365Fixed()
    cal=ql.NullCalendar()
    settle=qdate(S)
    ql.Settings.instance().evaluationDate=settle
    refs=[]
    hold=[]
    source_dates=[S+timedelta(days=d) for d in (31,91,183,365)]
    source_dates += [date(y,2,15) for y in (2028,2029,2031,2036,2046,2056)]
    zeros=[.035,.034,.033,.032,.031,.032,.034,.038,.04,.041]
    dfs=[exp(-r*(d-S).days/365) for d,r in zip(source_dates,zeros)]
    source=ql.DiscountCurve([settle,*map(qdate,source_dates)],[1.0,*dfs],dc,cal)
    issue=date(2025,2,15)
    for year,rate in [(2027,.026),(2030,.038),(2032,.0525),(2037,.046),(2040,.055),(2052,.035)]:
        last=date(year,2,15)
        assert last not in source_dates
        schedule=ql.Schedule(qdate(issue),qdate(last),ql.Period(ql.Semiannual),cal,ql.Unadjusted,
                             ql.Unadjusted,ql.DateGeneration.Backward,False)
        bond_dc=ql.ActualActual(ql.ActualActual.ISMA,schedule)
        bond=ql.FixedRateBond(0,100,schedule,[rate],bond_dc,ql.Unadjusted)
        accrued=ql.BondFunctions.accruedAmount(bond,settle)
        flows=[(dc.yearFraction(settle,cf.date()),cf.amount()*source.discount(cf.date()))
               for cf in bond.cashflows() if cf.date()>settle]

        def pv(z):
            return sum(p*exp(-z*t) for t,p in flows)

        for spread in [-.0125,-.0015,0.,.0065,.0275]:
            true_dirty = pv(spread)
            clean = true_dirty-accrued
            qspread = ql.BondFunctions.zSpread(bond,ql.BondPrice(clean,ql.BondPrice.Clean),source,dc,
                                               ql.Continuous,ql.Annual,settle,1e-13,200,0.)
            duration=sum(t*p*exp(-spread*t) for t,p in flows)/true_dirty
            dv01=duration*true_dirty/10000
            refs.append((spread,qspread,pv(0.),true_dirty,duration,dv01))
            hold.append(f"zspread {issue} {last} {rate:.17g} {clean:.17g}")
    lines[0]=f"{today} {n} {int(m)+len(hold)}"
    payload="\n".join(lines+hold)+"\n"
    r=subprocess.run([exe],input=payload,check=True,capture_output=True,text=True)
    split=[row.split(",") for row in r.stdout.splitlines()]
    got=[row for row in split if row[0]=="zspread"]
    assert len(got)==len(refs)
    e1,e2,ep,ed,edv=0.,0.,0.,0.,0.
    for row,ref in zip(got,refs):
        assert int(row[-1])==0,row
        z,bp,base,target,value,resid,duration,dv01=map(float,row[2:-1])
        spread,qspread,base_ref,price,duration_ref,dv01_ref=ref
        e1=max(e1,abs(z-spread))
        e2=max(e2,abs(z-qspread))
        ep=max(ep,abs(base-base_ref),abs(target-price),abs(value-price),abs(resid))
        ed=max(ed,abs(duration-duration_ref))
        edv=max(edv,abs(dv01-dv01_ref))
        assert abs(bp-10000*z)<1e-10
    assert max(e1,e2)<1e-11 and ep<1e-9 and ed<1e-9 and edv<1e-10
    if write:
        lines[0]=f"{today} {n} 4"
        write.write_text("\n".join(lines[:1+int(n)]+[lines[1+int(n)],hold[0],hold[4],hold[-1]])+"\n")
    print(len(refs),"held-out coupon-bond quotes; max errors [injected spread, QL spread, dirty, duration, DV01]")
    print(e1,e2,ep,ed,edv)


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    a=p.parse_args()
    main(a.exe,a.write)
