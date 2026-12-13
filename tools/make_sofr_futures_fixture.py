"""QuantLib 1.44 fixtures and historical NY Fed SOFR settlement reconstructions."""
from pathlib import Path
import csv
import datetime as dt
import math
import QuantLib as ql

ROOT=Path(__file__).resolve().parents[1]
DC=ql.Actual365Fixed()
CAL=ql.Sofr().fixingCalendar()


def day(d):
    return dt.date(d.year(),int(d.month()),d.dayOfMonth()).toordinal()


def row(out, xs):
    print(*(format(x,".17g") if isinstance(x,float) else x for x in xs),file=out)


def boundaries(start,end):
    d=CAL.adjust(start,ql.Preceding)
    dates=[d]
    while d<end:
        d=CAL.advance(d,1,ql.Days)
        dates.append(d)
    return dates


def hist_case(out):
    with (ROOT/"fixtures"/"sofr_fixings_historical.csv").open() as infile:
        rates={dt.date.fromisoformat(x["effective_date"]).toordinal():float(x["percent"])/100
               for x in csv.DictReader(infile)}
    def iso(s):
        return dt.date.fromisoformat(s).toordinal()
    cases=[(1,"2018-10-01","2018-11-01",97.818,22),(1,"2018-11-01","2018-12-01",97.778,20),
           (1,"2018-12-01","2019-01-01",97.657,20),(3,"2019-06-19","2019-09-18",97.6718,63)]
    row(out,[len(cases)])
    for kind,a,b,final,nf in cases:
        a,b=iso(a),iso(b)
        dates=[max(d for d in rates if d<=a)]+sorted(d for d in rates if a<d<b)+[min(d for d in rates if d>=b)]
        fix=[rates[d] for d in dates[:-1]]
        weights=[min(y,b)-max(x,a) for x,y in zip(dates,dates[1:])]
        assert len(fix)==nf and sum(weights)==b-a
        rate=(math.fsum(r*w for r,w in zip(fix,weights))/(b-a) if kind==1 else
              math.expm1(math.fsum(math.log1p(r*w/360) for r,w in zip(fix,weights)))*360/(b-a))
        assert abs(100-round(100*rate,3 if kind==1 else 4)-final)<1e-12
        row(out,[kind,a,b,dates[-1],len(dates),len(fix),100*(1-rate),final])
        row(out,dates)
        row(out,fix)


def futures_cases(out):
    startset=[(1,ql.Date(1,7,2024),ql.Date(1,8,2024)),
              (1,ql.Date(1,9,2024),ql.Date(1,10,2024)),
              (1,ql.Date(1,8,2024),ql.Date(1,9,2024)),
              (3,ql.Date(19,6,2024),ql.Date(18,9,2024)),
              (3,ql.Date(20,3,2024),ql.Date(19,6,2024))]
    cases=[]
    for kind,start,end in startset:
        for asof in (CAL.adjust(start-8),CAL.advance(start,8,ql.Days),CAL.adjust(end-1,ql.Preceding)):
            for today in (False,True):
                for rate in (-.012,.041):
                    cases.append((kind,start,end,asof,today,rate))
    row(out,[len(cases)])
    for kind,start,end,asof,today,rate in cases:
        ql.Settings.instance().evaluationDate=asof
        ql.IndexManager.instance().clearHistories()
        nodes=[asof,asof+11,asof+41,asof+366]
        dfs=[math.exp(-(rate+i*.002)*DC.yearFraction(asof,d)) for i,d in enumerate(nodes)]
        fc=ql.DiscountCurve(nodes,dfs,DC)
        idx=ql.Sofr(ql.YieldTermStructureHandle(fc))
        dates=boundaries(start,end)
        fix=[]
        for i,d in enumerate(dates[:-1]):
            if d<asof or (d==asof and today):
                fix.append(rate+(i%4-1)*.001)
                idx.addFixing(d,fix[-1])
        conv=.001 if today else -.0003
        future=ql.OvernightIndexFuture(idx,start,end,ql.QuoteHandle(ql.SimpleQuote(conv)),
                                       ql.RateAveraging.Simple if kind==1 else ql.RateAveraging.Compound)
        row(out,[kind,day(start),day(end),day(asof),len(dates),len(fix),conv,future.NPV()])
        row(out,map(day,dates))
        if fix:
            row(out,fix)
        row(out,map(day,nodes))
        row(out,dfs)


def curve_cases(out):
    # SR1 months used here have business-day ends, so the QL and native pillar rules coincide.
    specs=[(1,7,2024),(1,9,2024),(1,10,2024),(3,9,2024),(3,12,2024),(3,3,2025),
           (3,6,2025),(3,9,2025)]
    levels=[-.012,.001,.019,.049]
    row(out,[len(levels)])
    for level in levels:
        asof=ql.Date(12,7,2024)
        ql.Settings.instance().evaluationDate=asof
        ql.IndexManager.instance().clearHistories()
        idx=ql.Sofr()
        dates=boundaries(ql.Date(1,7,2024),ql.Date(1,8,2024))
        fix=[level+(i%3)*.001 for i,d in enumerate(dates[:-1]) if d<asof]
        idx.addFixings(dates[:len(fix)],fix)
        prices=[100*(1-level-.00052*i+.0007*math.sin(i)) for i in range(len(specs))]
        convexities=[.00007*i for i in range(len(specs))]
        helpers=[ql.SofrFutureRateHelper(p,month,year,ql.Monthly if kind==1 else ql.Quarterly,c)
                 for (kind,month,year),p,c in zip(specs,prices,convexities)]
        curve=ql.PiecewiseLogLinearDiscount(asof,helpers,DC)
        curve.discount(helpers[-1].pillarDate())
        row(out,[day(asof),len(specs)])
        rows=list(zip(helpers,specs,prices,convexities))
        for j,(helper,(kind,month,year),p,c) in reversed(list(enumerate(rows))):
            start,end=helper.earliestDate(),helper.maturityDate()
            dates=boundaries(start,end)
            known=fix if j==0 else []
            if kind==1:
                assert dates[-1]==end
            row(out,[kind,day(start),day(end),len(dates),len(known),p,c,curve.discount(end)])
            row(out,map(day,dates))
            if known:
                row(out,known)
        queries=[asof+i for i in (1,7,30,75,110,140,190,270,320,415)]
        row(out,[len(queries)])
        for d in queries:
            row(out,[day(d),curve.discount(d)])
    ql.IndexManager.instance().clearHistories()


if __name__=="__main__":
    if ql.__version__!="1.44":
        raise RuntimeError("Fixture comparison pinned to QuantLib 1.44")
    with (ROOT/"fixtures"/"sofr_futures.txt").open("w",encoding="utf-8",newline="\n") as out:
        print("# New York Fed/CME historical finals and QuantLib 1.44 curve fixtures",file=out)
        hist_case(out)
        futures_cases(out)
        curve_cases(out)
