"""Build independent synthetic G2 swaption panels with QuantLib 1.44."""
from pathlib import Path
import math
import QuantLib as ql


def row(out, xs):
    print(*(format(x,'.17g') if isinstance(x,float) else x for x in xs),file=out)


def main():
    if ql.__version__!="1.44":
        raise RuntimeError("QuantLib 1.44 is required to regenerate the fixture")
    today=ql.Date(2,ql.January,2024)
    ql.Settings.instance().evaluationDate=today
    dc=ql.Actual365Fixed()
    cal=ql.NullCalendar()
    yts=ql.YieldTermStructureHandle(ql.FlatForward(today,.03,dc))
    index=ql.IborIndex("FitG2-1Y",ql.Period(1,ql.Years),0,ql.EURCurrency(),cal,ql.Unadjusted,False,dc,yts)
    path=Path(__file__).resolve().parents[1]/"fixtures"/"g2_calibration.txt"
    with path.open("w",encoding="utf-8",newline="\n") as out:
        print("# QuantLib G2 synthetic European swaption panel",file=out)
        row(out,[2])
        for panel,(a,sigma,b,eta,rho) in enumerate(((.035,.011,.45,.020,-.71),(.075,.012,.69,.025,-.57))):
            g2=ql.G2(yts,a,sigma,b,eta,rho)
            engine=ql.G2SwaptionEngine(g2,7.,256)
            expiries=[1,2,3,5,8]
            tenors=[1,3,5,7,10]
            row(out,[len(expiries)*len(tenors),panel,a,sigma,b,eta,rho])
            for expiry in expiries:
                for tenor in tenors:
                    hold=(1 if expiry==3 else 0)+(2 if tenor==7 else 0)
                    start=cal.advance(today,ql.Period(expiry,ql.Years))
                    end=cal.advance(start,ql.Period(tenor,ql.Years))
                    schedule=ql.Schedule(start,end,ql.Period(1,ql.Years),cal,ql.Unadjusted,
                                         ql.Unadjusted,ql.DateGeneration.Backward,False)
                    t=dc.yearFraction(today,start)
                    d=yts.discount(start)
                    ts=[dc.yearFraction(today,x) for x in list(schedule)[1:]]
                    dfs=[yts.discount(x) for x in list(schedule)[1:]]
                    taus=[dc.yearFraction(x,y) for x,y in zip(list(schedule),list(schedule)[1:])]
                    k=(d-dfs[-1])/sum(x*y for x,y in zip(taus,dfs))
                    k+=.002*(-1)**(expiry+tenor)
                    side=1 if expiry%2 else -1
                    typ=ql.VanillaSwap.Payer if side==1 else ql.VanillaSwap.Receiver
                    swap=ql.VanillaSwap(typ,100.,schedule,k,dc,schedule,index,0.,dc,ql.Unadjusted)
                    opt=ql.Swaption(swap,ql.EuropeanExercise(start))
                    opt.setPricingEngine(engine)
                    clean=opt.NPV()
                    scale=.4+.08*tenor
                    premium=clean+(.003*math.sin(2.3*expiry+.7*tenor)*scale if panel and not hold else 0.)
                    row(out,[tenor,hold,side,t,d,k,premium,clean,scale])
                    row(out,ts)
                    row(out,dfs)
                    row(out,taus)
    print(path)


if __name__=="__main__":
    main()
