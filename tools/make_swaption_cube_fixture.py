"""Quote-spread cube reference from QuantLib 1.44."""
from pathlib import Path
import QuantLib as q

assert q.__version__=="1.44"
today=q.Date(15,1,2026)
q.Settings.instance().evaluationDate=today
cal, dc, ac = q.NullCalendar(),q.Actual365Fixed(),q.Actual360()
ym=lambda m:q.Period(m,q.Months)
ax=[ym(m) for m in (12,24,36)]
ay=[ym(m) for m in (24,60,120)]
sx=[ax[0],ax[-1]]
sy=[ay[0],ay[-1]]
kk=[-.02,-.007,0.,.009,.02]
dest=Path(__file__).resolve().parent.parent/"fixtures/swaption_cube.txt"
with dest.with_suffix(".tmp").open("w") as out:
    print(2,file=out)
    for norm in (False,True):
        qtype=q.Normal if norm else q.ShiftedLognormal
        scale=.04 if norm else 1.
        rates=q.YieldTermStructureHandle(q.FlatForward(today,-.006,dc))
        ix=q.IborIndex("Cube",ym(12),0,q.USDCurrency(),cal,q.Unadjusted,False,ac,rates)
        long=q.SwapIndex("Cube long",ym(60),0,q.USDCurrency(),cal,ym(12),q.Unadjusted,ac,ix)
        short=q.SwapIndex("Cube short",ym(24),0,q.USDCurrency(),cal,ym(12),q.Unadjusted,ac,ix)
        atm=[[scale*(.18+.014*i+.025*j+.006*i*j) for j in range(3)] for i in range(3)]
        shifts=[[0. if norm else .04+.002*i+.001*j for j in range(3)] for i in range(3)]
        spread=[[scale*((.004+.002*i+.002*j)*(b-2)**2+.0015*(b-2)+.001*i*j*(b-2))
                 for b in range(5)] for i in range(2) for j in range(2)]
        matrix=q.SwaptionVolatilityMatrix(today,cal,q.Unadjusted,ax,ay,[[q.QuoteHandle(q.SimpleQuote(v)) for v in row] for row in atm],dc,False,qtype,shifts)
        cube=q.InterpolatedSwaptionVolatilityCube(q.SwaptionVolatilityStructureHandle(matrix),sx,sy,kk,
             [[q.QuoteHandle(q.SimpleQuote(item)) for item in row] for row in spread],long,short,False)
        def t(u): return dc.yearFraction(today,matrix.optionDateFromTenor(u))
        print(2 if norm else 1,file=out)
        print(*map(t,ax),file=out)
        print(*(u.length()/12 for u in ay),file=out)
        print(*map(t,sx),file=out)
        print(*(u.length()/12 for u in sy),file=out)
        print(*kk,file=out)
        for row in atm+shifts+spread: print(*row,file=out)
        tenors=(12,18,24,27,36)
        swaps=(24,36,60,102,120)
        strikes=(-.019,-.011,-.007,0.,.002,.018,.019)
        print(len(tenors)*len(swaps)*len(strikes),file=out)
        for m in tenors:
            e=matrix.optionDateFromTenor(ym(m))
            for n in swaps:
                sw=ym(n)
                f=cube.atmStrike(e,sw)
                for off in strikes:
                    k=f+off
                    av=matrix.volatility(e,sw,k)
                    sh=matrix.shift(e,sw)
                    v=cube.volatility(e,sw,k)
                    print(t(ym(m)),sw.length()/12,f,k,v,av,sh,file=out)
dest.with_suffix(".tmp").replace(dest)
