"""Sparse fixed-beta shifted-Black SABR cube fixtures, QuantLib 1.44."""
from itertools import product
from pathlib import Path
import QuantLib as q

assert q.__version__=="1.44"
today=q.Date(15,1,2026)
q.Settings.instance().evaluationDate=today
cal,dc,ac=q.NullCalendar(),q.Actual365Fixed(),q.Actual360()
ym=lambda m:q.Period(m,q.Months)
e=[ym(12),ym(36)]
s=[ym(24),ym(120)]
k=[-.018,-.011,-.005,0.,.005,.012,.02]
dest=Path(__file__).resolve().parent.parent/"fixtures/sabr_swaption_cube.txt"
with dest.with_suffix(".tmp").open("w") as out:
    print(2,file=out)
    for rate,weight in ((-.006,False),(.028,True)):
        curve=q.YieldTermStructureHandle(q.FlatForward(today,rate,dc))
        ix=q.IborIndex("SABR Cube",ym(12),0,q.USDCurrency(),cal,q.Unadjusted,False,ac,curve)
        long=q.SwapIndex("SABR Cube long",ym(60),0,q.USDCurrency(),cal,ym(12),q.Unadjusted,ac,ix)
        short=q.SwapIndex("SABR Cube short",ym(24),0,q.USDCurrency(),cal,ym(12),q.Unadjusted,ac,ix)
        sh=[[.037,.04],[.043,.045]]
        beta=.60
        params=[(.025+.004*i+.003*j,beta,.35+.08*i+.025*j,-.25+.12*i-.08*j)
                for i,j in product(range(2),repeat=2)]
        na=[[.20]*2 for _ in range(2)]
        quote=lambda arr:[[q.QuoteHandle(q.SimpleQuote(val)) for val in row] for row in arr]
        matrix=lambda a:q.SwaptionVolatilityMatrix(today,cal,q.Unadjusted,e,s,quote(a),dc,False,q.ShiftedLognormal,sh)
        tmp=q.InterpolatedSwaptionVolatilityCube(q.SwaptionVolatilityStructureHandle(matrix(na)),e,s,k,
               quote([[0.]*len(k) for _ in range(4)]),long,short,False)
        ts=[dc.yearFraction(today,tmp.optionDateFromTenor(u)) for u in e]
        fs=[[tmp.atmStrike(tmp.optionDateFromTenor(u),v) for v in s] for u in e]
        atm=[[0.]*2 for _ in range(2)]
        spreads=[]
        for m,(i,j) in enumerate(product(range(2),repeat=2)):
            f=fs[i][j]
            atm[i][j]=q.shiftedSabrVolatility(f,f,ts[i],*params[m],sh[i][j])
            spreads.append([q.shiftedSabrVolatility(f+z,f,ts[i],*params[m],sh[i][j])-atm[i][j] for z in k])
        guesses=[(.028,beta,.42,-.20)]*4
        cube=q.SabrSwaptionVolatilityCube(q.SwaptionVolatilityStructureHandle(matrix(atm)),
                 e,s,k,quote(spreads),long,short,weight,quote(guesses),[False,True,False,False],False)
        print(beta,int(weight),file=out)
        print(*ts,file=out); print(2.,10.,file=out); print(*k,file=out)
        for rows in (atm,sh,fs,spreads):
            for row in rows: print(*row,file=out)
        off=(-.016,-.012,-.001,0.,.002,.009,.018)
        points=list(product((ts[0],(ts[0]+ts[1])/2,ts[1]),(2.,4.5,7.,10.),off))
        print(len(points),file=out)
        for t,tenor,z in points:
            sm=cube.smileSection(t,tenor)
            f=sm.atmLevel()
            strike=f+z
            print(t,tenor,strike,f,sm.volatility(strike),file=out)
dest.with_suffix(".tmp").replace(dest)
