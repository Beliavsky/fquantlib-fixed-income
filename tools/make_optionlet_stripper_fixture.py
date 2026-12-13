"""Generate direct QuantLib 1.44 OptionletStripper1 comparisons."""
from itertools import product
from pathlib import Path

import QuantLib as ql

assert ql.__version__ == "1.44"
ref=ql.Date(15,1,2027)
end=ql.Date(15,1,2030)
ql.Settings.instance().evaluationDate=ref
cal=ql.NullCalendar()
dc=ql.Actual365Fixed()
dcc=ql.Actual360()
panels=[]
for model, rate, fixed_cut in product((1,2),(-.015,.035),(False,True)):
    shift=.05 if model==1 and rate<0 else 0.
    qlmodel=ql.ShiftedLognormal if model==1 else ql.Normal
    proj=ql.YieldTermStructureHandle(ql.FlatForward(ref,rate,dc))
    disc=ql.YieldTermStructureHandle(ql.FlatForward(ref,.022,dc))
    index=ql.IborIndex("Strip3M",ql.Period(3,ql.Months),0,ql.USDCurrency(),
                        cal,ql.Unadjusted,False,dcc,proj)
    strikes=[rate+x for x in [-.009,-.004,0.,.004,.009]]
    tenors=[ql.Period(3*(i+2),ql.Months) for i in range(7)]
    quotes=ql.Matrix(len(tenors),len(strikes))
    for i,j in product(range(len(tenors)),range(len(strikes))):
        if model==1:
            quotes[i][j]=.29+.013*i+.018*abs(j-2)
        else:
            quotes[i][j]=.009+.00035*i+.0006*abs(j-2)
    surface=ql.CapFloorTermVolSurface(ref,cal,ql.Unadjusted,tenors,strikes,quotes,dc)
    switch=rate+.002 if fixed_cut else ql.nullDouble()
    strip=ql.OptionletStripper1(surface,index,switch,1e-13,500,disc,qlmodel,shift)
    days=strip.optionletFixingDates()
    rates=strip.atmOptionletRates()
    times=strip.optionletFixingTimes()
    prices=strip.capFloorPrices()
    optionlets=strip.optionletPrices()
    rows=[]
    for i,d in enumerate(days):
        maturity=index.maturityDate(index.valueDate(d))
        cols=[]
        for j in range(len(strikes)):
            cols.append([quotes[i][j], prices[i][j], optionlets[i][j], strip.optionletVolatilities(i)[j]])
        rows.append(([d.ISO(),maturity.ISO(),dcc.yearFraction(d,maturity),rates[i],times[i]],cols))
    panels.append(([model,int(fixed_cut),shift,disc.discount(end),strip.switchStrike()],strikes,rows))
def line(values):
    return " ".join(format(v,".17g") if isinstance(v,float) else str(v) for v in values)
path=Path(__file__).resolve().parents[1]/"fixtures/optionlet_stripper.txt"
with path.open("w") as f:
    print(len(panels),len(tenors),len(strikes),ref.ISO(),end.ISO(),file=f)
    for header,strikes,rows in panels:
        print(line(header),file=f)
        print(line(strikes),file=f)
        for coupon,values in rows:
            print(line(coupon),file=f)
            for row in values:
                print(line(row),file=f)
