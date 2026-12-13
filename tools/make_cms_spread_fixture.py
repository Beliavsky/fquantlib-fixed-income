"""QuantLib 1.44 end-to-end coupons and an independent SciPy conditional-payoff oracle."""
from itertools import product
from math import exp, log, sqrt, pi
from pathlib import Path
import QuantLib as q
from scipy.integrate import quad
from scipy.special import ndtr

assert q.__version__ == "1.44"
ref = q.Date(4, 1, 2027)
q.Settings.instance().evaluationDate = ref
cal, dc = q.NullCalendar(), q.Actual365Fixed()

def oracle(ad1, ad2, g1, g2, v1, v2, rho, t, model, s1, s2, k, side):
    w1, w2 = v1*sqrt(t), v2*sqrt(t)
    mean = g1*ad1+g2*ad2
    def normal(z):
        return exp(-z*z/2)/sqrt(2*pi)
    if model == 2:
        sd = sqrt((g1*w1+rho*g2*w2)**2+(1-rho*rho)*(g2*w2)**2)
        d = side*(mean-k)
        return max(0, d) if sd == 0 else d*ndtr(d/sd)+sd*normal(d/sd)
    a, b = g1*(ad1+s1), -g2*(ad2+s2)
    strike = k+g1*s1+g2*s2
    residual = w1*sqrt(max(0,1-rho*rho))
    def integrand(z):
        m = a*exp(rho*w1*z-(rho*w1)**2/2)
        h = b*exp(w2*z-w2*w2/2)+strike
        if h <= 0 or residual == 0:
            val = max(side*(m-h),0)
        else:
            d = log(m/h)/residual
            val = side*(m*ndtr(side*(d+residual/2))-h*ndtr(side*(d-residual/2)))
        return val*normal(z)
    # Fixed small panels keep a deep OTM exercise region from being missed.
    return sum(quad(integrand, z, z+1, epsabs=2e-15)[0] for z in range(-15,15))

def ql_coupon(model, years, rho, s1, s2, offset, weights):
    typ = q.Normal if model == 2 else q.ShiftedLognormal
    v1, v2 = (.0075,.009) if model == 2 else (.30,.20)
    start = ref+q.Period(years,q.Years)
    end = start+q.Period("6M")
    pay = end+7
    volm, shiftm = q.Matrix(2,2), q.Matrix(2,2)
    for i in range(2):
        volm[i][0], volm[i][1] = v2, v1
        shiftm[i][0], shiftm[i][1] = s2, s1
    vs = q.SwaptionVolatilityStructureHandle(q.SwaptionVolatilityMatrix(
        ref,cal,q.Unadjusted,[start,start+365],[q.Period("2Y"),q.Period("10Y")],volm,dc,True,typ,shiftm))
    fund = q.YieldTermStructureHandle(q.FlatForward(ref,.022,dc))
    def swap(label, tenor, rate):
        p = q.YieldTermStructureHandle(q.FlatForward(ref,rate,dc))
        ix = q.IborIndex(label,q.Period("6M"),0,q.USDCurrency(),cal,q.Unadjusted,False,q.Actual360(),p)
        return q.SwapIndex(label,q.Period(tenor),0,q.USDCurrency(),cal,q.Period("1Y"),q.Unadjusted,dc,ix,fund)
    leg1, leg2 = swap("CMS10","10Y",.030), swap("CMS2","2Y",.025)
    settings = q.LinearTsrPricerSettings()
    settings.withRateBound(.0001 if model==1 else -.25,.40)
    single = q.LinearTsrPricer(vs,q.QuoteHandle(q.SimpleQuote(.04)),fund,settings)
    means = []
    for idx in (leg1,leg2):
        cp = q.CmsCoupon(pay,1e6,start,end,0,idx,1,0,q.Date(),q.Date(),dc)
        cp.setPricer(single)
        means.append(cp.adjustedFixing())
    g1,g2 = weights
    idx = q.SwapSpreadIndex("CMS10m2",leg1,leg2,g1,g2)
    pr = q.LognormalCmsSpreadPricer(single,q.QuoteHandle(q.SimpleQuote(rho)),fund,64)
    gear, spread = 2.5,.0015
    k = offset
    strike = gear*k+spread
    raw = q.CmsSpreadCoupon(pay,1e6,start,end,0,idx,gear,spread,q.Date(),q.Date(),dc)
    cap = q.CappedFlooredCmsSpreadCoupon(pay,1e6,start,end,0,idx,gear,spread,strike,q.nullDouble(),
                                        q.Date(),q.Date(),dc)
    floor = q.CappedFlooredCmsSpreadCoupon(pay,1e6,start,end,0,idx,gear,spread,q.nullDouble(),strike,
                                          q.Date(),q.Date(),dc)
    for instrument in (raw,cap,floor):
        instrument.setPricer(pr)
    r = raw.rate()
    c, p = r-cap.rate(), floor.rate()-r
    t = dc.yearFraction(ref,start)
    params = [*means,g1,g2,v1,v2,rho,t,model,1e6,raw.accrualPeriod(),fund.discount(pay),gear,spread,strike,s1,s2]
    expected = [gear*oracle(*means,g1,g2,v1,v2,rho,t,model,s1,s2,k,side) for side in (1,-1)]
    return params, r, (c,p), expected

def main():
    rows = []
    ma = 0.
    for model,years,rho,k,weights in product((1,2),(1,4),(-.55,.50,.93),(-.01,.004,.025),((1.,-1.),(1.2,-.75))):
        s1 = s2 = .015 if model==1 and years==4 else 0.
        params, r, ql, expected = ql_coupon(model,years,rho,s1,s2,k,weights)
        ma = max(ma,*(abs(a-b) for a,b in zip(ql,expected)))
        rows.append([*params,r,*ql,*expected])
    params, r, ql, expected = ql_coupon(1,1,.50,.02,.01,-.010,(1.,-1.))
    rows.append([*params,r,*ql,*expected])
    print("direct QuantLib ordinary cases",len(rows)-1,"max rate difference vs SciPy",ma)
    print("unequal-shifts negative-strike coupon rates: QuantLib",ql,"SciPy",expected)
    path = Path(__file__).resolve().parents[1]/"fixtures/cms_spread.txt"
    with path.open("w") as f:
        print(len(rows),file=f)
        for row in rows:
            print(" ".join(format(v,".17g") for v in row),file=f)

if __name__ == "__main__":
    main()
