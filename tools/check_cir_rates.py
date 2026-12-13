"""QuantLib and SciPy checks for plain and curve-shifted CIR bond options."""
import argparse
import csv
import io
from math import exp, expm1, log, sqrt
from pathlib import Path
import subprocess

import QuantLib as ql
from scipy.stats import ncx2


def scipy_ref(params,side,t,u,k,market=None):
    r0,theta,a,sigma=params
    h=sqrt(a*a+2*sigma*sigma)

    def ab(x):
        w=-expm1(-h*x)
        b=2*w/((a+h)+(h-a)*exp(-h*x))
        la=(log(2*h/((a+h)+(h-a)*exp(-h*x)))+(a-h)*x/2)*2*a*theta/(sigma*sigma)
        return la,b

    at,bt=ab(t)
    au,bu=ab(u)
    df0,df1=exp(at-bt*r0),exp(au-bu*r0)
    d0,d1=market or (df0,df1)
    la,b=ab(u-t)
    if not t or not b or not k:
        return max(0.,side*(d1-k*d0)),d0,d1
    z=(la+log(d1/d0)+log(df0/df1)-log(k))/b
    rho=2*h/(sigma*sigma*expm1(h*t))
    psi=(a+h)/(sigma*sigma)
    df=4*a*theta/(sigma*sigma)
    scale=2*rho*rho*r0*exp(h*t)
    if side==1:
        p=d1*ncx2.cdf(2*z*(rho+psi+b),df,scale/(rho+psi+b))-k*d0*ncx2.cdf(2*z*(rho+psi),df,scale/(rho+psi))
    else:
        p=k*d0*ncx2.sf(2*z*(rho+psi),df,scale/(rho+psi))-d1*ncx2.sf(2*z*(rho+psi+b),df,scale/(rho+psi+b))
    return max(0.,p),d0,d1


def main(exe,write):
    today=ql.Date(15,1,2026)
    dc=ql.Actual365Fixed()
    curve=ql.YieldTermStructureHandle(ql.FlatForward(today,-.005,dc))
    cases,refs=[],[]
    for params in [(.025,.05,.22,.08),(.07,.09,.60,.22),(.015,.04,.10,.24)]:
        r0,theta,a,sig=params
        ql_ok=sig*sig<2*a*theta
        model=ql.CoxIngersollRoss(*params) if ql_ok else None
        ext=ql.ExtendedCoxIngersollRoss(curve,theta,a,sig,r0) if ql_ok else None
        for t,u in [(0.,2.),(.25,2.),(2.,2.),(2.,6.),(6.,14.)]:
            for shifted in [0,1]:
                ds=(curve.discount(t),curve.discount(u)) if shifted else None
                _,d0,d1=scipy_ref(params,1,t,u,0.,ds)
                for m in [.88,1.,1.16]:
                    k=m*d1/d0
                    for side in [1,-1]:
                        p,e,s=scipy_ref(params,side,t,u,k,ds)
                        q=None
                        # QuantLib's formula has a zero denominating B at equal maturity; test that limit independently.
                        if ql_ok and t!=u:
                            q=(ext if shifted else model).discountBondOption(side,k,t,u)
                        refs.append((p,e,s,q))
                        rows=[(*params,side,t,u,k,shifted)]
                        if shifted:
                            rows.append(ds)
                        cases.append("\n".join(" ".join(map(str,r)) for r in rows))
    payload=str(len(cases))+"\n"+"\n".join(cases)+"\n"
    r=subprocess.run([exe],input=payload,text=True,capture_output=True,check=True)
    got=list(csv.DictReader(io.StringIO(r.stdout)))
    assert len(got)==len(refs)
    err=[0.,0.,0.]
    for row,(p,e,s,q) in zip(got,refs):
        assert int(row["status"])==0,row
        value=float(row["price"])
        err[0]=max(err[0],abs(value-p))
        if q is not None:
            err[1]=max(err[1],abs(value-q))
        err[2]=max(err[2],abs(float(row["df_expiry"])-e),abs(float(row["df_maturity"])-s))
    print(len(got),"SciPy checks,",sum(x[3] is not None for x in refs),"QuantLib checks; errors",err)
    assert err[0]<1e-9 and err[1]<1e-7 and err[2]<1e-12
    if write:
        write.write_text("4\n"+"\n".join(cases[i] for i in (13,16,22,157))+"\n")


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    a=p.parse_args()
    main(a.exe,a.write)
