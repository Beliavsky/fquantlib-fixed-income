"""Recover synthetic bill and bond discount curves with native Fortran and QuantLib."""
import argparse
from datetime import date, timedelta
from math import exp, log
from pathlib import Path
import subprocess

import QuantLib as ql

S = date(2026,4,23)


def qdate(d):
    return ql.Date(d.day,d.month,d.year)


def panel(exe, zero_rates, write=None):
    dc = ql.Actual365Fixed()
    cal = ql.NullCalendar()
    settle = qdate(S)
    ql.Settings.instance().evaluationDate = settle
    bills = [S+timedelta(days=d) for d in (31,91,183,365)]
    maturities = [date(y,2,15) for y in (2028,2029,2031,2036,2046,2056)]
    dates = [S,*bills,*maturities]
    dfs = [1.0,*[exp(-r*(d-S).days/365) for d,r in zip(dates[1:],zero_rates)]]
    source = ql.DiscountCurve([qdate(d) for d in dates],dfs,dc,cal)
    row_helpers = []
    for i,m in enumerate(bills):
        p = 100*source.discount(qdate(m))
        if i in (1,3):
            row = f"discount {m} {(1-p/100)*360/(m-S).days:.17g}"
        else:
            row = f"bill {m} {p:.17g}"
        instrument = ql.ZeroCouponBond(0,cal,100,qdate(m),ql.Unadjusted,100,settle)
        h = ql.BondHelper(ql.QuoteHandle(ql.SimpleQuote(p)),instrument)
        row_helpers.append((row,h))
    for m,c in zip(maturities,[.03,.0525,.025,.04,.04125,.02]):
        issue = date(2025,2,15)
        schedule = ql.Schedule(qdate(issue),qdate(m),ql.Period(ql.Semiannual),cal,ql.Unadjusted,
                               ql.Unadjusted,ql.DateGeneration.Backward,False)
        bond_dc = ql.ActualActual(ql.ActualActual.ISMA,schedule)
        instrument = ql.FixedRateBond(0,100,schedule,[c],bond_dc,ql.Unadjusted)
        p = ql.BondFunctions.cleanPrice(instrument,source,settle)
        row = f"bond {issue} {m} {c:.17g} {p:.17g}"
        h = ql.FixedRateBondHelper(ql.QuoteHandle(ql.SimpleQuote(p)),0,100,schedule,[c],bond_dc,ql.Unadjusted)
        row_helpers.append((row,h))
    # Test that user quote order need not match maturity order.
    inputs = row_helpers[1::2]+row_helpers[::2][::-1]
    curve = ql.PiecewiseLogLinearDiscount(settle,[h for _,h in inputs],dc)
    queries = sorted(set(dates[1:]+[a+(b-a)//2 for a,b in zip(dates[:-1],dates[1:])]))
    data = "\n".join([f"{S} {len(inputs)} {len(queries)}",
                      *[row for row,_ in inputs], *map(str,queries)])+"\n"
    if write:
        write.write_text(data)
    result = subprocess.run([exe],input=data,text=True,check=True,capture_output=True)
    rows = [line.split(",") for line in result.stdout.splitlines()]
    assert rows[0][1:3] == ["0","0"],rows[0]
    assert int(rows[0][3]) == sum(b>a+1e-13 for a,b in zip(dfs[:-1],dfs[1:]))
    rows_quote = [row for row in rows if row[0]=="quote"]
    assert len(rows_quote) == len(inputs)
    qerr = max(abs(float(row[-1])) for row in rows_quote)
    assert qerr < 1e-9
    query_rows = [row for row in rows if row[0]=="query"]
    assert len(query_rows) == len(queries)
    native_vs_ql, native_vs_truth, zero_error = 0.,0.,0.
    for d,row in zip(queries,query_rows):
        q = qdate(d)
        df = float(row[2])
        expected = source.discount(q)
        native_vs_truth = max(native_vs_truth,abs(df-expected))
        native_vs_ql = max(native_vs_ql,abs(df-curve.discount(q)))
        zero_error = max(zero_error,abs(float(row[3])+log(expected)*365/(d-S).days))
    assert native_vs_truth < 2e-12 and native_vs_ql < 2e-11 and zero_error < 2e-12
    print(len(inputs),len(queries),qerr,native_vs_truth,native_vs_ql,zero_error)
    return qerr,native_vs_truth,native_vs_ql,zero_error


def main(exe,write):
    panels = [
        [.035,.034,.033,.032,.031,.032,.034,.038,.04,.041],
        [-.008,-.008,-.006,-.004,-.001,.001,.004,.008,.01,.011],
        [.041,.039,.035,.034,.040,.039,.041,.037,.042,.04],
    ]
    errors = [panel(exe,r,write if j==0 else None) for j,r in enumerate(panels)]
    print("30 quote repricings and 60 DF/zero observations")
    print("Worst errors: quote price, synthetic DF, QuantLib DF, synthetic zero",
          [max(column) for column in zip(*errors)])


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    a=p.parse_args()
    main(a.exe,a.write)
