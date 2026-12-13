"""Verify matched conventions with QuantLib and a high precision independent oracle."""
import argparse
import csv
import io
import subprocess
from datetime import date, timedelta

import mpmath as mp
import QuantLib as ql


def qdate(day):
    return ql.Date(day.day, day.month, day.year)


def main(exe):
    mp.mp.dps = 45
    jobs, refs = [], []
    for dated, maturity, rate, eom in [
        ("2024-02-29", "2034-02-28", .04, True),
        ("2020-05-15", "2050-05-15", .0125, False),
        ("2024-11-15", "2026-11-15", .0625, False),
        ("2024-01-31", "2030-01-31", 0., True),
    ]:
        start, end = map(date.fromisoformat, (dated, maturity))
        schedule = ql.Schedule(qdate(start), qdate(end), ql.Period(ql.Semiannual), ql.NullCalendar(),
                               ql.Unadjusted, ql.Unadjusted, ql.DateGeneration.Backward, eom)
        dc = ql.ActualActual(ql.ActualActual.ISMA, schedule)
        bond = ql.FixedRateBond(0, 100, schedule, [rate], dc, ql.Unadjusted)
        periods = [date(d.year(), int(d.month()), d.dayOfMonth()) for d in schedule]
        settlements = [start, periods[2]-timedelta(days=1), periods[2], periods[2]+timedelta(days=1),
                       end-timedelta(days=1)]
        for settle in settlements:
            sd = qdate(settle)
            i = max(j for j, d in enumerate(periods) if d <= settle)
            n = len(periods)-1-i
            length = (periods[i+1]-periods[i]).days
            rem = mp.mpf((periods[i+1]-settle).days)/length
            accrued = float(50*mp.mpf(str(rate))*(1-rem))
            for y in [-0.015, 0., .045, .092]:
                yq = ql.InterestRate(y, dc, ql.Compounded, ql.Semiannual)
                clean = ql.BondFunctions.cleanPrice(bond,yq,sd)
                qa = ql.BondFunctions.accruedAmount(bond,sd)
                dur = ql.BondFunctions.duration(bond,yq,ql.Duration.Modified,sd)
                cvx = ql.BondFunctions.convexity(bond,yq,sd)
                qdp = clean+qa
                jobs.append(f"{start} {end} {settle} {rate} 1 yield {y}")
                refs.append((clean,qdp,qa,y,dur,cvx,dur*qdp*.0001,"ql"))
                jobs.append(f"{start} {end} {settle} {rate} 1 clean {clean:.17g}")
                refs.append((clean,qdp,qa,y,dur,cvx,dur*qdp*.0001,"ql"))

                def dirty(x):
                    return (sum(50*mp.mpf(str(rate))/(1+x/2)**j for j in range(n)) +
                            100/(1+x/2)**(n-1))/(1+rem*x/2)

                yy = mp.mpf(str(y))
                p = dirty(yy)
                d1 = mp.diff(dirty,yy)
                d2 = mp.diff(dirty,yy,2)
                vals = (float(p)-accrued,float(p),accrued,y,float(-d1/p),float(d2/p),float(-d1/10000),"mp")
                jobs.append(f"{start} {end} {settle} {rate} 2 yield {y}")
                refs.append(vals)
                jobs.append(f"{start} {end} {settle} {rate} 2 clean {vals[0]:.17g}")
                refs.append(vals)

    for start, end, settle, rate, y, want in [
        ("1985-11-15","1995-11-15","1985-11-29",.095,.0954,99.730918),
        ("1990-05-15","2020-05-15","1990-05-15",.0875,.0884,99.057893),
    ]:
        jobs.append(f"{start} {end} {settle} {rate} 2 yield {y}")
        refs.append((want,None,None,None,None,None,None,"treasury"))
    text = str(len(jobs))+"\n"+"\n".join(jobs)+"\n"
    res = subprocess.run([exe], input=text, text=True, check=True, capture_output=True)
    rows = list(csv.DictReader(io.StringIO(res.stdout)))
    assert len(rows) == len(refs)
    keys = ["clean","dirty","accrued","yield","modified_duration","convexity","dv01"]
    worst = {name:[0.]*7 for name in ["ql","mp","treasury"]}
    for row, ref, job in zip(rows,refs,jobs):
        assert int(row["status"]) == 0, (job, row)
        for j,(key,target) in enumerate(zip(keys,ref)):
            if target is None:
                continue
            diff = abs(float(row[key])-target)
            worst[ref[-1]][j] = max(worst[ref[-1]][j],diff)
            tol = 5e-7 if ref[-1] == "treasury" else 3e-8
            assert diff < tol, (job,key,float(row[key]),target,diff)
    for name in worst:
        print(name, sum(r[-1] == name for r in refs),
              "max abs [clean,dirty,accrued,yield,duration,convexity,dv01]", worst[name])


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--exe", required=True)
    main(ap.parse_args().exe)
