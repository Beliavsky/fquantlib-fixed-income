"""Prepare the two official June 2022 USD test workbooks for the Fortran replay.

Run with the directory containing the original downloaded ZIPs (see documentation).
Requires openpyxl only for this optional validation tool.
"""
import argparse
from bisect import bisect_right
from calendar import monthrange
from datetime import date, datetime, timedelta
from hashlib import sha256
from io import BytesIO
from math import exp
from pathlib import Path
from zipfile import ZipFile

from openpyxl import load_workbook


DAY = timedelta(days=1)
# The only NYM date falling in the range of these historical schedules.
NYM = frozenset({date(2022, 6, 20)})
GRIDS = {
    "20220621": "4ecf867697c1a6b4e0966743727820bf8b81f9db60e0e4fe55c1c804f4b981da",
    "20220622": "f77a239118a6aa92989c31379e023696555975cc138a328608664c4476982deb",
}


def business_day(d, holidays):
    return d.weekday() < 5 and d not in holidays


def following(d, holidays):
    while not business_day(d, holidays):
        d += DAY
    return d


def modified_following(d, holidays):
    shifted = following(d, holidays)
    if shifted.month == d.month:
        return shifted
    while not business_day(d, holidays):
        d -= DAY
    return d


def add_months(d, months):
    year, month0 = divmod(d.year * 12 + d.month - 1 + months, 12)
    month = month0 + 1
    return date(year, month, min(d.day, monthrange(year, month)[1]))


def bootstrap_ois(trade, rates, holidays):
    spot = following(following(trade + DAY, holidays) + DAY, holidays)
    pillars, logs = [spot], [0.0]
    schedules = []

    def df(d, end, end_log):
        i = bisect_right(pillars, d) - 1
        if d == pillars[i]:
            return exp(logs[i])
        next_day, next_log = (pillars[i + 1], logs[i + 1]) if i + 1 < len(pillars) else (end, end_log)
        return exp(logs[i] + (next_log - logs[i]) * (d - pillars[i]).days / (next_day - pillars[i]).days)

    def pv(dates, rate, end_log):
        return rate * sum((b - a).days / 360 * df(b, dates[-1], end_log)
                          for a, b in zip(dates, dates[1:])) + exp(end_log)

    for tenor, rate in rates:
        months = int(tenor[:-1]) * (12 if tenor[-1] == "Y" else 1)
        dates = [spot] + [modified_following(add_months(spot, m), holidays)
                          for m in (*range(12, months, 12), months)]
        if dates[-1] <= pillars[-1]:
            raise ValueError("Curve pillars must increase")
        lo, hi = -5.0, 1.0
        if not pv(dates, rate, lo) < 1 < pv(dates, rate, hi):
            raise ValueError("OIS root is not bracketed")
        for _ in range(62):
            mid = (lo + hi) / 2
            if pv(dates, rate, mid) > 1:
                hi = mid
            else:
                lo = mid
        schedules.append(dates)
        pillars.append(dates[-1])
        logs.append(mid)
    max_error = max(abs(pv(dates, rate, logs[i + 1]) - 1)
                    for i, (dates, (_, rate)) in enumerate(zip(schedules, rates)))
    if max_error > 5e-14:
        raise ValueError(f"OIS repricing failed: maximum unit PV residual {max_error}")
    trade_log = logs[1] * (trade - spot).days / (pillars[1] - spot).days
    return [trade] + pillars[1:], [1.0] + [exp(z - trade_log) for z in logs[1:]], max_error


def load_grid(directory, key):
    stem = f"USD_SOFR_{key}"
    archive = (directory / f"{stem}.zip").read_bytes()
    if sha256(archive).hexdigest() != GRIDS[key]:
        raise ValueError(f"Unexpected SHA-256: {stem}.zip")
    with ZipFile(BytesIO(archive)) as z:
        with BytesIO(z.read(f"{stem}.xlsx")) as data:
            wb = load_workbook(data, data_only=True, read_only=True)
            try:
                rows = [tuple(value.date() if isinstance(value, datetime) else value for value in row)
                        for row in wb["Test Grid"].values if isinstance(row[0], datetime)]
                rates = [(row[1], row[2]) for row in wb["RFR Curve"].values if row[0] == "S"]
            finally:
                wb.close()
    if len(rows) != 7164 or len(rates) != 19 or {row[0] for row in rows} != {datetime.strptime(key, "%Y%m%d").date()}:
        raise ValueError("Unexpected workbook grid dimensions or date")
    return rows, rates


def cds_schedule(step, maturity, holidays):
    quarters = [maturity]
    while following(add_months(quarters[-1], -3), holidays) > step:
        quarters.append(add_months(quarters[-1], -3))
    quarters.append(add_months(quarters[-1], -3))
    quarters.reverse()
    adjusted = [following(d, holidays) for d in quarters]
    return adjusted[:-1] + [maturity], adjusted[1:]


def write_grid(directory, output, key, holidays):
    rows, rates = load_grid(directory, key)
    knots, dfs, err = bootstrap_ois(rows[0][0], rates, holidays)
    with output.open("w", encoding="ascii") as f:
        print(len(knots), len(rows), file=f)
        for d, df in zip(knots, dfs):
            print(d, df, file=f)
        for trade, maturity, currency, coupon, spread, recovery, up, cash, price, accrued_days, accrued, settle, step in rows:
            if currency.strip() != "USD" or step != trade + DAY or following(settle, holidays) != settle:
                raise ValueError("Workbook date or currency is outside replay scope")
            if not settle == following(following(following(trade + DAY, holidays) + DAY, holidays) + DAY, holidays):
                raise ValueError("Workbook settlement date does not match T+3 business days")
            accrual, payment = cds_schedule(step, maturity, holidays)
            days = (step - accrual[0]).days
            print(len(payment), step, settle, coupon / 10000, spread / 10000, recovery,
                  up, cash, price, accrued_days, accrued, days, file=f)
            print(*accrual, file=f)
            print(*payment, file=f)
    print(f"{output}: {len(rows)} rows, {len(rates)} OIS pillars, max par PV residual {err:.3g}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path, help="directory containing the two official ZIP files")
    parser.add_argument("--output", type=Path, default=Path("."))
    parser.add_argument("--weekdays-only", action="store_true", help="negative control: omit NYM holiday")
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)
    for key in GRIDS:
        write_grid(args.directory, args.output / f"isda_sofr_{key}.txt", key,
                   frozenset() if args.weekdays_only else NYM)


if __name__ == "__main__":
    main()
