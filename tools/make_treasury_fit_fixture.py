"""Generate dated clean-price calibration and holdout references with QuantLib 1.44."""
from datetime import date
from itertools import product
from math import cos, exp, expm1, sin
from pathlib import Path

import QuantLib as q

assert q.__version__ == "1.44"
ref = q.Date(10, 2, 2026)
q.Settings.instance().evaluationDate = ref
dc = q.Actual365Fixed()
coupon_dc = q.ActualActual(q.ActualActual.Bond)
cal = q.NullCalendar()
guess = [(0.043, -0.028, 0.017, 1.9),
         (0.040, -0.032, 0.028, -0.021, 1.20, 5.30)]
truth = [(0.044, -0.032, 0.026, 1.65),
         (0.041, -0.035, 0.033, -0.026, 1.15, 5.8)]
fitters = [q.NelsonSiegelFitting, q.SvenssonFitting]


def ordinal(day):
    return date.fromisoformat(day.ISO()).toordinal()


def to_ql(params):
    nb = len(params) // 2 + 1
    return q.Array([*params[:nb], *[1 / t for t in params[nb:]]])


def make_bond(months, coupon, lag):
    issue = q.Date(15, 9, 2025)
    sched = q.Schedule(issue, issue + q.Period(months, q.Months), q.Period(q.Semiannual), cal,
                       q.Unadjusted, q.Unadjusted, q.DateGeneration.Backward, False)
    return q.FixedRateBond(lag, 100, sched, [coupon], coupon_dc, q.Unadjusted), sched


def analytic_discount(t, params):
    def load(tau):
        x = t / tau
        e = exp(-x)
        a = -expm1(-x) / x if x != 0.0 else 1.0
        return a, a - e
    nb = len(params) // 2 + 1
    a, b = load(params[nb])
    z = params[0] + params[1] * a + params[2] * b
    if nb == 4:
        z += params[3] * load(params[5])[1]
    return exp(-t * z)


def build(family, noisy, shifted):
    p = list(truth[family])
    initial = list(guess[family])
    if shifted:
        p[0] -= .036
        initial[0] -= .036
    fit_class = fitters[family]
    exact = q.FittedBondDiscountCurve(ref, fit_class(), to_ql(p), q.Date(15, 9, 2060), dc)
    specs = []
    helpers = []
    weights = []
    train = [12, 18, 24, 36, 48, 60, 72, 84, 96, 120, 144, 180, 216, 240, 300, 360]
    test = [30, 66, 108, 156, 276, 348]
    for i, m in enumerate(train + test):
        coupon = .013 + .0037 * (i % 11)
        lag = 2 + i % 3
        bond, sched = make_bond(m, coupon, lag)
        settle = bond.settlementDate()
        dates = [c.date() for c in bond.cashflows() if c.date() > settle]
        flows = [c.amount() for c in bond.cashflows() if c.date() > settle]
        # QuantLib exposes coupon and redemption as separate payments on the final date.
        assert dates[-1] == dates[-2]
        flows[-2:] = [sum(flows[-2:])]
        dates.pop()
        accrued = bond.accruedAmount(settle)
        observed = q.BondFunctions.cleanPrice(bond, exact, settle)
        df0 = analytic_discount(dc.yearFraction(ref, settle), p)
        direct = sum(c * analytic_discount(dc.yearFraction(ref, d), p) / df0
                     for c, d in zip(flows, dates)) - accrued
        assert abs(direct - observed) < 1e-11, (m, settle, accrued, observed, direct)
        w = .6 + (i % 5) / 5
        if i < len(train):
            observed += int(noisy) * (.012 * sin(i * 1.73) + .004 * cos(i * .81))
            h = q.FixedRateBondHelper(q.QuoteHandle(q.SimpleQuote(observed)), lag, 100, sched, [coupon], coupon_dc,
                                     q.Unadjusted)
            helpers.append(h)
            weights.append(w)
        specs.append((bond, settle, dates, flows, accrued, observed, w))
    method = fit_class(q.Array(weights), q.Simplex(.002))
    fitted = q.FittedBondDiscountCurve(ref, helpers, dc, method, 1e-12, 20000, to_ql(p), .002)
    actual = []
    for bond, settle, dates, flows, accrued, observed, w in specs:
        pred = q.BondFunctions.cleanPrice(bond, fitted, settle)
        df = fitted.discount(dates[-1])
        actual.append(([ordinal(settle), len(dates), accrued, observed, w, pred, df],
                       list(map(ordinal, dates)), flows))
    return [family + 1, int(noisy), ordinal(ref), len(train), len(test)], p, initial, actual


panels = [build(*args) for args in product(range(2), (False, True), (False, True))]
out = Path(__file__).resolve().parents[1] / "fixtures" / "treasury_fit.txt"
with out.open("w") as f:
    print(len(panels), file=f)
    for header, params, initial, data in panels:
        print(*header, file=f)
        print(*params, file=f)
        print(*initial, file=f)
        for a, b, c in data:
            print(*a, file=f)
            print(*b, file=f)
            print(*c, file=f)
print(len(panels), "QuantLib panels")
