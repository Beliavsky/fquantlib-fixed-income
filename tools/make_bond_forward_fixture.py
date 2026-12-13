"""Regenerate aligned-origin, normalized-face QL 1.44 reference values."""
import itertools
from pathlib import Path

import QuantLib as ql

assert ql.__version__ == "1.44"
ql.Settings.instance().includeReferenceDateEvents = False
dc = ql.Actual365Fixed()
cal = ql.NullCalendar()
issue, maturity = ql.Date(14, 10, 2026), ql.Date(14, 10, 2029)
schedule = ql.Schedule(issue, maturity, ql.Period(ql.Semiannual), cal, ql.Unadjusted,
                       ql.Unadjusted, ql.DateGeneration.Backward, False)
refs = []
for asof, delivery, rate, income_rate, coupon, sign in itertools.product(
    (ql.Date(4, 1, 2027), ql.Date(14, 4, 2027)),
    (ql.Date(14, 4, 2027), ql.Date(14, 5, 2027), ql.Date(14, 10, 2027), ql.Date(16, 8, 2028)),
    (-0.012, 0.035), (-0.004, 0.061), (0.0, 0.05, 0.08), (-1, 1)
):
    if delivery <= asof:
        continue
    ql.Settings.instance().evaluationDate = asof
    fund = ql.YieldTermStructureHandle(ql.FlatForward(asof, rate, dc))
    inc = ql.YieldTermStructureHandle(ql.FlatForward(asof, income_rate, dc))
    bond = ql.FixedRateBond(0, 100, schedule, [coupon], ql.ActualActual(ql.ActualActual.ISMA, schedule),
                            ql.Unadjusted, 100, issue)
    bond.setPricingEngine(ql.DiscountingBondEngine(fund))
    strike = 101.25
    fwd = ql.BondForward(asof, delivery, ql.Position.Long if sign == 1 else ql.Position.Short, strike,
                         0, dc, cal, ql.Unadjusted, bond, fund, inc)
    refs.append((asof.ISO(), delivery.ISO(), coupon, sign, bond.dirtyPrice(), strike,
                 fund.discount(delivery), inc.discount(maturity),
                 fwd.forwardPrice(), fwd.cleanForwardPrice(), fwd.spotIncome(inc), fwd.NPV()))
out = Path(__file__).resolve().parents[1] / "fixtures/bond_forward.txt"
with out.open("w") as file:
    print(len(refs), file=file)
    for row in refs:
        print(*[format(x, ".17g") if isinstance(x, float) else x for x in row], file=file)
