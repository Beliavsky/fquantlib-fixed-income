# Midpoint credit-default swaps

**Targeted QuantLib 1.44 port.** See [MidPointCdsEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/credit/midpointcdsengine.cpp)
and the applicable notice in `licenses/quantlib-midpoint-cds.txt`. This is the
midpoint approximation, not an implementation of the ISDA CDS Standard Model.

`qf_midpoint_cds:price_midpoint_cds` takes explicit dates: accrual boundaries
(one more than there are coupon payments), payment dates, protection start,
and an evaluation date that identifies the elapsed part of the current protection
period. Pass calendar-adjusted payment dates and any rebate and upfront terms
explicitly. The engine does not generate standard CDS rolls or infer trade,
step-in or cash-settlement dates. Discount and survival curves share a reference
date and the returned PV uses that date. Missing curve coverage is rejected;
neither curve extrapolates. Actual/360 (default) and Actual/365F premiums are
supported, with an optional extra day in the last coupon's day count.

The buyer receives `notional * (1-recovery)` on default and pays the running
coupon while the contract survives. The seller has the opposite signs.
Default probability uses the difference between survival at the effective period
start and accrual end; a surviving coupon uses survival at **its payment
date**. By default the function excludes reference-date flows. With
`pays_at_default=.true.` protection is discounted to the default midpoint;
if `settles_accrual=.true.`, the premium accrued to that midpoint is paid
as well. With `pays_at_default=.false.`, both are discounted to the coupon
payment date; QuantLib's convention in that branch uses the full period
premium on default when accrual is enabled.

Optional `cds_cash_settlement` specifies an upfront fraction of notional
(positive when paid by the buyer) and an accrual rebate in units of premium
year fraction (received by the buyer). Contractual upfront and rebate
settlements are not survival weighted. All PV components and running
basis-point sensitivities are signed from the requested side. The net
running BPS includes the premium rebate's response; it does not bump
any curve. Fair spread is the running premium with no upfront, and fair
upfront is the fraction making the existing coupon/rebate package par.
Fair quantities are NaN when their respective annuity or settlement is
unavailable. The native annuity calculation also defines a fair spread
and premium BPS when the current contractual spread is zero (QuantLib's
midpoint result leaves these unset at a zero coupon).

There is no CDS calibration in this release. Supply a credit curve via
`make_bond_survival_curve` from `qf_risky_bond`. These are model values
rather than executable quotes.

## Reproduce

From `qf-fixedincome`:

```sh
fpm test test_midpoint_cds --profile release
fpm run midpoint_cds_demo --profile release
```

The test runs 320 direct QuantLib 1.44 comparisons (including seasoning, both
protection sides, negative rates, varying hazard, payment timing, upfront and
rebate). The checked-in fixture requires no Python. To regenerate it using
QuantLib-Python 1.44, run `python tools/make_midpoint_cds_fixture.py`.
The test also checks independent zero-rate formulas and a same-day settlement case.
