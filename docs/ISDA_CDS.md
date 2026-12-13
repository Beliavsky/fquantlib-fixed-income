# ISDA CDS pricing on explicit dates and curves

**Targeted QuantLib 1.44 port.** The benchmark is
[QuantLib's IsdaCdsEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/credit/isdacdsengine.cpp),
not the separate ISDA C reference or the USD SOFR quote-converter grid.
See the upstream attribution in `licenses/quantlib-isda-cds.txt`.

`qf_isda_cds:price_isda_cds` takes an explicit protection start,
accrual boundaries (one more than payment dates), aligned log-linear
discount and survival curves, and the notional, coupon rate, recovery,
and side. Both curves use the same valuation date and ACT/365F.
There is no extrapolation, automatic roll/calendar adjustment, or quote
conversion in this module. Use the final accrual boundary as contractual
protection maturity, before any payment-date adjustment. Accrual-on-default
and payment-at-default are required by this model.

The valuation includes scheduled premiums (survival on payment date
minus one day), default-accrued premiums, protection, contractual
upfront, and premium rebate. Premium results are signed cash flows.
For scheduled coupons use `day_basis=360` (default) or `365`.
`last_day_inclusive=.true.` adds a day only to the final scheduled
ACT/360 coupon. As in the pinned engine, default accrual uses ACT/360
even when scheduled coupons use ACT/365F. The half-day accrual bias is
on by default. Curve integration uses both sets of curve dates. By
default the premium accrual integral also splits at those dates; use
`piecewise_accrual=.false.` for QuantLib's flat-in-coupon alternative.

Effective protection start is the later of supplied protection start
and valuation plus one day. Scheduled premium payments on that day are
excluded unless `include_cutoff_flows=.true.`. The same switch controls
upfront and rebate flows that fall on the **valuation date**. The
optional `cds_cash_settlement` specifies a buyer-paid upfront fraction
and a buyer-received accrued-premium rebate expressed as a year fraction.
The result includes fair running and fair upfront quotes; fair upfront
requires a live upfront date. In contrast to the zero-coupon QuantLib
case, the direct annuity allows fair running and premium BPS to be
computed even when the contractual coupon is zero.

## Numerical modes

The default follows QuantLib's **Taylor / HalfDayBias / Piecewise**
configuration, including its signed Taylor branch and its protection
knot cutoff. `exact_integration=.true.` is an optional native numerical
refinement, not a separate upstream engine or certification against ISDA
C. It evaluates the exponential moments with a stable small-exponent
limit and includes any knot between the protection integral's initial
point and the effective protection start. Use it with piecewise accrual.
It does not change coupon dates, accrual weights or the supplied curves.

With synthetic −5% discount forward and 0.25% hazard for ten years, the
protection PV per $10 million is $191,999.08 in compatibility mode and
$192,004.48 with exact integration. A deliberately abrupt hazard knot
on the effective start gives $15,456.94 and $15,486.59 respectively.
Those are stress cases, not market quotes. The zero forward-plus-hazard
limit is finite in both modes.

## Reproduce

Run from `qf-fixedincome`:

```sh
fpm test test_isda_cds --profile release
fpm run isda_cds_demo --profile release
```

The checked-in fixture includes 192 direct QuantLib 1.44 cases covering
separate discount and credit knots, payer and receiver sides, scheduled
ACT/360 and ACT/365F, cash flags, negative rates, and both accrual
integration conventions. Regenerate it with
`python tools/make_isda_cds_fixture.py` using QuantLib-Python 1.44.
The Fortran tests also verify independent analytic and integration cases.
