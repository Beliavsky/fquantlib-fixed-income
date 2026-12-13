# ISDA mixed CDS quote bootstrap

This is a targeted adaptation of the [QuantLib 1.44 CDS helper workflow](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/credit/defaultprobabilityhelpers.cpp)
using the existing Fortran ISDA engine and constant-hazard-per-interval solver.
It is separate from the [midpoint bootstrap](CDS_CURVE.md) and from
[flat-hazard quote conversion](CDS_CONVERSION.md).

From `qf_cds_curve`, call `bootstrap_isda_cds_curve(quotes, discount, recovery)`.
Use `cds_curve_quote` records in rising pillar-date order. Supply explicit
contractual protection start, accrual boundaries and adjusted payment dates,
plus same-reference-date ACT/365F discount factors. The bootstrap does not
generate market schedules, holiday calendars, or index roll dates.

- **Running**: `kind=cds_quote_running` fits a par running spread on the
  piecewise curve, in decimal units (100 bp = 0.01).
- **Upfront**: `kind=cds_quote_upfront` fits clean upfront as a fraction of
  notional with the specified `running_coupon` and `cash%upfront_day`.
  Positive means buyer pays. Negative upfront is allowed. An accrued rebate is
  optional via `cash%rebate_day` and `cash%rebate_years`. An upfront on the curve
  reference date is included without including a coupon on the protection
  cutoff date. When checking an existing curve, use `implied_isda_cds_quote`
  with the desired quote kind.

Par spread is not a flat-hazard **conventional spread**. If a quote is
conventional, use the separate converter with the applicable contractual
conventions to obtain clean upfront before supplying it as an upfront input.

A standard ISDA helper defaults to a pillar at adjusted final payment plus one
calendar day. This changes the hazard break, **not** the contractual protection
maturity. For explicit schedules where contractual maturity lies later still,
the node is not placed before that maturity. An explicit pillar is allowed
if it covers the integration horizon; it is a modeling override, not the
default QuantLib convention. Survival is log-linear in ACT/365F time.

This path assumes accrued premium is paid on default and protection is paid at
default. The ISDA engine uses its QuantLib compatibility settings (Taylor,
half-day bias, piecewise forward rates). Use the chosen coupon day count and
set `last_day_inclusive=.true.` where the contract includes the last day
(inclusive ACT/360). A valid zero hazard is allowed. An unattainable quote
returns its index and the attainable bracket endpoints rather than publishing
a partially fitted curve. The existing total log-survival-loss bound of 39 is
a numerical limit. The returned curve is available only through its last
pillar; extrapolation requires an explicit choice outside this bootstrap.

## Verification

```sh
fpm test test_isda_cds_curve --profile release
fpm run isda_cds_curve_demo --profile release
```

The checked-in reference fixture is regenerated with
`python tools/make_isda_cds_curve_fixture.py` using QuantLib-Python 1.44. It
compares 96 curves and 384 pillars, including 48 rolled final payments. It
checks survival and par/upfront pricing on 288 held-out contracts, not only
quotes used in calibration.

In an independent synthetic stress, the day-90 maturity pays on day 92 and
produces a day-93 pillar. The correct held-out day-120 par spread is 287.500604
bp. Using day 92 as the pillar still fits both calibration quotes, but gives
293.954566 bp, overstating the holdout by 6.454 bp. The regression checks both
results and the infeasible-quote boundary. This is separate from the official
ISDA grid replay, which tests flat-hazard conversion, not piecewise fitting.

See `licenses/quantlib-cds-curve.txt` and `licenses/quantlib-isda-cds.txt`.
