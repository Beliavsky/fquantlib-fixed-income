# Piecewise-flat hazard bootstrap from CDS quotes

**Targeted QuantLib 1.44 midpoint adaptation.**
[SpreadCdsHelper and UpfrontCdsHelper](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/credit/defaultprobabilityhelpers.cpp)
and QuantLib's `PiecewiseFlatHazardRate` are the comparison targets. The
Fortran implementation reuses [midpoint CDS pricing](MIDPOINT_CDS.md).
For ISDA use the [separate ISDA CDS curve builder](ISDA_CDS_CURVE.md). The midpoint path does not generate roll dates,
adjust an exchange calendar or infer contractual dates from nominal tenors.

In `qf_cds_curve`, `bootstrap_cds_curve(quotes,discount,recovery)`
takes chronological `cds_curve_quote` records. Each provides the
protection start, explicit accrual boundaries and adjusted payment dates,
and the same premium conventions as the midpoint pricer. Discount curve
reference is the valuation date. Use annual fractions, not basis points,
for all quotes and coupon rates:

- `cds_quote_running`: price is the fair running spread with no upfront.
  Set any contractual accrual rebate in `cash` as a premium year fraction.
- `cds_quote_upfront`: price is the signed fair upfront fraction of notional
  (positive means buyer pays). Supply the fixed `running_coupon`, contractual
  upfront settlement date, and any rebate terms. A same-day upfront is
  included, matching QuantLib's upfront helper. Use clean upfront, not the
  combined upfront and accrued cash settlement. The market quote goes in
  `quote`, not `cash%upfront_fraction`.

A survival pillar defaults to the latest accrual or payment date. Specify
`pillar` to match a particular helper, but it must cover both sets of dates
and add new independent coverage. A preceding payment adjustment can put
the QuantLib midpoint helper's reported pillar before accrual end; give
Fortran a covering pillar rather than requesting silent extrapolation.
The curve fits one nonnegative constant hazard per interval (ACT/365F).
Recovery is a separate fixed assumption, not inferred from the same quotes.

The bootstrap returns the calibrated `bond_survival_curve`, pillar dates,
hazards, survival probabilities, model quotes, and decimal quote residuals.
The same curve can reprice risky bonds and held-out CDSs without conversion;
use `implied_cds_quote` for CDS quotes. An expired or degenerate quote cannot
identify an interval. A target outside the bracket is reported with the
first failing quote index and model quotes at the zero-hazard and numerical
upper endpoints; the bootstrap never silently clips or exposes a partial
calibration as a completed curve. The numerical bracket enforces total log
survival loss up to 39, not a market-imposed maximum. Discount curve coverage
is checked using the same convention as the midpoint pricer.

## Reproduce

Run from the optional `qf-fixedincome` package:

```sh
fpm test test_cds_curve --profile release
fpm run cds_curve_demo --profile release
```

The checked-in fixture contains 96 curves and 384 reference pillars from
QuantLib 1.44, covering all-running, all-upfront and mixed panels,
negative discount rates, two calendar/schedule rules (including CDS2015),
and zero- and three-day upfront settlement. Regenerate it with
`python tools/make_cds_curve_fixture.py` and QuantLib-Python 1.44.
No Python or QuantLib is needed to run the Fortran tests.
The independent synthetic example fits 1% and 4% hazards and prices a
held-out day-540 CDS at 117.235103 bp and a 4% bond at 97.796021 per 100.
With the first quote held fixed, a day-720 upfront below about −1.328084%
at a 100 bp coupon fails the bootstrap's lower endpoint.
