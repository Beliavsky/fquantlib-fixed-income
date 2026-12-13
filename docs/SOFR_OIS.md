# Compounded overnight coupons and SOFR OIS

Targeted Fortran port of QuantLib 1.44's compounded overnight coupon,
OvernightIndexedSwap, and the OISRateHelper log-linear discount bootstrap.
The native interface takes actual dates rather than constructing trades from
tenor strings. See `licenses/quantlib-ois.txt` for attribution.

- `overnight_coupon(asof, dates, known [, curve])` takes the strictly ordered
  overnight value-date boundaries as Gregorian ordinals (see `iso_day`).
  `known` gives the historical fixing prefix, including today's fixing only
  if supplied. A missing past fixing is an error, not a forecast. One
  Friday-to-Monday fixing accrues for three days, not three compounding
  steps. The forecast suffix telescopes to its start/end discount-factor
  ratio. The result's `growth` is the accrued interest per unit notional,
  i.e. the compound factor minus one; `rate` annualizes it on ACT/360.
- `make_ois_schedule(boundaries, payment, fixed_tau)` supplies the common
  fixed and overnight accrual boundaries, payment dates and fixed-leg
  accrual fractions. Regular periods and stubs are supported through
  explicit dates. The caller handles holiday calendars, conventions, spot
  lag and business-day adjustments. Payment dates can be later than the
  accrual dates.
- `ois_swap(schedule, forecast, fixed_rate [, discount])` values a fully
  forecast swap per unit notional. It reports the floating PV, fixed
  annuity, par rate and fixed-payer NPV. The optional discount curve
  may differ from the overnight projection curve but must have the same
  reference date. Use `make_ois_curve(dates, discounts)` to supply curves:
  first factor exactly 1, positive factors thereafter, log-linear
  interpolation in days with no extrapolation.
- `bootstrap_ois(asof, schedules, quotes, curve, report)` calibrates a single
  curve for both projection and discounting. Quotes are decimal par rates;
  each helper's last payment is its QuantLib LastRelevantDate pillar in this
  scope. It sorts input quotes, rejects duplicate pillars, accepts rising
  discount factors, and checks repricing before returning a usable curve.
  `report%failed_input` gives the original 1-based row when applicable.

The coupon pricer is for standard unshifted compounded overnight interest.
No lookback, lockout, observation shift, arithmetic averaging, daily
compounded spread, or partial accrued coupon is supplied. The swap pricer
does not yet assemble historically fixed or partly fixed coupons into
seasoned swaps. Separate forecast/discount curves are supported in valuation,
not in the bootstrap. This is not the Treasury curve, and no data is fetched.

```text
cd qf-fixedincome
fpm run --profile release ois_demo
fpm test test_ois --profile release
```

The fixture generator `tools/make_ois_fixture.py` requires QuantLib 1.44 only
to regenerate the reference data. The Fortran suite uses the bundled file:
68 coupons over weekends and a U.S. holiday, 18 OIS curves with varying
settlement and payment lags (342 pillar and off-pillar discounts), and 54
dual-curve swap PV and fair-rate comparisons. All rates are synthetic.
