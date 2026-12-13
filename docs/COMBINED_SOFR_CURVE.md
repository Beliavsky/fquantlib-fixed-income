# Combined SOFR futures and OIS curve

This is a native integration of the QuantLib-derived SR1/SR3 and OIS
ports, not an additional QuantLib model. It bootstraps a single
log-linear SOFR discount curve from short-end futures and longer OIS
quotes. The Treasury curve is a separate object and is not used.

Use `bootstrap_sofr_curve` in `qf_sofr_curve` with as-of ordinal,
futures contracts and IMM quotes, and OIS schedules and decimal par
rates. Inputs can be unsorted. The futures quotes fix the short
nodes first. The OIS bootstrap extends that curve without changing
any short-end nodes. Both instrument sets are repriced before a
successful curve is returned; a failed fit returns no partial curve.

## Choosing which quotes enter the fit

- Any OIS whose **accrual end** is at or before the last futures pillar
  is held out as overlap, even if its payment falls later.
- The optional `buffer_days` (calendar days, default zero) holds out
  any additional OIS with accrual end at or before the last futures
  pillar plus the buffer. There is no universal buffer. For context,
  the [QuantLib Guide's worked panel](https://www.quantlibguide.com/Curve%20bootstrapping.html#risk-free-curves)
  illustrates a one-calendar-month buffer. Our numerical comparisons use
  separate synthetic panels, not the Guide's quoted data.
- All longer OIS are selected. Their **last payment** is the candidate
  node, matching the usual last-relevant-date convention in this scope.
  Duplicate active pillars fail rather than being silently dropped.
- If no OIS qualifies, the futures-only curve is returned. No tail is
  extrapolated, and an unpriceable held-out rate appears as NaN. A
  one-payment OIS can still have a par rate when its later payment
  discount is missing: the common discount cancels. Its NPV, by
  contrast, still requires the discount factor at payment.

`report` gives original input-row selection and any failed leg/index;
futures residuals are in IMM points, OIS residuals in rate basis points
(model minus quote). Each continuously compounded ACT/365F forward
between successive nodes is reported. Absolute forwards above the
optional `forward_warning` (decimal, default .10) are flagged, not clipped.
This warns about numerical or economic tension but does not decide whether
a real calendar turn is valid. It is not an arbitrage or liquidity test.

## Verification and demo

```text
cd qf-fixedincome
fpm run --profile release sofr_curve_demo
fpm test test_combined_sofr --profile release
```

The synthetic demo has two futures and three OIS candidates. One OIS
ends at the futures pillar but pays later and is 5 bp away from the
futures-implied par rate. Another ends one day later; including it
fits the quote but forces a 13.0454% one-day forward. A two-day OIS
buffer holds out both quotes and makes the tension visible in the
residuals. A separate test recovers the exact discount factor of
0.958 at the final lagged payment.

Eight further fixture panels match QuantLib 1.44
`PiecewiseLogLinearDiscount` with matched effective pillars, payment
lags, negative and positive rates, and explicit quote selection.
`tools/make_combined_sofr_fixture.py` regenerates the fixtures.
Projection and discounting are single-curve, future convexity
adjustments must be supplied, and no exchange calendars, future
prices or OIS market data are inferred.
