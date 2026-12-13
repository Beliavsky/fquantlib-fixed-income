# G2++ calibration to European swaption premiums

The workflow adapts QuantLib 1.44's SwaptionHelper quote-to-premium approach:
convert market volatility quotes to European swaption premiums, then compare
them with the G2++ premiums. The bounded multistart least-squares optimizer,
numerical rank checks and holdout workflow are native Fortran, not translations
of the QuantLib optimizer. The G2++ pricer and market quote engines are the
existing targeted ports.

- Supply `g2_swaption_quote(:)` with explicit exercise/start times, fixed
  cash flows, same-curve discount factors, side, notional, premium and
  positive premium scale. Side is `qf_call` for the fixed payer.
- Alternatively, `g2_quote_from_vol` takes the same dates and discounts,
  per-payment accrual fractions, fixed rate, and a Normal or shifted Black
  quote. The volatility time is a separate explicit year fraction; pass
  ACT/365 Fixed for the usual QuantLib SwaptionHelper clock. Rates and
  normal vol are decimals (80 bp normal vol is 0.008). Only physical,
  single-curve, zero floating spread and nonnegative fixed coupons are
  supported in this helper. Deferred exercise-to-start is accepted by
  the native pricer, but the QuantLib panel below uses equal dates.
- `g2_fit_swaptions` minimizes mean squared errors in
  `(model_premium - input_premium) / scale`. Scale can be one for raw
  currency error, or a positive quote width or vega-based scale. Use
  consistent notional per input or normalize via scale. There is no
  implicit relative-error or vega weighting.
- Seven deterministic starts explore positive mean reversions
  [0.001, 3] and factor volatilities [0.0001, 0.15], with correlation
  [-0.995, 0.995]. No external optimizer or LAPACK is needed. The best
  fit is returned with the lower mean reversion first, removing
  interchangeable labels. A no-convergence status can still carry
  the best candidate; do not treat it as verified recovery.
- The local singular values are for the scaled-premium Jacobian with
  respect to log mean reversions, log volatilities, and correlation.
  Rank counts singular values above both 1e-10 and 1e-6 of the largest;
  weak identification also flags a ratio below 1e-3. This is a local
  numerical diagnostic, not a confidence interval. `g2_identification`
  can also check a supplied model. At equal mean reversions, the model
  collapses to one Gaussian factor and calibration cannot recover both
  volatilities and correlation separately.
- `near_optimal_models` gives endpoints of starts within the supplied
  additive scaled-RMS tolerance (default 1e-6) of the best result.
  Reprice held-out expiries and tenors separately. The width across
  these endpoints is not a global bound on model risk.

## Reproduce the demo

From `qf-fixedincome`:

```text
fpm test test_g2_calibration --profile release
fpm run --profile release g2_calibrate < fixtures/g2_calibration.txt
```

Each of the two synthetic 25-contract panels withholds the entire
three-year expiry and seven-year tenor (nine contracts, overlap counted
once). One training panel is clean and one has deterministic small
premium perturbations. Independent prices were produced by QuantLib
1.44; regenerate them with `tools/make_g2_calibration_fixture.py`.
The rank test uses two distinct parameter triples with identical
effective Hull–White volatility, giving the same 2Y × 5Y ATM price.
No market data or out-of-sample trading claims are involved.

The demo accepts a comment header and panel count, then for each panel:
`n id a sigma b eta rho` (last six values are fixture metadata and not
used to fit), followed by rows `nCoupons holdoutFlag side expiry dfStart
strike marketPremium referencePremium scale` and three lines of payment
times, discounts and accruals. The demo uses start equal to exercise
and notional 100. Flag zero means training; flagged rows are never
passed to the fit. The library API does not need a reference premium.
