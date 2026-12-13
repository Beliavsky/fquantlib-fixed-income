# GSR volatility calibration by swaption expiry

This is a targeted adaptation of QuantLib 1.44's
[`Gsr::calibrateVolatilitiesIterative`](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/gsr.hpp).
It fits one constant short-rate volatility per expiry while holding mean
reversion fixed. Instead of invoking a general optimizer for each swaption,
it brackets the supplied premium with the single-curve GSR pricer and solves
by bisection. Prices are time-zero currency amounts, not implied volatilities.
Existing market-vol swaption routines can convert market quotes to premiums
with the proper exercise, annuity, strike and settlement conventions first.

`calibrate_gsr_volatilities(kappa_knots,kappa,quotes[,sigma_max])` expects one
`gsr_calibration_quote` per distinct, strictly increasing positive expiry.
Set `exercise`, `start`, `pay_times`, `df_start`, `df_pay`, `nominal`,
`coupons`, `side` (`gsr_payer` or `gsr_receiver`) and `premium`. Fixed
coupons are cash amounts excluding principal. Time is in years from the
discount curve reference date. Scope and cash-flow restrictions are those of
[`gsr_swaption`](GSR_SWAPTION.md): fully forecast, physical European
single-curve swaptions with no payment lag and a single exercise boundary.

Mean-reversion knots need not coincide with calibration expiries. The model
uses their sorted union with all but the last expiry; reversion retains its
input segments and the last fitted volatility extends past the last expiry.
The combined grid supports at most 256 breakpoints. Mean reversion after
expiry can still affect swap cash-flow loadings, even though volatility after
expiry cannot affect a European price.

The default upper search bound is 0.20 in absolute annualized short-rate
volatility units. A smaller ceiling may apply to stay within the underlying
pricing routine's validated loading range. `fit%floor(i)` and
`fit%ceiling(i)` report the feasible search interval in **premium** units:
the floor is the price with the new segment at zero, with all earlier fitted
segments unchanged. It can exceed ordinary intrinsic value. The floor is
accepted as zero volatility; a numerically flat search interval cannot
identify a volatility and is rejected. Out-of-range quotes are not clipped.

On success the result contains the fitted model, segment volatilities
`sigma`, model premiums `fitted` and model-minus-quote `residual`.
On failure inspect `status`, `failed_quote` (one-based when a quote is
identified), `fitted_count`, and any populated bounds or preceding fits.
The model component is not usable after failure. An exact in-sample fit
with one quote per segment is not evidence that the parameters explain
other strikes or tenors; use held-out instruments for that check.

The regression uses dated QuantLib 1.44 iterative fits on flat and tilted
curves, including negative rates and piecewise reversion. It checks ordinary
price/volatility parity and off-pillar swaptions with changed strikes and
tenors. It also checks an independent reversion grid, zero segment
volatility, an infeasible second quote and a user-set upper search bound.

```sh
fpm test test_gsr_calibration --profile release
fpm run gsr_calibration_demo --profile release
```

Optional fixture regeneration uses QuantLib Python 1.44:
`python tools/make_gsr_calibration_fixture.py`. No Python dependency is
required to build or test the packaged Fortran.
