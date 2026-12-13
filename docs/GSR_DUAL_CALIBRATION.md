# Dual-curve GSR volatility calibration

`calibrate_gsr_dual_volatilities(kappa_knots,kappa,quotes[,sigma_max,grid_points])`
adapts [QuantLib 1.44 Gsr::calibrateVolatilitiesIterative](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/gsr.hpp)
when the swaption's floating coupons are forecast on a different curve from
the discount curve. Use one European premium per increasing positive expiry.
Each `gsr_dual_calibration_quote` specifies the option side, exercise,
notional, premium, fixed-leg payment times, discount factors and fixed cash
amounts, and an array of `gsr_term_coupon` records; see
[dual-curve pricing](GSR_DUAL_CURVE_SWAPTION.md). Premiums are time-zero cash
amounts, not implied volatilities.

The method fits the successive short-rate volatilities, with mean reversion
fixed on its own time grid. The last fitted volatility extends past the last
expiry. It reports premiums and residuals, conditional zero-volatility floors
and upper brackets, and the first failed quote when applicable. A partial fit
does not return a usable model. The default `sigma_max` is 0.20, subject to the
pricing domain. The default calibration mesh has 4801 points; when repricing,
use the same mesh for an exact numerical comparison or refine it to check
discretization. Single-curve calibration retains its analytic pricer.

**Calibration requires each floating payment time to equal its index
maturity**, even if the accrual fractions differ. Lagged floating payments
remain supported by the pricing function. A payment lag can change the
cashflow weights as variance changes, destroying monotonicity. In a
deliberately extreme two-year-lag example, a $2 premium per $100 has two
short-rate volatility solutions (6.63% and 42.08%); they price a zero-lag
holdout at $2.77 and $21.74. The calibration rejects such input rather than
silently relying on one bracket.

The dated fixture uses QuantLib 1.44 iterative fits on separate projection
and discount curves, including negative rates. Off-expiry, off-tenor and
off-strike instruments are held out of the fit. A separate closed-form
one-coupon test checks two known segment volatilities and tests that using the
discount curve for projection makes a feasible receiver quote impossible.
These are synthetic tests, not evidence of market fit.

```sh
fpm test test_gsr_dual_calibration --profile release
fpm run gsr_dual_calibration_demo --profile release
```

Fortran tests need no Python dependency. Optional regeneration uses QuantLib
Python 1.44 via `tools/make_gsr_dual_calibration_fixture.py`; the independent
analytic check is `tools/check_gsr_dual_calibration.py`.
