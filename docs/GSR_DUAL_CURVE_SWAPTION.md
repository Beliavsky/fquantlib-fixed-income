# GSR term-rate swaptions with separate curves

This targeted QuantLib 1.44 port adapts the term-index branch of
[`Gaussian1dSwaptionEngine`](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/swaption/gaussian1dswaptionengine.cpp)
and [`Gaussian1dModel::forwardRate`](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/gaussian1dmodel.cpp).
It uses a single Gaussian factor with the same state-dependent bond loading
on the discount and projection curves. The initial curves can differ, but the
model does not introduce an independent stochastic basis factor.

`gsr_dual_curve_swaption(model,side,exercise,first_fixed,first_float,pay_fixed,
df_fixed,fixed_cash,nominal,floating[,grid_points])` prices a **physical** payer
or receiver. Supply one exercise date for European or several for Bermudan.
All dates are model times in years from the common curve reference date.
Explicit 1-based indices `first_fixed` and `first_float` select the remaining
suffix of each coupon leg at each exercise. Fixed amounts are cash, not rates,
and neither leg exchanges principal. A `gsr_term_coupon` has:

- `index_start`, `index_end` and `payment` times;
- `projection_start` and `projection_end`, the time-zero index-curve factors;
- `df_payment`, the time-zero discount-curve factor;
- `index_accrual`, `payment_accrual`, and additive `spread` in decimal units.

The distinction between index accrual and payment accrual matters for a
stub. In state `x` each term coupon is the payment discount bond times
`nominal * payment_accrual * ((Pproj(start,x)/Pproj(end,x)-1)/index_accrual + spread)`.
The floating leg generally does not telescope. When payment differs from
index maturity, combining the three state-dependent bonds introduces a
Gaussian tilt correction. If the curves coincide, the full accruals match,
and payment is at each index maturity with no spread, the floating leg
telescopes and the result reduces to the original single-curve engine.

The [Gaussian1d rollback](GSR_BERMUDAN_SWAPTION.md) returns the option price,
last-exercise-date-only value and early-exercise premium. The grid default is
1201 points; use a larger odd count to check convergence. All coupons must be
fully forecast from the supplied model state at exercise. The caller chooses
remaining coupons and supplies the index dates; this routine does not infer
holiday schedules, reconstruct already-fixed coupons, or implement compounded
overnight coupons, market quote conversion or cash settlement. The original
single-curve calibration routine is unchanged.

The regression fixture uses QuantLib 1.44 with independent discount and
projection inputs, separate fixed and floating schedules, and zero/nonzero
spreads, stubs, and negative-rate cases. An independent closed-form
one-payment check covers payment lag at a higher volatility than the QuantLib
fixture. Fortran tests do not require Python.

```sh
fpm test test_gsr_dual_curve --profile release
fpm run gsr_dual_curve_demo --profile release
```
