# G2++ bond options and European swaptions

A **targeted QuantLib 1.44 adaptation** of
[G2](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/twofactormodels/g2.cpp)
and [G2SwaptionEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/swaption/g2swaptionengine.hpp).
See the [license notice](../licenses/quantlib-g2-rates.txt).

Use two correlated Gaussian Ornstein–Uhlenbeck factors with mean
reversions `a,b`, short-rate volatilities `sigma,eta`, and Brownian
correlation `rho`. The initial discount curve is supplied. A bond option
uses the Black formula with a width derived from the integrated
two-factor covariance. A physically settled European swaption with a
single curve and nonnegative fixed coupons uses one conditional normal
integration: solve the exercise boundary in the second normal variable,
integrate that variable analytically, and integrate the first variable
numerically. The native routine uses adaptive Gauss–Legendre integration
over ±12 standard deviations, not QuantLib's chosen segment count.
It computes the cheaper side and uses payer–receiver parity for the other.

Unlike QuantLib's matched same-start comparison here, the native
interface also allows a delayed swap start, using the start-date
forward measure. That feature was compared against independent nested
quadrature of the full payoff. No floating-leg margin or cash settlement,
separate projection curve, or calibration is inferred. The exact
one-factor cases (one zero volatility or equal reversions) reduce
to the existing Jamshidian model. For nondegenerate swaptions, the
supported maximum ratio log-standard deviation is 3. Degenerate
numerical covariance outside the analytic reductions, or integration
that fails the refinement check, returns nonzero status. The reported
error measures quadrature refinement, not model, rounding, or tail error.

## Run

From `qf-fixedincome`:

```text
fpm run --profile release g2_rates_demo < fixtures/g2_rates.txt
```

The first line is the number of cases. Each case begins
`kind a sigma b eta rho side`, with side +1 for call/payer and −1 for
put/receiver. For `bond` the second row is
`exercise maturity df_exercise df_maturity strike` (unit face);
for `swaption` it is `exercise start df_start nominal payments`,
then one `pay_time df_pay coupon_cash` row per payment. Exclude principal
from coupon amounts. The auxiliary output is total log standard deviation
for a bond option or payer swap PV for a swaption.

`python tools/check_g2_rates.py --exe PATH` verifies 216 bond options
and 96 same-start swaptions against QuantLib 1.44, plus 12 delayed-start
swaptions against independent nested integration. The corresponding
maximum price gaps were 1.67e−16 per unit face, 3.0e−11 per 100 notional,
and 2.37e−13 per 100 notional.
