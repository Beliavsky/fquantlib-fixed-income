# Linear TSR for constant-maturity swap (CMS) coupons

Targeted Fortran adaptation of QuantLib 1.44
[LinearTsrPricer](https://github.com/lballabio/QuantLib/blob/v1.44/ql/cashflows/lineartsrpricer.cpp),
using its explicit rate-bound strategy. A CMS coupon references the par swap
rate at a future fixing; the forward par swap rate alone is not the
payment-measure expected fixing. The Linear TSR approximation uses
swaption prices across strikes to adjust it for convexity.

`qf_cms_tsr::price_cms_tsr` accepts explicit fixing and payment days, the
underlying swap's forward par rate and fixed-leg payment dates and accrual
fractions, its discount curve, a model mean reversion, and the volatility
expiry time. The swap rate can come from a different projection curve. An
optional distinct coupon discount curve must have the same reference
date; it changes the PV rather than the adjusted rate. The calculation
uses Actual/365 Fixed for the linear-model time weighting and uses the
volatility time supplied by the caller for option prices. It follows
QuantLib's near-zero mean-reversion limit.

Use either one flat volatility or a strike grid of normal or shifted Black
volatilities. A grid is interpolated linearly in vol, and it must cover
both integration wings. There is no wing extrapolation. Bounds and smile
strikes are in **raw swap-rate units**, even in the shifted Black model
(the lower bound plus shift must be nonnegative). Normal vol is in rate
units per square root year. Black vol is a decimal percentage per square
root year. Optional cap/floor strikes apply to the geared and spread
coupon, and their converted index strikes must lie within integration
bounds. Gearing must be positive. Fixed coupons receive the supplied
observed fixing, with no volatility input needed and no convexity
adjustment. Payments on or before the curve reference date return zero.

If F is the forward swap rate, A is discounted fixed-leg annuity and
G is the mean-reversion loading from fixing, the normalized linear
slope is

```text
lambda = (sum_i [w_i G(payment_i)] - A G(coupon_payment))
         / (D(last_swap_payment) G(last_swap_payment) + F sum_i [w_i G(payment_i)])
w_i = accrual_i D(payment_i)
```

The uncapped rate adjustment is twice this slope times the sum of unit
OTM receiver and payer swaption price integrals. Capped or floored
coupons use the corresponding TSR optionlet replication with its
strike boundary term. The result separates the adjusted index rate,
convexity adjustment, caplet and floorlet rate deductions/additions,
and coupon PV. Equal cap/floor strikes reduce to a fixed coupon.
Results are conditional on the supplied smile and integration wings.
No smile-arbitrage repair or automatic choice of integration bounds is
applied. The other QuantLib integration-bound strategies, automatic
swaption cube construction, CMS spread coupons, and exact stochastic
discounting are not part of this port.

```sh
fpm run --profile release cms_tsr_demo
fpm test --profile release --target test_cms_tsr
# Optional fixture generation (QuantLib 1.44 and SciPy, respectively)
python tools/make_cms_tsr_fixture.py
python tools/check_cms_tsr_smile.py > fixtures/cms_tsr_smile.txt
```

Tests compare 128 flat-smile QuantLib coupons with positive and negative
rates, both vol models, two swap tenors, different payment lags, separate
curves and capped/floored coupons. The nonflat-smile test uses independent
SciPy quadrature. A flat normal smile also has an analytic broad-wing check:
the rate adjustment tends to the linear slope times normal variance.
