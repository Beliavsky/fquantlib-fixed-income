# Fitted Treasury curves

This is a targeted adaptation of QuantLib 1.44's
[Nelson–Siegel and Svensson fitting methods](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/yield/nonlinearfittingmethods.cpp)
and [clean-price curve fitting objective](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/yield/fittedbonddiscountcurve.cpp).
It does not replace the exact, piecewise [Treasury curve bootstrap](TREASURY_CURVE.md).

## Usage

`qf_treasury_fit` accepts ordinary fixed-rate coupon bonds using
`treasury_fit_bond_quote(bond, settlement, clean_price [, weight])`.
`make_treasury_fit_quote` alternatively takes explicit future payment dates,
cash per $100 face, clean quote, accrued interest per $100, and optional
weight. It does not calculate ex-coupon or nonstandard accruals. Include
principal in the final cash flow. For each bond, the model divides each
payment-date discount factor by the settlement discount factor and subtracts
accrued interest. Bonds can settle on different dates on or after the curve
reference date. Time is ACT/365F.

`fit_treasury_curve(family, reference_day, quotes [, initial])` uses a deterministic,
bounded multistart solver with analytic price derivatives. There are at least
four quotes for Nelson–Siegel or six for Svensson. The objective is the sum of
squared **weighted** clean-price residuals, normalized by the sum of squared
weights. Equal weights are the Fortran default; supply explicit weights to
match another implementation. In particular, this does not automatically
replicate QuantLib's inverse-modified-duration defaults. The solver is native
Fortran, not a translation of QuantLib's optimizer. The beta bounds are
±8 in fractional rate units, and the decay search is 0.03 to 100 years.
The optimizer need not find a global minimum.

`fitted_treasury_curve` also accepts known parameters for evaluation without
fitting. Beta coefficients are **fractional rates** (e.g. 0.04 = 4%). Tau is a
**decay time in years**; for QuantLib, use kappa = 1/tau. Convert Federal
Reserve percentage-point coefficients by dividing by 100. Nelson–Siegel uses
three beta coefficients and one tau; Svensson uses four and two. The module
returns continuous zeros, instantaneous forwards, discounts and regular
equal-time par coupon rates. Evaluating beyond the observed maturities is
parametric extrapolation, not additional market evidence.

## How to read the diagnostics

The result includes weighted RMS and per-bond price residuals, multistart
agreement count, a bound flag, and singular values of the weighted price
Jacobian on the scale of one percentage point per beta and log years per tau.
It reports numerical rank (relative threshold 1e-7 with a 1e-12 absolute floor)
and flags weak identification when the smallest singular value is less than
1e-3 times the largest, or rank is deficient. This is a **local** diagnostic,
not proof of unique identification or a parameter confidence interval.
When the two Svensson decay times coincide, only their curvature coefficient
sum matters to the curve; the tests demonstrate an exactly invariant curve
even when the coefficient split changes.

## Verification

```sh
fpm test test_treasury_fit --profile release
fpm run treasury_fit_demo --profile release
```

The dated QuantLib-Python 1.44 fixture supplies eight synthetic panels (128
training and 48 held-out bond prices), clean and noisy, with positive and
negative short rates. It uses the scalar squared-error objective with Simplex
and supplies the same explicit weights as Fortran. Use
`python tools/make_treasury_fit_fixture.py` to regenerate it. Simplex is used for
the reference because the upstream cost vector contains *squared* residuals;
an optimizer that squares those entries again has a different noisy-data
objective. The Fortran exact panels recover the chosen decay times, and the
noisy panels test clean prices and discount factors without requiring
identical fitted coefficients.

Additional evaluator tests use only the published parameter rows from the
[Federal Reserve's 2026 nominal table](https://www.federalreserve.gov/data/yield-curve-tables/feds200628_1.html)
and [1978 nominal table](https://www.federalreserve.gov/data/yield-curve-tables/feds200628_26.html).
These are already-fitted curves, not raw bond quotations. The 2026-11-27 row's
large offsetting Svensson curvature coefficients still give a 4.984714% 10Y
continuous zero and discount factor 0.607458493. The 1978-11-14 row's negative
inactive tau is ignored in Nelson–Siegel mode, not accepted as a Svensson
decay.

See `licenses/quantlib-treasury-fit.txt` for attribution and terms.
