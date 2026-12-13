# GSR Bermudan swaptions

This targeted adaptation of QuantLib 1.44's
[Gaussian1dSwaptionEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/swaption/gaussian1dswaptionengine.cpp)
prices physical, single-curve Bermudan swaptions in the GSR model, including
piecewise volatility and mean reversion. Supply the model directly or reuse
the model from [GSR volatility calibration](GSR_VOL_CALIBRATION.md).

`gsr_bermudan_swaption(model,side,exercise,start,first_pay,pay_times,df_start,
df_pay,nominal,coupons[,grid_points])` takes explicit allowed exercise times.
For each date supply the residual swap start (at or after exercise), its
discount factor, and the 1-based index of the first remaining fixed payment.
A right into a forward-starting swap is therefore distinct from an immediate
start, and the engine does not snap exercise or payment times. A date of
zero is an immediate exercise opportunity if explicitly included by the
caller; QuantLib itself excludes reference-date exercise. Coupon amounts
are in currency and exclude principal. Starting and payment discount factors
are time-zero factors from the same curve. The fully forecast floating leg
telescopes to the start bond minus the final bond. Amortization, separate
projection and discount curves, fixings, payment lag, and cash settlement
are not in this port. Supply the actual coupon suffixes, not calendar rules.

The algorithm works backwards under the final-payment forward measure,
taking the greater of exercise and continuation at every grid node.
Unlike QuantLib's spline, this implementation integrates a piecewise-linear
interpolant exactly against the conditional Gaussian inside the grid.
It uses constant tails beyond nine standard deviations plus the largest
loading shift, and truncates the conditional interval scan at twelve
conditional standard deviations (plus the intersected cells). The default
grid has 1201 points; change to an odd count between 101 and 8001 and check
price convergence if tolerances are tight. The Bermudan grid path rejects
standardized terminal-measure loadings above six. One-date cases use the
existing exact European integration when available. The reported price
is bounded below by the last-date-only value; if the exact European
routine cannot handle the last payoff, this comparison also uses the grid.
The result includes price, last-date-only value, their difference, and
status. A zero early-exercise premium does not imply that no path exercises.

Run the demo and fixture tests:

```sh
fpm run gsr_bermudan_demo --profile release
fpm test test_gsr_bermudan_swaption --profile release
```

The fixture includes payer and receiver contracts, negative rates, tilted
discount curves, changing model parameters, and exercise on or before
coupon accrual start. Regenerate with QuantLib Python 1.44 using
`tools/make_gsr_bermudan_fixture.py`. An independent two-date check in
`tools/check_gsr_bermudan_two_dates.py` uses SciPy integration and a
closed-form conditional last-date payoff. Neither Python package is
required to build or run the Fortran tests.
