# Smile-calibrated co-terminal Bermudan swaptions

Targeted adaptation of the backward induction in QuantLib 1.44
[Gaussian1dSwaptionEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/swaption/gaussian1dswaptionengine.cpp)
for a calibrated [co-terminal Markov-functional model](MF_SWAPTION.md).
It adds optional exercise dates, not a new calibration or a new volatility model.

Call `mf_swaption_bermudan_price(model,exercise,side,strike)` from `qf_mf_caplet`.
`exercise` is a nonempty, increasing list of calibration grid indices where
the holder may enter the remaining co-terminal swap, e.g. `[1,3]`. Indices can
skip calibrated dates but cannot include the terminal payment date. The strike
is one constant fixed coupon. Prices are PVs per unit notional. Use `qf_call`
for payer, `qf_put` for receiver. A one-date schedule reduces exactly to
`mf_curve_price`; invalid schedules return a quiet NaN.

The engine compares the immediate remaining-swap PV in terminal bond units
with conditional Gaussian continuation value on each exercise date.
The first exercise's value is integrated under the terminal measure and
multiplied by today's terminal discount factor. No exercised cashflow is
included twice, and rates need not be positive. Increase the grid density
to assess sensitivity, particularly near exercise boundaries.

Only physical exercise, single-curve discount/projection, and starts at
calibrated resets are supported. No exercise settlement lag or dual-curve
cashflow is assumed. Tests compare QuantLib payer and receiver PVs and check
that adding exercise dates does not destroy option value. The independent
two-date reference integrates conditional lognormal continuation without a
state grid. Run `fpm test test_mf_bermudan` and `fpm run mf_bermudan_demo`.
