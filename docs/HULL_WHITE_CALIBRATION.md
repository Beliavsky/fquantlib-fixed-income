# Hull–White calibration to swaption premiums

A **qf-fixedincome calibration workflow** around the targeted QuantLib
[Jamshidian pricer](JAMSHIDIAN_SWAPTION.md). It uses the price-error
objective familiar from QuantLib calibration helpers, with a native
bounded, damped least-squares solver rather than a port of the
QuantLib optimizer.

The discount and projection curve remain fixed. Supply synthetic or
observed premiums, with positive scales in each premium's units. The
objective is the sum of squared (model minus market) / scale. Scales
may be tolerances or half bid–ask widths; this is not a bid–ask
feasibility search. Six initial guesses are tried in log-parameter
coordinates, with mean reversion bounded to `[1e-5,3]` and annual
short-rate volatility to `[1e-6,0.3]`.

The fit reports RMS and largest scaled residual, boundary contact,
and local rank of the weighted price Jacobian. Status zero means the
solver converged; it does not mean quotes are well fit or both
parameters are identified. A single swaption can leave rank one.
Rank is a local numerical diagnostic, not a confidence interval.
Holdouts are priced only after fitting.

From `qf-fixedincome`:

```text
fpm run --profile release hw_calibrate < fixtures/hw_calibrate.txt
```

First row gives training and holdout counts. Each quote begins with
`exercise start df_start nominal side n_payments premium scale`, then
`pay_time df_pay coupon_cash` rows. As in the Jamshidian pricer, the
engine adds principal to the last coupon. Holdout rows have the same
format and follow all training quotes.

`tools/check_hw_calibration.py --exe PATH` uses independent Gaussian
integration to construct two synthetic training panels and eight
held-out premiums in total. The maximum held-out price error was below
4e−12 per 100. With perturbed quotes, the scaled RMS was 0.243984049
and the parameters agreed with an independent SciPy least-squares fit
to better than 1e−9. No market-data accuracy is implied.
