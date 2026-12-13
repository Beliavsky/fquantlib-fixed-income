# Black–Karasinski swaption calibration

This is the QuantLib
[BlackKarasinski](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/blackkarasinski.cpp)
calibration workflow with the existing `TreeSwaptionEngine` adaptation and
a native bounded, multistart Nelder–Mead optimizer. It fits two parameters
to option premiums, not to historical short rates and not to volatility
quotes directly. Convert implied vols to model-consistent market premiums
with the market swaption routines first.

In `qf_bk_calibration` supply a panel of `bk_swaption_quote` values:
reset/payment times on the curve clock, coupon cash per unit notional
at each time, a logical exercise mask, payer/receiver side, the
observed premium per unit notional, and a positive residual scale.
The exercise dates must meet the co-terminal reset conventions of the
tree pricer. Choose one true mask entry for each European quote.
The objective is the mean squared premium error divided by squared
quote scale; a smaller scale increases a quote's influence.

`bk_fit_swaptions(curve_times,discounts,quotes,steps)` returns the model,
scaled residuals, local Jacobian rank and search-bound indicator. The
fit holds the initial discount curve fixed; strictly decreasing
discounts are required because the model short rate is positive.
A small error or an optimizer success is not evidence of identification:
inspect rank, bounds, sensitivity to grid resolution and held-out prices.
Bounds are [0.002, 2] for mean reversion and [0.01, 0.90] for log-rate
volatility in annual time units.

The trees are fit under the same log-linear input discount curve and
the same time-grid rule at each trial. Grid-refined estimates can move
because the exercise surface and branch rounding change. Separate caps,
cash settlement, dual-curve forecasting and misaligned exercise dates
are outside this calibration entry point.

`test_bk_calibration` fits six European premiums from each QuantLib panel
and verifies four held-out Bermudan prices, with a separately perturbed
premium check and a nonpositive-forward rejection. The fixture generator
uses QuantLib 1.44 and matches the exact event grid; it does not invoke
QuantLib's optimizer.
