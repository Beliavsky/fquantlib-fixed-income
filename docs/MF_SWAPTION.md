# Co-terminal Markov-functional swaption calibration

Targeted Fortran adaptation of
[QuantLib 1.44 MarkovFunctional](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/markovfunctional.cpp).
It fits physically settled European payer/receiver smiles on swaps with
different starts but the same terminal payment date. The discount and projection
curve are the same. Each possible swap start is a fixed-leg reset date, and
each later fixed coupon pays at the next date in the supplied schedule. Supply
year fractions and accruals explicitly; there is no implicit calendar, payment
lag, dual curve, or cash settlement in this port. For disconnected expiry and
payment schedules use another engine.

In module `qf_mf_caplet`, create an `mf_swaption_smile` per expiry with
`make_mf_swaption_mixture(forward,annuity,shift,weights,forwards,stddev)`.
The annuity is the present value of the fixed leg per unit coupon and notional;
it is not divided by the sum of accruals. Each `stddev` is a total log standard
deviation. Use one component for a flat shifted-Black smile. A mixture defines
a smooth nonflat smile whose component forwards must preserve the supplied
par rate. This is the native smile input, not a port of QuantLib's Kahale or
SABR smile extrapolation. `mf_swaption_market_price` returns an input
smile premium per unit notional, without running calibration.

`make_mf_swaption_curve(times,discount,accrual,smiles,kappa[,grid_points])`
returns the shared `mf_caplet_curve` grid type. There are n+1 times and
discount factors and n accruals and smiles (1–24 expiries). Index i denotes
the swap starting at times(i), not today. Check `mf_curve_status`; inconsistent
annuity/forward inputs are invalid, and nonpositive model deflators or excessive
curve drift are rejected, not clipped. Call `mf_curve_rate` for the modeled
swap rate, `mf_curve_bond` for conditional zero-coupon bonds on the grid's dates,
`mf_curve_discount(..., implied=.true.)` for the recovered fit, and
`mf_curve_price` for integrated payer (qf_call) or receiver (qf_put) PVs.
State is a standardized terminal-measure OU variate, not the short rate.

At reset i, let B_i be the reciprocal terminal-bond price and define the
terminal-unit fixed annuity A_i as the sum of each accrual times the
conditional expected payment-date deflator. The annuity-measure digital is
the terminal-measure tail weighted by A_i and normalized by its mean.
Invert the market smile at that tail to find S_i, and set B_i = 1 + A_i S_i.
Rolling backward from the last payment therefore recovers both smile and
bond prices. The last single-payment swaption is the caplet special case.
European payoffs in terminal units are the positive part of
±(B_i − 1 − strike × A_i), integrated through payoff crossings.

`fpm test test_mf_swaption` checks pinned QuantLib prices/states, repricing
of the supplied smile, and an independent negative-rate two-expiry mixture.
`tools/make_mf_swaption_fixture.py` regenerates the QuantLib 1.44 fixtures;
`tools/check_mf_swaption_two_dates.py` reproduces the independently calculated
annuity tilt without QuantLib. Run `fpm run mf_swaption_demo --profile release`
for a nonflat smile example. Python is not needed to build or test Fortran.
