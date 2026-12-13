# Recovering optionlet volatilities from cap/floor term quotes

Targeted adaptation of QuantLib 1.44
[OptionletStripper1](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/volatility/optionlet/optionletstripper1.cpp)
for explicit schedules. It prices each quoted cap/floor as a strip with one
common quoted volatility, subtracts the preceding term PV, then inverts the
resulting single-optionlet premium. The stripped volatilities, not the input
term volatilities, reproduce all the quoted term prices when applied one row
at a time.

`qf_optionlet_stripper::strip_optionlet_vols` accepts live
`optionlet_terms` in strictly increasing fixing and payment order, a discount
curve, increasing coupon strikes, and a matrix of term volatilities
`(number of optionlets, number of strikes)`. Row i must cover exactly the
first i optionlets, including row 1. An optionlet must have strictly positive
notional and a future fixing date. Supply index forwards, payment dates,
accrual fractions, and volatility times as in the
[market cap/floor engine](MARKET_CAPFLOOR.md). The forward and discount
sources can differ. Supply any interpolation needed to obtain missing term
quotes before calling; the stripper does not interpolate or invent quotes.
The same normal or shifted Black quote convention is used for input and
output. With no switch supplied, strikes below the mean index forward use
floor quotes and the rest use cap quotes. When coupons have non-unit gearing
or nonzero spread, pass an explicit switch in coupon-strike units if the
average raw index forward is not the intended cut.

The result includes the side used per strike, quote term PV, the implied
incremental premium, its intrinsic lower bound, stripped vol, and rebuilt
term PV minus quote PV. The solver uses bounded bisection. At the intrinsic
boundary within floating-point tolerance it reports zero volatility and
`qf_at_lower`; this is a boundary convention, not evidence that volatility
is uniquely identified. A negative increment or one below intrinsic
returns `qf_outside_bounds`, as does a price that cannot be bracketed
within the market pricer's supported domain. It does not replace bad quotes
with zero. The offending cell is identified, later cells in that column
are marked `strip_not_run`, and other strikes are still processed. Always
check the overall result and each cell status before using a strip.

This engine does not strip from sparse maturities without pre-interpolation,
generate conventions or seasoned schedules, repair an inconsistent quote
matrix, or guarantee arbitrage-free interpolation across strikes.

```sh
fpm run --profile release optionlet_stripper_demo
fpm test --profile release --target test_optionlet_stripper
# Optional fixture regeneration with QuantLib-Python 1.44:
python tools/make_optionlet_stripper_fixture.py
```

Direct fixtures compare 280 optionlet nodes with QuantLib 1.44. They include
normal/Black, negative and positive forwards, separate discounting, and both
fixed and automatic switch strikes. Independent regressions check constant
volatility recovery, a below-intrinsic quote that fails only the affected
strike column, and the zero-volatility boundary.
