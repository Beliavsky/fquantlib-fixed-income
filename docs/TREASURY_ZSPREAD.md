# Treasury-relative z-spreads

A **targeted QuantLib adaptation** of
[BondFunctions::zSpread](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/bond/bondfunctions.cpp)
for continuous compounding on an Actual/365F Treasury discount curve.
See the [QuantLib notice](../licenses/quantlib-treasury-zspread.txt).
This is a static spread for fixed cash flows, not an option-adjusted spread.

Bootstrap the curve on the training bills and Treasury bonds, then leave
it unchanged. To price a separate bond at spread `z`, replace each base
discount factor `D(t)` with `D(t) exp(−z t)` and sum the fixed cash flows.
Here `t` is measured from the common settlement anchor. Solve for the
spread that matches the bond's observed **dirty** price; the regular coupon
constructor adds accrued to a supplied clean quote. A positive spread
means the observed price is below the unshifted curve price. It is not
generally equal to a difference of two yields to maturity, nor is it
a pure credit spread.

The native API `treasury_zspread(curve, quote)` returns the spread as a
decimal rate, base/target/fitted dirty price, residual, spread duration
and positive spread DV01. `treasury_spread_dirty(curve, quote, spread)`
prices fixed cash flows for a specified spread. Both are pure elemental.
Spread DV01 is the first-order loss per 100 face for a one-basis-point
increase in **spread**, holding the base curve fixed; it is not a quote
bump/rebootstrap or key-rate DV01. Quotes outside curve support or with a
different settlement anchor are rejected; no extrapolation or maturity
adjustment is added. The solve is bracketed in `z*t_last` between −100
and 100.

## Run

```text
fpm run --profile release treasury_curve < fixtures/treasury_zspread.txt
```

The first quote rows are the [same training rows as before](TREASURY_CURVE.md).
Among the subsequent query rows, include a date as before or a holdout:

```text
zspread dated_date maturity annual_coupon clean_price
```

A `zspread` output row contains maturity, spread (decimal and basis points),
base dirty, target dirty, fitted dirty, signed price residual, spread
duration, spread DV01, and status. Invalid query rows return nonzero status
and NaN where no result can be calculated. Holdout rows never enter the
fit. In the synthetic fixture, a 2052 bond's dirty price of 60.4715 versus
92.0779 on the base curve gives +275 basis points.

## Verification

`python tools/check_treasury_zspread.py --exe PATH` fixes a synthetic curve
on 10 training instruments and prices six non-pillar coupon-bond maturities
at five injected spreads each. Those 30 held-out quotes recovered the
injected spreads and agreed with QuantLib 1.44 to less than 2e−14 in decimal
spread; price residuals were below 4e−13 per 100. Spread duration and DV01
were checked against analytical cash-flow sums, and the native suite also
checks a central spread bump, unsupported dates, and mismatched settlement.
No market quotes or live calibration are assumed.
