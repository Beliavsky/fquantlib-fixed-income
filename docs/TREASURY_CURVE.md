# Bootstrapping a Treasury discount curve

A **targeted QuantLib adaptation** of
[PiecewiseYieldCurve](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/yield/piecewiseyieldcurve.hpp)
with discount/log-linear interpolation and
[bond helpers](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/yield/bondhelpers.hpp).
See the [QuantLib notice](../licenses/quantlib-treasury-curve.txt).
The code uses native Fortran records and the existing Brent solver.

## Conventions

The anchor is the **common settlement date**, not a trade date or an
inferred T+1 date. Quotes must come from the same observation and use that
settlement. Supply prices per 100. Bills are single payments of 100 at
maturity, with either a price or an annualized bank-discount quote on a
360-day basis. For a bank-discount quote `d`, the price is
`100*(1-d*days/360)`. Do not pass investment yields or coupon-equivalent
yields into the bank-discount converter.

Coupon-bond inputs are clean prices. The
[regular Treasury bond module](TREASURY_BONDS.md) supplies accrued interest
and future unadjusted cash flows. The curve fits dirty prices. Flows on
settlement are excluded. The bond-to-yield quoting convention is not used in
the discount-curve fit. No stubs, holiday adjustment, automatic
settlement, TIPS, or floating-rate notes are inferred by the Treasury
constructors. The Fortran generic quote constructor also accepts explicit,
strictly ordered future cash-flow dates and nonnegative amounts.

## Algorithm

Sort by final cash-flow date without changing quote order in the output.
Starting with a discount factor of one on settlement, solve one log discount
factor per unique maturity to match that instrument's dirty price. Intermediate
discount factors are log-linear in actual elapsed days, and output zero rates
are continuously compounded on Actual/365F. Every input is repriced on the
finished curve. Fitted discount factors stay positive; rising segments are
reported, not automatically clipped, since negative forwards are possible.

The fit rejects duplicate maturities, mixed settlement dates, missing
quotes, and infeasible targets (for example, a dirty price smaller than the
PV of its already-fixed coupons). The report names the problematic original
input row and returns no partial curve on failure. It does not smooth,
average duplicate quotes, or repair stale quotes. No extrapolation is
provided. The zero rate at the anchor is undefined. This is a Treasury
curve, not a SOFR OIS discount curve.

## Run

```text
fpm run --profile release treasury_curve < fixtures/treasury_curve.txt
```

First row: `settlement quote_count query_count`. Quote forms:

```text
bill maturity price
discount maturity bank_discount_rate
bond dated_date maturity annual_coupon clean_price
```

Use YYYY-MM-DD dates and decimal rates. Query rows are ISO dates. CSV rows
contain fit status and maximum absolute price repricing error, pillar
discount factors, per-input dirty prices and residuals, and query discount
factors and zero rates. Dates in pillar rows are Gregorian ordinals.
The pure native module `qf_treasury_curve` also exposes the quote
For held-out bond queries, see [Treasury-relative z-spreads](TREASURY_ZSPREAD.md).
constructors, curve builder, and elemental evaluation routines.

## Verification

`python tools/check_treasury_curve.py --exe PATH` replays three synthetic
curves with 30 bill/bond quotes and 60 pillar/interior DF checks. The panels
include rising then falling discount factors and deliberately unsorted input.
The largest quote repricing miss was 5.7e−14 per 100, and discount factors
agreed with QuantLib 1.44 within 1.1e−14. QuantLib is a test dependency only.
These checks establish matching implementation conventions, not real-market
curve quality or out-of-sample pricing accuracy.
