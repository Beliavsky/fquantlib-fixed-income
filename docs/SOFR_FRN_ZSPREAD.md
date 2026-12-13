# Clean-price z-spreads for SOFR floating-rate notes

`qf_sofr_frn::solve_sofr_frn_zspread` adapts QuantLib's bond cash-flow
[z-spread inversion](https://github.com/lballabio/QuantLib/blob/v1.44/ql/cashflows/cashflows.cpp)
to the explicit SOFR floater coupons in [SOFR_FRN.md](SOFR_FRN.md).
Select a settlement date and provide its quoted **clean price per 100
face**. Accrued interest is calculated using the unchanged coupon
forecast and added to the quote to form a dirty-price target.

With dates later than settlement, each coupon and the bullet redemption
are frozen once. The solver discounts each by
`D(payment)/D(settlement) * exp(-z*ACT365F(settlement,payment))`;
only the discount factors depend on the trial spread. It neither
re-forecasts coupons nor requires fixings for already excluded flows.
Values are returned as decimal spread, fitted clean and dirty prices,
accrued interest, spread duration (years), and spread DV01 (currency,
positive as a first-order price loss per +1 bp). Spread DV01 is not a
projection-curve shift, a contractual coupon spread change, or a full
market quote risk calculation.

The default continuous-rate bracket is [−50%, +50%]. Supply
`bracket=[low,high]` to narrow it or specify other bounds up to ±500%.
A target outside it returns `qf_outside_bounds`; a nonpositive dirty
target or a negative included net cash flow returns `qf_invalid`.
Rejecting mixed-sign flows ensures a unique monotone inversion for the
supported notes. With no remaining payment the status is `qf_expired`.
Dates, known fixings, projection and pricing conventions are otherwise
the same as in the base FRN pricer. The z-spread is not the contractual
coupon margin or a money-market discount margin; it is a parallel,
continuously compounded spread to the specified discount curve.

```sh
fpm test test_sofr_frn_zspread --profile release
fpm run sofr_frn_zspread_demo --profile release
```

The reproducible fixture contains 144 direct QuantLib 1.44
`BondFunctions::zSpread` inversions, also checked by direct
exponential discounting. The comparison uses a QuantLib discount curve
on the same ACT/365F spread clock. Cases include negative spreads,
settlement on and away from a coupon date, lookback and observation
shift, different coupon spreads, and payments out to three years.
