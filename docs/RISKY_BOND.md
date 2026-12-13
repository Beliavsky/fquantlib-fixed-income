# Risky bonds with default and recovery

`qf_risky_bond::price_risky_bond` is a targeted adaptation of
[QuantLib 1.44 RiskyBondEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/bond/riskybondengine.cpp).
It accepts explicit coupon cash amounts and a constant-face bullet
redemption (per 100 face) on the last payment date. The caller supplies
settlement, recovery as a fraction of face, a discount curve, and a
log-linear survival curve with the same reference date. Survival nodes
must start at one, be strictly positive and nonincreasing. Interpolation
is piecewise flat hazard, without extrapolation. Supply market-implied
risk-neutral survival probabilities for valuation, not historical default
frequencies. Use `bond_survival_probability` to inspect the curve.

Each coupon and redemption is discounted after multiplying by survival
to payment. Recovery of face on each coupon interval is weighted by
the decrease in survival probability across the interval, then
discounted at its calendar-day midpoint (integer days, rounded down).
Risk begins at the later of issue/accrual start and reference for recovery
intervals. Enter explicit zero-cash coupon rows to define recovery
intervals for a zero-coupon note. Neither calibration nor exact
continuous recovery integration is part of the pricer.

Valuation-date NPV and settlement value are separate. Like QuantLib,
settlement includes only coupons, principal and the recovery intervals
associated with payments strictly after settlement, then divides by
the settlement discount factor. It **does not** rebase survival to
settlement or truncate the recovery interval containing settlement.
Use this for QuantLib parity, not a survival-conditional forward
transaction. Dirty and clean are price per 100 face; optional
`accrued_cash` is a caller-supplied currency amount for the contract,
zero by default. No actual default events, ex-coupon rules, or
amortization are handled. A nontrading settlement at or after
maturity has `has_price=.false.` with zero settlement value,
even if the earlier reference-date NPV is nonzero.

```sh
fpm test test_risky_bond --profile release
fpm run risky_bond_demo --profile release
```

The fixture generator compares 162 QuantLib 1.44 prices and independently
adds up coupon, redemption and recovery components. It varies settlement,
including settlement on a coupon date, as well as issue date, rates,
recovery and flat or piecewise hazard. Exact undiscounted recovery and
the no-default limit are checked separately. The demo shows the midpoint
approximation alongside an independent continuous-recovery formula for
constant rates and hazard.
