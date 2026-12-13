# Same-date SOFR portfolio scenarios

Native qf-fixedincome extension, not a new QuantLib port. It reuses the
QuantLib-derived SR1/SR3 and OIS pricing and the combined curve bootstrap.

`qf_sofr_scenarios::reprice_sofr_portfolio` fits the baseline and refits once
per scenario, not once per trade. Pass futures helper quotes in IMM points,
OIS helper rates and contractual fixed coupons as decimals, and one column of
rate shocks in basis points per scenario. The rows follow the order of the
supplied helpers, including any OIS helpers held out by the combined
bootstrap. Positive shocks raise rates and **lower** futures prices:
`IMM_shocked = IMM_base - 0.01 * futures_bp`. A held-out OIS quote changes
neither the fitted curve nor portfolio P&L. Use zero OIS shocks to hold
long-end quotes fixed, or zero OIS helpers for a futures-only curve.

Positive swap notional pays fixed; negative notional receives fixed. Positive
futures quantities are long. Positions and price multipliers must align
with the futures helper strip; a zero quantity means no position. Pass the
dollars-per-full-point multiplier for each contract (2,500 for standard CME
SR3). A long standard SR3 earns $25 for a one-bp decline in the implied rate.
The routine returns base swap PVs, per-trade and per-contract P&L, their
separate totals, and net P&L. A rejected scenario has no leg arrays and its
totals are NaN; the failure code and offending input index identify the
failing helper or trade when available. An invalid baseline leaves no base
PV or successful scenario. A large-forward flag warns of unusual fitted
segments without removing or bounding them. Use one nonzero shock row per
column to obtain quote-bump P&L buckets.

## Worked example

```sh
fpm run --profile release sofr_scenario_demo
python3 tools/check_sofr_scenarios.py
```

The demo uses the eight illustrative quarterly IMM prices in the
[CME SOFR swap hedging article](https://www.cmegroup.com/articles/2025/price-and-hedging-usd-sofr-interest-swaps-with-sofr-futures.html).
The model takes the first accrual date as the valuation date, calibrates one
curve with zero supplied futures convexity adjustments, uses quarterly
ACT/360 payments on accrual end dates, and keeps the exact par coupon fixed
at about 3.3303773% on a $100 million receive-fixed swap. The shocked marks
are our own calculated scenarios, not exchange quotes or CME claim figures.
The independent Python check bootstraps discount factors directly via
`D_i = D_(i-1) / (1 + r_i * 91/360)` at 45-digit precision. Fortran
regressions also test one-bp buckets, simultaneous futures/OIS shocks,
an OIS shock excluded by the overlap rule, a payer/receiver portfolio,
uncovered cash flows, and bad scenarios.

This is static, single-curve mark-to-market P&L, not a realized hedge
backtest. Trades must be fully forecast, with cash flow dates covered by the
curve. It does not advance time, generate schedules or fixings, compute rate
convexity, optimize the hedge, or model daily-margin funding and carry.
