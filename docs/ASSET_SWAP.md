# Par and market asset swaps

Targeted adaptation of [QuantLib 1.44 AssetSwap](https://github.com/lballabio/QuantLib/blob/v1.44/ql/instruments/assetswap.cpp)
and its cash-flow discounting workflow, for ordinary full-term fixed-rate
bullet bonds redeeming at par.

`qf_asset_swap` uses `treasury_asset_swap_bond` for a regular
`qf_treasury_bond`, or `make_asset_swap_bond` for explicit remaining
payment dates and amounts per $100 face. The final cash flow includes
principal. A bond coupon paid on the swap start date is not in the
asset-swap cash flows. The input clean price and accrued interest both
refer to that start date, which may be the discount-curve reference
date or a future settlement date.

- `price_asset_swap`: supplied annual simple coupon rates before spread.
- `price_term_asset_swap`: project simple annual term rates from explicit
  index value dates, maturity dates and index year fractions, using a
  separate term forecast curve. The coupon accrual and index fractions
  need not be equal, for example when an index period extends past a stub.
- `price_overnight_asset_swap`: project fully forecast, compounded overnight
  coupons via an `ois_schedule` and a separate overnight forecast curve.

Coupon accrual dates and payment dates are explicit. Both forecast wrappers
require a shared reference date with the supplied payment discount curve.
This version does not generate schedules or fixings, handle already-started
deals/ex-coupon or early/mismatched redemption, or model funding and repo.

## Cash-flow conventions

For **receive float / pay the bond leg**, a par swap uses full face as
floating notional and includes a start exchange of
`face * (dirty_price / 100 − 1)` on the floating side. It returns face at
maturity. A market swap instead sets its floating notional (including
the terminal exchange) to `face * dirty_price / 100` and has no start
exchange. Reverse perspective changes signed PVs and floating spread PV01,
not fair spread or fair clean price.

The result includes signed leg PVs, start and terminal exchange PVs,
floating spread PV01 in currency per bp, fair spread as a decimal annual
rate (100 bp = 0.01), fair clean price per 100, dirty price and floating
notional. The fair clean price holds the running spread fixed. Passing
`include_reference_flows=.false.` excludes the par exchange only if it is
on the curve reference date; in that case par fair clean is undefined
(NaN). A different `npv_day` just rebases the PVs without changing contract
or cutoff dates.

## Comparison

For a two-coupon bond bought at 97.20 on a coupon date with payments
2.50 and 102.50 per 100, using forecast rates 3.20% and 3.80% and payment
discount factors 0.980 and 0.956:

| Measure | Spread |
|---|---:|
| Cash bond yield minus comparable par swap rate | 447.214544 bp |
| Par asset-swap fair spread | 439.628099 bp |
| Market asset-swap fair spread | 449.269972 bp |

These are different quantities; none represents locked net carry or a
predicted trading profit. A separate regression with a forward start and
1.20 points of accrued interest catches omission of the par start exchange
and erroneous use of clean price to scale market floating notional.

```sh
fpm test test_asset_swap --profile release
fpm run asset_swap_demo --profile release
```

The fixture compares 128 dated QuantLib 1.44 swaps with term and overnight
projection, both conventions and directions, negative rates, premium and
discount prices, same-day and forward settlement, and alternative NPV
dates. Regenerate using `python tools/make_asset_swap_fixture.py`.
See `licenses/quantlib-asset-swap.txt` for attribution and terms.
