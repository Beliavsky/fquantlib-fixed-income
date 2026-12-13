# Already-started SOFR swaps

`qf_seasoned_ois::price_seasoned_ois` adapts the payment selection and
discounting conventions of [QuantLib 1.44 DiscountingSwapEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/swap/discountingswapengine.cpp)
to explicit fixed and compounded SOFR legs. It uses the observation schedules
from [SOFR coupon conventions](SOFR_OBSERVATIONS.md), including lookback,
observation shift and lockout. Each leg can have its own payment dates and
notionals. Supply fixed ACT fractions in `ois_fixed_payment` and per-coupon
gearing, additive spread and observation schedule in `ois_floating_payment`.
All rates are decimals. The spread is not compounded daily.

The function deliberately uses three distinct dates:

1. **As-of date**: determines which overnight fixings have to be supplied and
   which can be projected. The dated input history must reflect actual
   publication availability. A same-day fixing is used if supplied.
2. **Settlement cutoff**: excludes payments before this date, as well as on
   the cutoff date unless `include_settlement` is true. Excluded coupons do
   not need any fixings or projection. Fully accrued but unpaid coupons
   still count when their payment dates pass the filter.
3. **NPV date**: normalizes every included payment's discount factor as
   D(payment)/D(NPV date) from the supplied discount curve.

Keep projection and discount curves separate if desired. Missing historical
fixings are not forecast from today's curve. Positive notionals support
amortizing schedules, without principal exchanges. On success the result
contains gross fixed and floating PVs, signed net PV, discounted fixed
annuity in currency units, and per-payment amounts and PVs. Row counts
count repeated locked rows individually. Pay-fixed NPV is floating PV
minus fixed PV. `par_rate` is the fixed rate on remaining payments
that would give zero value; use it only when `has_par_rate` is true.
`fixed_rate_bp_pv` is the signed change for +1 bp in the contract's
fixed rate, **not** a market curve DV01. On error, ignore price and payment
outputs. `failed_payment` is minus the one-based fixed-leg index or plus
the floating-leg index (zero for a general input error).
No automatic calendars, initial-margin pricing, accrued-interest
statement, realized cash ledger, or portfolio P&L are supplied.

## Reproduction

```sh
fpm test test_seasoned_ois --profile release
fpm run seasoned_ois_demo --profile release
```

`tools/make_seasoned_ois_fixture.py` regenerates 96 pinned QuantLib 1.44
comparisons and checks them independently with 45-digit decimal arithmetic.
The test varies settlement, inclusion, NPV date, direction, fixed payment
lag and one projected forward; full fixture pricing is native Fortran.

The example uses July 2019 [published SOFR fixings](https://fred.stlouisfed.org/data/SOFR)
and synthetic discount/forward curves. A $100m pay-fixed swap has one
fully fixed but unpaid coupon with net PV −$1,718.16 and a second coupon
worth +$279.18. Dropping the first because it has finished accruing would
flip the sign of the −$1,438.98 total. The +$279.18 does correctly apply
when payments through July 11 are deliberately excluded. A +100 bp shock
to the sole unknown overnight fixing changes total PV by +$2,776.07
without changing the first coupon. This is a constructed swap, not a
historical traded quote.
