# Compounded SOFR floating-rate notes

`qf_sofr_frn::price_sofr_frn` adapts the two valuation passes in
[QuantLib 1.44 DiscountingBondEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/bond/discountingbondengine.cpp)
to a bullet note with explicit compounded overnight coupons. The
reference instrument is a generic QuantLib bond holding overnight
coupons, not an Ibor FloatingRateBond.

Supply a positive face amount, redemption per 100 face, and a
contiguous set of ACT/360 periods with strictly increasing payment
dates. Principal is paid on the last coupon payment date. Each
`sofr_frn_coupon` carries a payment date, gearing, simple additive
spread (decimal), and an observation schedule built using
[qf_ois](SOFR_OBSERVATIONS.md). Supply ACT/360 SOFR fixings that were
actually available by the as-of date and separate projection and
discount curves as needed. No missing past fixing is forecast.

- **NPV** is currency at the discount curve reference date and
  respects the supplied reference-day inclusion flag.
- **Settlement value** is currency at the settlement date. It always
  excludes payments on or before settlement. **Dirty price** is
  settlement value per 100 face; **clean** is dirty minus accrued
  coupon interest per 100.
- Accrued interest comes from the next unpaid coupon, capped at its
  accrual end even when payment is later. Partial unshifted accrual
  truncates the last weight to settlement. Under observation shift,
  each started row keeps its full shifted weight for rate averaging,
  but cash accrues only to settlement on the contractual ACT/360
  clock. The optional `through_day` argument to
  `observed_overnight_coupon` is also available independently.
- `has_price` is false on or after redemption settlement, even if
  the earlier curve reference still includes those payments. No
  amortizing principal, ex-coupon entitlement, rounding, or credit
  model is included. This is not a discount-margin calculator.

```sh
fpm test test_sofr_frn --profile release
fpm run sofr_frn_demo --profile release
```

`tools/make_sofr_frn_fixture.py` produces 168 direct QuantLib 1.44
comparisons across different fixing cutoffs and settlement lags,
nonbusiness settlements, payment lag, lookback, observation shift,
lockout, gearing and spread. The checked-in test also independently
constructs a one-coupon note with 102 redemption per 100 and published
June 2019 SOFR rates, pricing a settlement inside the July 4 week.

The demo holds curves and evaluation date fixed and moves only settlement
from July 10 to July 11, the first payment date. On the synthetic $100m
note, reference NPV stays $100,070,835.31, while the dirty price changes
from 100.070835305 to 100.016664870. On July 10, accrued interest includes
the fully accrued but unpaid first coupon, not an extra day of the next
coupon. The July 11 settlement instead excludes the first payment.
This is QuantLib's next-payment-date accrued convention, not an issuer
record-date or ex-coupon rule.
