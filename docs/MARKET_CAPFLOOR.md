# Caps and floors from quoted volatilities

Targeted QuantLib 1.44
[BlackCapFloorEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/capfloor/blackcapfloorengine.cpp)
and [BachelierCapFloorEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/capfloor/bacheliercapfloorengine.cpp)
adaptation. Separate from the existing analytic Hull–White and G2++ caps and floors.

`qf_market_capfloor::price_market_optionlet` prices a caplet (`qf_call`) or
floorlet (`qf_put`). Supply explicit fixing/payment dates, nonnegative
notional, accrual year fraction, positive gearing, coupon spread, index
forward and volatility expiry year fraction. The forward excludes spread and
gearing. It may be estimated separately from the discount curve; the optionlet
discounts on its actual payment date, including payment lag. The index strike
is `(coupon_strike - spread)/gearing`, and the option scale is
`notional * accrual * gearing * payment_discount`.

- **Shifted Black:** volatility and shift are decimals (0.25 is 25% volatility).
  It requires positive shifted forward and nonnegative shifted index strike
  for unfixed optionlets. Zero shift gives ordinary Black.
- **Bachelier:** normal volatility is in absolute rate units per square root
  year (50 bp is 0.005), with no shift. Rates and strikes may be negative.
- Fixings on or before the discount reference date need a supplied realized
  fixing in `index_rate` and `fixed=.true.`. They have no forward delta or
  vega. Unlike applying a Black formula at zero dispersion, discounting
  a fixed cash payoff does not require a positive displaced rate.
  Payments on or before the reference date are omitted, as in the upstream
  engine. This API does not silently forecast today's missing fixing.
- Forward delta is the derivative of PV with respect to the raw index
  forward with discount factors held fixed. QuantLib reports a normalized
  optionlet delta excluding discounted accrual, so multiply its delta by
  that factor for comparison. At zero volatility and exactly at the money,
  the API reports the midpoint forward delta and right-sided vega.
  Vega is per 1.0 volatility unit, not per percent or basis point.
- `price_market_capfloor` accepts optionlet-specific strikes and vols.
  Optional floor arrays make a long-cap/short-floor collar, with possibly
  distinct vols for the two strikes. Its total vega is a bump to both sides
  in parallel, and the collar row does not report a single standard deviation.
  An invalid row returns its input index and no partial strip value.

This is a pricing engine, not an optionlet-volatility stripper, index fixing
calendar, or model for the exact distribution of compounded overnight rates.

```sh
fpm run --profile release market_capfloor_demo
fpm test --profile release --target test_market_capfloor
# Optional fixture regeneration with QuantLib-Python 1.44:
python tools/make_market_capfloor_fixture.py
```

Direct reference tests cover 33 five-optionlet caps, floors and collars
with positive/negative forwards, separate forecast and discount curves,
known fixings, spread, gearing, and payment lag. Independent tests cover
caplet–floorlet parity, bumped vegas, a known negative fixing unpriceable
as an unfixed Black input, a same-day payment, and rejected curve
extrapolation. Everything is synthetic.
