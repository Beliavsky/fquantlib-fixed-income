# Single-bond forwards

`qf_bond_forward::price_bond_forward` is a targeted Fortran adaptation of
[QuantLib 1.44 BondForward](https://github.com/lballabio/QuantLib/blob/v1.44/ql/instruments/bondforward.cpp)
and [Forward](https://github.com/lballabio/QuantLib/blob/v1.44/ql/instruments/forward.cpp).
The supported underlying is a regular semiannual fixed-rate bullet bond
with no ex-coupon period, constructed by `make_treasury_bond`. Supply the
actual spot settlement and forward delivery dates, without business-day
adjustment. Delivery must be strictly after settlement and before maturity.

Both input prices (the spot at settlement and the contractual delivery
strike) are dirty prices per 100 face. If the quote or delivery strike is
clean, add `treasury_accrual` on its respective date first. Positive signed
face is long; negative signed face is short. The outputs are clean and
dirty forward prices, delivery accrued, the seller's coupon PV, long NPV per
100 and signed currency NPV. Quote outputs do not depend on position size.

Let V be the curves' common valuation date, S the spot settlement and T
delivery. The coupon window is (S,T]: on delivery, the seller keeps the
coupon and delivery accrued is zero. On spot settlement the input spot is
already post-coupon. On all other dates delivery accrued is based on the
fraction of actual days elapsed in the regular coupon period.

```text
coupon PV = sum(coupon_per_100[i] * D_income(V, pay_date[i]), S < pay_date[i] <= T)
dirty forward = (spot_dirty * D_funding(V,S) - coupon PV) / D_funding(V,T)
clean forward = dirty forward - delivery_accrued
long NPV per 100 = spot_dirty * D_funding(V,S) - coupon PV - strike_dirty * D_funding(V,T)
currency NPV = long NPV per 100 * signed_face / 100
```

Optional income discount factors default to the funding curve. Pass both as
`ois_discount_curve` objects, which here are just dated log-linear discount
factor containers. For a curve bootstrapped with `bootstrap_treasury_curve`,
use `treasury_curve_nodes` and pass the resulting dates and factors to
`make_ois_curve`. The funding curve must cover settlement and delivery,
and the income curve must cover the included nonzero coupons. Curves with
different reference dates, trades outside their supported dates, and
nonpositive prepaid forward values are rejected. No caller inputs are
modified.

Unlike a literal port, the Fortran code discounts the settlement-date spot
to the common origin and deducts only per-100 coupon PV from that normalized
spot. QuantLib 1.44's matching reference cases use an evaluation date equal
to spot settlement with a bond face of 100. The independent test exercises
the intentional differences: with two days of spot settlement lag and one
$2.50 coupon per $100 face before delivery, the example has 100.408163265306
dirty and 99.998327199732 clean; a long struck at 100 is worth $400 on
$100,000 face. The same test also checks coupon-day settlement and delivery,
signed positions, and a separate income curve.

```sh
fpm run --profile release bond_forward_demo
fpm test --profile release --target test_bond_forward
# Optional, with QuantLib-Python 1.44:
python tools/make_bond_forward_fixture.py
```

The checked-in fixtures cover 168 QuantLib prices with three coupons,
positive and negative rates, independent funding and income curves, dates
on and between coupon dates, and long and short strikes. This is a
single-security forward pricer, not a Treasury futures model. It does not
select a cheapest-to-deliver bond, model daily margining, or handle ex-coupon,
stub, floating or amortizing debt.
