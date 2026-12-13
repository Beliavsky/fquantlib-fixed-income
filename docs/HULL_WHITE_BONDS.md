# Hull–White zero-coupon bond options

A targeted [QuantLib 1.44 HullWhite port](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/hullwhite.cpp).
See [copyright and license](../licenses/quantlib-hw-bond.txt).
This is the one-factor Gaussian short-rate model with constant mean
reversion `a` and annualized short-rate volatility `sigma`, fitted to
supplied initial discount factors. Negative rates and discount factors
above one are allowed. No swaption calibration is performed here.

For European exercise `t`, bond delivery/payment `s`, and maturity `u`
with `0 <= t <= s <= u`, the payoff is on the `s`-forward price of a
unit-face zero-coupon bond at exercise. The total log standard deviation
is `B(s,u) exp(-a*(s-t)) sigma sqrt((1-exp(-2*a*t))/(2*a))`, where
`B(s,u)=(1-exp(-a*(u-s)))/a`. The price uses the existing equity package's
Black formula on `P(0,u)` and `K P(0,s)`, with discount factor one.
The native factorized expression avoids subtracting nearly equal
exponentials; the `a=0` limit uses `u-s` and `sqrt(t)`. For delivery
at exercise, set `s=t`. Payoffs and prices are per unit face, not per 100.

- `hw_bond_option` accepts year fractions and supplied discount factors
  for delivery and maturity. Expiry today, zero volatility, zero strike,
  and maturity at delivery take the appropriate deterministic limits.
- `hw_dated_bond_option` evaluates a supplied Treasury curve at Gregorian
  ordinal dates, with Actual/365F. Valuation must equal the curve anchor.
  Dates outside the curve are not extrapolated.
- `hw_conditional_bond` returns the affine conditional discount bond
  from supplied initial discounts and state `r(t)-f(0,t)`, the short
  rate less today's instantaneous forward at `t`. This is not a centered
  OU shock. At `t=0`, pass zero state to reproduce the initial curve.

The interfaces are pure elemental. All stochastic Black calculations
use the parent's supported total-width range through 32.
An invalid model, date ordering, or unsupported discount gives a nonzero
status. Callable coupon bonds, swaptions, and multi-curve discounting
are outside this checkpoint.

## Run

From `qf-fixedincome`:

```text
fpm run --profile release hw_bond_options < fixtures/hw_bond_options.txt
```

The first line is the count; each row is
`a sigma exercise delivery maturity df_delivery df_maturity side strike`.
Side is 1 for call and −1 for put. Output is price, total standard deviation,
and status per row.

Verification: `python tools/check_hw_bond.py --exe PATH`, with QuantLib
1.44 and SciPy used only as test references. 486 immediate-delivery cases
matched QuantLib to roundoff. Independent forward-measure Gaussian
quadrature and deterministic limits covered 984 cases, including deferred
delivery, nonflat and negative-rate curves, and zero or near-zero mean
reversion. The Python QuantLib wrapper exposes only the immediate-delivery
overload; the deferred tests are the independent quadrature comparisons.
