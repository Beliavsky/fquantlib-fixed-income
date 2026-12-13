# European Black and Bachelier swaptions

Targeted port of QuantLib 1.44's BlackSwaptionEngine and BachelierSwaptionEngine.
This is a quoted-volatility pricing benchmark, distinct from the Hull–White and
G2++ short-rate models. QuantLib is not required by the Fortran code.

Build `swaption_terms` once using `make_swaption_terms`. Give each leg's coupon
accrual fractions and discount factors to payment, plus undiscounted forward
coupon rates from the floating index's projection curve. Supply the contractual
floating spread separately, even when zero. The engine computes the unspread
par forward and reduces the contractual strike by spread times the floating
annuity divided by the fixed annuity, matching QuantLib's quote convention.

Physical and collateralized cash-price settlement use the discounted fixed
annuity. For par-yield cash settlement, additionally supply all of `cash_time`
(the cumulative fixed-leg discounting times from swap start to payment),
`cash_start_discount` (the curve discount to swap start), and
`cash_frequency` (the fixed coupon frequency for the par-yield compounding).
Use times and reference periods consistent with the intended day count;
the reference comparison covers regular Actual/365 Fixed annual legs. The
older QuantLib settlement-date cash-annuity convention is not included.

`market_swaption(terms, side, strike, t, vol, model [, shift])` returns the NPV
per unit notional, forward delta and vega with the annuity held fixed, and
the actual forward, adjusted strike, spread correction and annuity used.
Payers use `qf_call` and receivers `qf_put`. Time to expiry `t` uses the vol
quote's year fraction. `swaption_normal` volatility is in decimal rate
points per square-root year (e.g. 80 bp is 0.008); `swaption_black` is
dimensionless (e.g. 25% is 0.25). The optional decimal-rate displacement
only applies to Black. Negative rates are allowed under Bachelier and
shifted Black if the shifted forward is positive and strike nonnegative.
`market_swaption_iv` inverts the same convention, with no inferred change
of displacement, curve or settlement. A zero shifted strike has no
volatility sensitivity and does not identify an implied volatility.

Only European exercise on a fully forecast underlying vanilla swap is in
scope. Supply the relevant quote for each expiry and tenor; this port
does not interpolate a volatility cube or construct index/swap schedules.

Run `fpm test test_market_swaption --profile release` from `qf-fixedincome`.
The fixture contains 432 synthetic QuantLib cases with separate projection
and discount curves, both sides and quote models, three settlement
conventions, negative rates, and nonzero floating spread. Regenerate it
with `tools/make_market_swaption_fixture.py` and QuantLib 1.44.
