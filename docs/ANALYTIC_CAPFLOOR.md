# Analytic cap and floor optionlets

A **targeted QuantLib Hull–White port** of
[AnalyticCapFloorEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/capfloor/analyticcapfloorengine.cpp),
plus a **qf-fixedincome G2++ extension** using the same bond-option
identity. See the [license](../licenses/quantlib-analytic-capfloor.txt).
The QuantLib engine accepts a one-factor affine model; the G2++ route
was checked against separately summed QuantLib G2 bond options, not
passed off as a direct cap engine comparison.

The pure elemental `analytic_optionlet` handles each floating-rate
period on a supplied single curve. A caplet is a scaled put on a
zero-coupon bond and a floorlet is a scaled call. The multiplier is
nominal × gearing × (1 + strike × accrual). The nonpositive-multiplier
case is evaluated directly because the fixing is above the strike
throughout the model's support. Sum individual optionlets for caps or
floors, and subtract the floor strip for a collar. The reported
`linear_pv` is the signed PV of receive-floating/pay-strike using
the caplet-minus-floorlet convention: positive when the fixing is
above strike. It equals caplet value minus floorlet value at the
same strike.

Inputs separate the accrual fraction from the model time clock.
Future rate fixing is modeled at the accrual start, with payment at
accrual end (matching the analytic QuantLib convention); no
separate payment lag or floating spread is inferred. For an already
known fixing, pass the realized rate to `known_rate_optionlet`.
Use a common curve for projection and discounting. Negative rates
and signed strikes are supported.

## Run

From `qf-fixedincome`:

```text
fpm run --profile release analytic_capfloor < fixtures/analytic_capfloor.txt
```

After a count, each case gives `model side strike reset payment accrual nominal
gearing df_reset df_payment`. Model is `hw`, `g2`, or `fixed`;
side +1 is cap and −1 floor. The next row contains `a sigma`,
`a sigma b eta rho`, or the realized fixing, respectively.

`tools/check_analytic_capfloor.py --exe PATH` verifies 72 Hull–White
cap/floor strips against QuantLib's analytic engine and 72 G2 strips
against direct QuantLib bond-option sums. The 2,112 constituent
optionlets include negative-rate and nonflat curves, with maximum
strip error below 8e−14 per 100 notional.
