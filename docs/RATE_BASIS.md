# Overnight-versus-term basis swaps

Targeted adaptation of QuantLib 1.44's
[`OvernightIborBasisSwapRateHelper`](https://github.com/lballabio/QuantLib/blob/v1.44/ql/experimental/termstructures/basisswapratehelpers.cpp)
and log-linear discount-factor curve bootstrap. This is a generic
term-index projection workflow, not a reproduction of a benchmark
administrator's Term SOFR calculation.

## Interface

`qf_rate_basis` uses three curves with the same reference date:

- An overnight forecast curve for fully projected, compounded overnight cash
  flows (no lookback, lag of fixings, or lockout).
- A separate payment discount curve, passed explicitly. To use the same
  supplied SOFR curve for overnight projection and discounting, pass it
  in both positions. The fitted term forecast factors are not discount
  factors for cash flows.
- A term forecast curve, calibrated with `bootstrap_term_basis_curve` or
  supplied to `price_rate_basis_swap`.

`make_basis_swap_terms` accepts an existing `ois_schedule` for the overnight
leg and explicit term accrual boundaries, term payment dates, index value dates
and maturity dates, coupon accrual fractions and index year fractions. The
term fixing and the coupon can have different lengths. Both legs share the
contract start and maturity, but their payment frequencies and lags can
differ. Supply schedules and holidays from the relevant contracts;
this first version is for fully forecast swaps, not partly fixed or
seasoned swaps. There are no initial or final notional exchanges.

The quote pillar is the latest contractual maturity, payment or term fixing
endpoint. This can be later than both final payments. Supply futures or
deposit-derived short-end term factors via the optional `initial_curve`
if desired, and pass basis swaps in strictly increasing pillar order, after
any initial curve nodes. The solver returns a log-linear term forecast curve
with no extrapolation beyond its last pillar. It validates all calibration
quotes against the completed curve, returns the failed quote index on error,
and does not expose a partially calibrated curve. Log factors are bracketed
within ±39, a numerical bound rather than a market convention.

## Basis signs and units

NPV is receive term / pay overnight, per unit of notional. A positive
`basis_on_overnight` raises the amount paid; a positive `basis_on_term`
raises the amount received. Both spread inputs are decimal annual rates
(50 bp = 0.005), applied simply to the selected coupon leg, not compounded
daily. The pricer reports both par spreads and both discounted accrual sums.
Those par spreads are **not generally sign reversals**. The same PV difference
is divided by a different spread annuity.

In the independent 180-day fixture, overnight pays once and term pays twice.
The fair basis is +52.087656 bp on overnight or −51.770371 bp on term.
Using term forecast factors as payment discount factors instead creates
about +$5.24 of NPV per $1 million notional at the correct overnight-spread quote.

## Verification

```sh
fpm test test_rate_basis --profile release
fpm run rate_basis_demo --profile release
```

The fixture generator (`python tools/make_rate_basis_fixture.py`, QuantLib
1.44) covers 72 dated curves and 288 pillars, including 36 where the fixing
end is later than both final payments. It also checks both conventions on
216 held-out swaps priced by QuantLib's discounting swap engine. The grids
include mixed quote sides, varying leg frequencies and payment lags,
holiday calendars, and negative rates. See
`licenses/quantlib-rate-basis.txt` for attribution and terms.
