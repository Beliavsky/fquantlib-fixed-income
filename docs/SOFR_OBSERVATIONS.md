# Compounded SOFR observation conventions

A targeted adaptation of QuantLib 1.44
[`OvernightIndexedCoupon`](https://github.com/lballabio/QuantLib/blob/v1.44/ql/cashflows/overnightindexedcoupon.cpp)
and its [compounding pricer](https://github.com/lballabio/QuantLib/blob/v1.44/ql/cashflows/overnightindexedcouponpricer.cpp).
Attribution and terms are in `licenses/quantlib-ois.txt`.

For one regular or stub ACT/360 coupon, call
`qf_ois::make_ois_observation_schedule(start_day,end_day,business_days,lookback,lockout,observation_shift)`.
`business_days` must contain **every** open fixing date (no holidays)
from before the first needed observation to the interest end (or the
first open date after it), in date order. The library does not infer
closures. Both lookback and lockout are counts of fixing business days,
not calendar days. The end date is exclusive.

- Lookback chooses an earlier daily rate without moving the interest-day weights.
- With observation shift, use the earlier observation-period weights instead.
- With lockout, the last fixing before the lockout is reused for each
  locked row, keeping each row's separate compounding factor and weight.
- `ois_observation_rows` returns copies of interest bounds, effective
  fixing dates, original forecast deposit ends and weight days.

Pass the schedule to `observed_overnight_coupon(asof,schedule,fixing_dates,fixings[,curve])`.
Give dated, sorted, unique known rates, in decimals, available by the
valuation cutoff. Missing earlier fixings are rejected. A missing same-day
or future fixing is projected from its actual index deposit interval
using the supplied curve, including when the projected fixing is repeated
during lockout. Fixings dated after `asof` are rejected. This API is
date-based, not a publication timestamp check; for an as-of replay, use
a fixing history appropriate to the publication cutoff. SOFR normally
publishes the next business day. No extrapolation is implied.

The result separates `growth` (compounded factor minus one), `rate`
(annualized over compounding weights), and `cash_per_notional` (rate
times contractual ACT/360 accrual). PV is cash times the separately
specified payment-date discount factor, applied by the caller. No
daily spread compounding, arithmetic averaging, partial accrued-interest
queries, or changes to the existing OIS swap or curve bootstrap paths
are included. The new path explicitly compounds each fixing, rather
than assuming an endpoint discount ratio also works with an unshifted
lookback or locked rows.

## Reproduce

```sh
fpm test test_ois_observations --profile release
fpm run ois_observations_demo --profile release
```

The checked-in fixture covers 80 QuantLib 1.44 cases (historical,
projected and mixed fixings, with both business and nonbusiness coupon
endpoints). Rebuild it using `tools/make_ois_observations_fixture.py`.
No Python or QuantLib is needed to build or run the Fortran package.

The historical example uses the July 4, 2019 closure and
[New York Fed SOFR from FRED](https://fred.stlouisfed.org/data/SOFR).
The no-lookback amount matches the [ARRC worked example](https://www.newyorkfed.org/medialibrary/Microsites/arrc/files/2020/ARRC-Syndicated-Loan-Conventions-Technical-Appendices.pdf#page=13).
Other rows are independently calculated alternatives on the same window,
not figures quoted by ARRC:

| Lookback | Lockout | Shift | Rate-weight days | Cash on $100m |
|---:|---:|:---:|---:|---:|
| 0 | 0 | No | 8 | $56,400.74 |
| 5 | 0 | No | 8 | $53,955.37 |
| 5 | 0 | Yes | 7 | $54,453.91 |
| 5 | 2 | No | 8 | $53,844.19 |
| 5 | 2 | Yes | 7 | $53,818.82 |

All cases pay on eight interest days. In the shifted cases the
compounded growth is first annualized on seven observation days.
