# CMS spread coupon pricing

`qf_cms_spread::price_cms_spread` is a targeted Fortran adaptation of
[QuantLib 1.44 LognormalCmsSpreadPricer](https://github.com/lballabio/QuantLib/blob/v1.44/ql/experimental/coupons/lognormalcmsspreadpricer.cpp).
It handles one coupon on `W = g1*R1 + g2*R2`, with `g1 > 0`, `g2 < 0`
(e.g. 10-year CMS minus 2-year CMS). Positive outer gearing and spread
produce a coupon rate on which optional cap and floor strikes operate.
The price is accrued coupon rate times notional and payment discount.
This does not build schedules, calibrate correlation, price a callable
structured note, or construct a joint swaption smile.

Supply both convexity-adjusted CMS means under the coupon payment measure,
for example the adjusted index rates from two `price_cms_tsr` calls
with the same coupon payment date and discount curve. Carry the status
of both leg calls through before using their results. Do not pass raw
par swap rates if CMS convexity is material. Supply both annualized ATM
vols and the fixing time on that vol surface's clock. Rates and amounts
are decimals (e.g. 30 bp = 0.003); annualized normal vols are in rate
units per square-root year, shifted-lognormal vols in fractional units.
Supply an already-observed weighted spread as `fixing_rate`; this
bypasses the stochastic inputs. No historical fixing is inferred.

- **Normal:** a closed-form Bachelier spread with the exact specified
  correlation, including ±1; no endpoint clipping.
- **Shifted lognormal:** integrate the payoff on
  `g1*(R1+shift1) + g2*(R2+shift2)` at the shifted strike. Reuses the
  existing conditional spread quadrature on the two positive weighted
  means and total standard deviations (up to 6). Each displacement
  stays with its own leg regardless of strike sign. The zero shifted
  strike uses the exact exchange-option formula, and one- or zero-vol
  limits reduce to Black or intrinsic. The numerical error estimate
  includes integration and omitted-tail contributions in PV units.

The result reports the uncapped rate, caplet deduction, floorlet
addition, adjusted spread, final coupon rate and PV, and a status.
`qf_no_convergence` indicates a returned estimate did not meet the
quadrature tolerance. Only use `qf_ok` by default.

## Reproduction

```sh
fpm test test_cms_spread --profile release
fpm run cms_spread_demo --profile release
```

`tools/make_cms_spread_fixture.py` regenerates the checked-in fixture
using QuantLib 1.44 and an independent SciPy conditional integration with
the conditioning variable kept fixed even for negative strikes. The
ordinary comparisons cover both models, both option sides, positive and
negative strikes and correlations, two expiries, asymmetric weights,
and common nonzero shifts. An additional unequal-shift case documents a
difference from literal QuantLib 1.44 behavior: the upstream
negative-strike branch can use the first displacement with the second
leg (and vice versa). In this fixture the upstream computed floorlet
rate is negative, whereas the independent integral and this implementation
produce a positive floorlet rate and satisfy put–call parity. Do not
use the upstream result from that fixture as a target.

The demo uses synthetic inputs and shows why correlation sensitivity
changes sign across a collar. With 20× gearing, a 0% coupon floor,
a 20% cap, and $1,000 face, increasing correlation from 0.60 to 0.95
reduces the quarterly coupon PV at a 20 bp adjusted spread from $17.39
to $12.00, but increases it at 80 bp from $31.61 to $37.00.
