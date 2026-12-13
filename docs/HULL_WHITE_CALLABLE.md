# Hull–White callable bond tree

A **targeted QuantLib 1.44 adaptation** of
[the callable-bond tree engine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/experimental/callablebonds/treecallablebondengine.cpp)
and Hull–White's curve-fitted trinomial lattice. See
[the QuantLib license notice](../licenses/quantlib-hw-callable.txt).
The native `pure` engine uses the same one-factor Gaussian short-rate
parameters as the [zero-coupon bond model](HULL_WHITE_BONDS.md).

The grid keeps all contractual event times, subdividing each interval
using the requested approximate total step count. Each layer matches the
OU factor's first two transition moments. Propagated state prices determine
the deterministic rate shift so their sum matches the next supplied
discount factor. The initial curve is log-linear in discount factors.
The engine then rolls both the callable bond and a straight bond through
the same tree. At each call event the issuer caps continuation value at
the strike; cash scheduled that day is added afterward. This explicitly
means the holder gets that day's coupon in addition to the stated call
payment.

## Interfaces

- `hw_tree_cashflows` accepts times and supplied discount factors, plus a
  strictly increasing list of event times. Each event has unconditional
  cash and either a nonnegative call cap or a negative sentinel for no
  call. Merge colliding events into one row; put principal in final cash,
  and do not put a call cap at maturity. Price units match the input cash
  units.
- `hw_callable_bond` builds events from a regular Treasury-style
  fixed-rate schedule and explicit future call dates, using the existing
  dated Treasury curve. Clean call prices receive accrued interest for
  off-coupon calls. For dirty calls, supply the actual cap exclusive of
  separately scheduled cash on that date. Output prices are dirty per
  100 face. The curve is anchored on settlement, with settlement-date
  coupons excluded. No exercise before or on settlement.
- Both return callable value, straight value, maximum absolute curve
  fit error over the grid, step count, largest layer and status.
- Optionality is for the issuer only, on supplied dates. The input
  `spread` is a fixed continuously compounded discount shift applied
  in rollback without refitting the base tree. See
  [OAS inversion](HULL_WHITE_OAS.md).

The native implementation does not snap calls to nearby coupons and does
not widen its state grid for pathological short steps as some QuantLib
grids do. It retains exact supplied event dates, rejects excessively
large trees, and preserves nonnegative transition weights. No calendar,
notice lag, put rights, or rate-model calibration is inferred. Results
for callable bonds are discretized; compare more than one step count
before treating a price as converged. Zero volatility rolls back a
deterministic path.

## Run and verify

From `qf-fixedincome`:

```text
fpm run --profile release hw_callable_bonds < fixtures/hw_callable_bonds.txt
```

First give a case count. Per case give
`a sigma approximate_steps spread curve_count event_count`, then
`curve_time discount_factor` rows starting at time zero, then
`event_time cash call_cap` rows. Times are year fractions and the spread is
a decimal. The date wrapper uses Actual/365F and unadjusted bond dates.

`python tools/check_hw_callable.py --exe PATH` replays 96 synthetic
QuantLib 1.44 comparisons on matched event grids: straight bonds, coupon
date and off-coupon calls, multiple calls, two tree sizes and three
curves including negative rates. The largest matched-tree price gap
was below 2e−13 per 100 face. Independent direct-discount checks agree for
the straight bonds; native tests also check a single-call zero-coupon
bond against its analytic decomposition and a deterministic off-coupon
clean call. QuantLib is a test dependency only.
