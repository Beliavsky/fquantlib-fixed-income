# Separate ATM cap-volatility curve

This is a targeted adaptation of QuantLib 1.44
[OptionletStripper2](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/volatility/optionlet/optionletstripper2.cpp)
and its [stripped optionlet adapter](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/volatility/optionlet/strippedoptionletadapter.cpp).
Start with a strike grid of per-fixing volatilities (for example, from
`strip_optionlet_vols`) and a separately quoted ATM cap curve.

`fit_atm_optionlet_surface` takes the live optionlet terms and discount curve,
increasing coupon strikes, a fixing-by-strike base-vol matrix, and ATM term
vols identified by the number of optionlets in each nested cap. It supports
shifted Black and normal quotes. The strike of each cap is its own projected
par coupon rate: discount- and accrual-weighted forwards, with gearing and
spread. Unlike the pinned QuantLib ATM helper, which uses the index's
forwarding curve for this computation and for valuation, this routine
uses the supplied payment discount curve. On matched single-curve inputs
the choices coincide.

Each cap's quoted vol determines a target premium. The calibration solves
for one additive volatility spread against the **original** strike smile
for each cap, with no negative adjusted vol and a maximum positive spread
of 0.10 in model vol units. It then inserts that cap's adjusted volatility
at its ATM strike in all covered fixing rows. The base-strike interpolation
is linear in volatility (not variance); it can extend linearly for that
calibration step. The returned adapter interpolates linearly in strike and
then time, in-domain only; it returns NaN outside the grid.
`atm_optionlet_nodes` gives the exact knots in an adjusted fixing row.

Both the original smile nodes and the separate ATM prices matter. Two
caps can have the same ATM strike and propose different volatilities for one
fixing. If so, or if an insertion conflicts with an original strike node,
the routine returns `atm_conflicting_node` with the quote, fixing row, and
both proposed values. Identical nodes within roundoff tolerance coalesce.
There is no partial surface on failure. Successful fits reprice all input
caps through the **assembled** surface and report their residuals. A
separate decreasing-call-price and discrete butterfly check flags problem
fixing rows without smoothing or claiming global no-arbitrage. It checks
only returned strike knots, not interpolated strikes or calendar spreads.

The implementation takes explicit schedules with strictly increasing live
fixing/payment dates and exact nested counts. It does not infer business-day
calendars, handle seasoned or mismatched schedules, or repair incompatible
quotes.

```sh
fpm run --profile release optionlet_atm_demo
fpm test --profile release --target test_optionlet_atm
# Optional: regenerate direct reference data with installed QuantLib C++ 1.44
c++ -std=c++17 tools/quantlib_optionlet_atm_reference.cpp -lQuantLib -o optionlet_atm_reference
./optionlet_atm_reference > fixtures/optionlet_atm.txt
```

Regressions compare direct upstream prices and adjusted strike grids for
12 ATM caps. Additional synthetic tests cover conflicting repeated strikes,
compatible coalescing, original knot preservation, final-surface repricing,
and a fit with decreasing call prices but a negative butterfly.
