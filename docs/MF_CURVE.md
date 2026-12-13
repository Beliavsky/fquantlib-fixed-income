# Contiguous Markov-functional caplet calibration

This targeted adaptation of QuantLib 1.44's
[MarkovFunctional backward numeraire calibration](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/markovfunctional.cpp)
fits several successive caplet smiles within one term-structure model.
It specializes the general fitting routine to a single curve and a
contiguous schedule. Fixing and accrual start coincide and each period pays
at the next reset, or at the terminal date for the last period.

`make_mf_caplet_curve(times,smiles,kappa[,grid_points])` takes one
[smooth caplet smile](MF_CAPLET.md) per period and one more time than smiles.
Times are increasing model years from valuation; the first is positive.
Each smile's payment discount factor must agree with the next smile's
implied reset discount factor. Pass constant Gaussian mean reversion
`kappa`, which controls serial dependence. The constant OU volatility
scale cancels in the standardized transition; smile parameters fix each
rate marginal. Currently supports up to 24 periods and an odd grid size
of 201–4001 (default 1601).

Under the last payment forward measure, the terminal reciprocal numeraire
is one. For each earlier reset, roll the next reciprocal numeraire back
using the OU transition. That conditional expectation is the payment bond
in terminal units. It weights the standardized Gaussian marginal when
matching market digital probabilities at the reset. Inverting the
smile against this weighted probability gives the reset rate, and the new
reciprocal numeraire is the payment weight times `1+accrual*rate`.
Independent, unweighted quantile maps at every date would miss the
change of measure at earlier resets.

- `mf_curve_status`: check before using a fitted model.
- `mf_curve_rate(model,index,z)`: reset rate at state `z` in [-9,9].
- `mf_curve_bond(model,index,maturity,z)`: conditional discount bond between
  grid dates; indices are one-based and the final payment date has index
  `size(times)`.
- `mf_curve_price(model,index,side,strike)`: caplet/floorlet PV per unit notional
  integrated on the fitted state grid, not a direct lookup of the input smile.
- `mf_curve_discount(model,index[,implied])`: input discount by default,
  or independently integrated model discount if `implied=.true.`.

The Gaussian integration uses piecewise-linear tabulation and constant
extrapolation beyond the state grid; use a finer mesh to check convergence.
The constructor checks for material numerical drift rather than silently
renormalizing all fitted bonds. The fit uses shifted Black-mixture smiles;
discrete quoted-premium smiles remain supported by the single-expiry module,
not by this continuous grid fit. Gapped schedules, stochastic basis,
swaption calibration, and early exercise are not part of this release.

```sh
fpm test test_mf_curve --profile release
fpm run mf_curve_demo --profile release
```

`tools/make_mf_curve_fixture.py` regenerates reference prices and conditional
bonds from actual QuantLib Python 1.44 models. The separate
`tools/check_mf_curve_two_dates.py` uses a closed-form Gaussian tilt for a
two-reset case. The Fortran tests require neither Python nor QuantLib.
