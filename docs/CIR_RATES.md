# CIR discount bonds and European bond options

A **targeted QuantLib 1.44 port** of
[CoxIngersollRoss](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/coxingersollross.cpp)
and the analytic bond-option pricing in
[ExtendedCoxIngersollRoss](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/extendedcoxingersollross.cpp).
See [license and attribution](../licenses/quantlib-cir-rates.txt).

`cir_zero_bond` prices the unshifted affine unit discount bond conditional
on a supplied nonnegative short rate or, by default, today's initial rate.
Parameters are initial rate, long-run mean `theta`, mean reversion
`kappa`, and square-root volatility `sigma`. A state may reach zero
in the Feller-violating region; those parameters are supported within the
numerical envelope and are not silently projected onto the Feller region.

`cir_bond_option` prices European calls and puts with delivery on exercise.
The two noncentral chi-square tails are evaluated by the existing equity
package's Poisson–gamma mixture. It prices the out-of-the-money side and
uses parity for the other to reduce cancellation. If both market discount
factors are supplied, the same CIR factor is shifted deterministically
to fit them; unlike the unshifted factor, the resulting total short rate
is not guaranteed nonnegative. Sigma zero takes a deterministic discount
and option limit. Optional market discounts are taken as inputs, not
estimated by a calibration.

The current option envelope allows maturities through 200 years and
noncentral-gamma shape plus Poisson mean through 200,000. Extreme
noncentrality (e.g., very small nonzero volatility or expiry) is
explicitly rejected rather than replaced by an unrequested approximation.
The model does not infer a rate curve, a payment lag, or early exercise.

## Run

From `qf-fixedincome`:

```text
fpm run --profile release cir_rates_demo < fixtures/cir_rates.txt
```

After a case count, each case is
`r0 theta kappa sigma side expiry maturity strike mode`.
Side is +1 for call and −1 for put. Mode 0 uses the model's own
discount factors; mode 1 reads a second line of supplied expiry and
maturity discounts. Prices and strikes are per unit face.

Verification: `tools/check_cir_rates.py --exe PATH` compares 96
QuantLib 1.44 cases (plain and shifted) and 180 SciPy noncentral-chi-square
cases including Feller violations and deterministic date limits.
Maximum absolute price differences were 6.37e−13 against QuantLib and
2.45e−15 against SciPy, per unit face. QuantLib and SciPy are verification
dependencies only.
