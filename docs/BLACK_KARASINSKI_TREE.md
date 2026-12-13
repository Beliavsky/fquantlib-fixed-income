# Black–Karasinski callable bonds and OAS

A **targeted QuantLib port** of
[BlackKarasinski::tree](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/blackkarasinski.cpp),
reusing the existing [callable-bond rollback](HULL_WHITE_CALLABLE.md).
See [the license notice](../licenses/quantlib-bk-tree.txt).

The state is a Gaussian mean-reverting **log-rate factor**, and the
short rate is `exp(theta(t)+x)`. The engine solves a monotone
state-price equation for `theta` on each step so the tree reproduces
the input discount factor. The curve must have strictly decreasing
discount factors. A base curve with flat or negative forward rates
is rejected rather than adjusted; use the Gaussian Hull–White tree
for such curves. A signed OAS shift can still be applied in pricing
after the base model is fitted.

The second model parameter is volatility of the **log short rate**,
not the Hull–White short-rate volatility. The two models therefore
should not be compared by setting their numerical volatilities equal.
The cash-flow event rules, optional call, and model limitations from
the Hull–White tree remain the same. Fixed exercise prices and
unadjusted schedule conventions are needed. The OAS solver reuses the
fitted base tree, re-exercising at each candidate spread.

## Run

From `qf-fixedincome`:

```text
fpm run --profile release hw_callable_bonds -- --bk < fixtures/bk_callable_bonds.txt
fpm run --profile release hw_callable_bonds -- --bk-oas < fixtures/bk_oas.txt
```

These use the same time-grid file format as the Hull–White executable;
`--bk` reads a supplied spread and `--bk-oas` an observed dirty price.
The pure APIs are `bk_tree_cashflows`, `bk_callable_bond`, and
`bk_oas_cashflows` in `qf_hw_callable`. The dated wrapper applies the
same clean-call accrual convention as Hull–White.

The QuantLib checker scripts accept `--bk`. On 96 matched-tree cases,
the largest QuantLib price gap was 5.08e−9 per 100 face and the
straight price agreed with direct discounting within 3e−13.
Across 48 additional OAS cases the maximum spread difference was
1.15e−11 in decimal. All prices are synthetic reference comparisons.
