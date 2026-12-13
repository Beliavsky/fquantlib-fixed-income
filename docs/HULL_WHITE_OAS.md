# Callable bond option-adjusted spread

Targeted adaptation of [QuantLib CallableBond::OAS](https://github.com/lballabio/QuantLib/blob/v1.44/ql/experimental/callablebonds/callablebond.cpp)
with continuous compounding on the model clock. See [license](../licenses/quantlib-hw-oas.txt).
The original discount curve and parameters are unchanged. The same
fitted lattice is reused, while each trial spread changes step discounting
and re-evaluates every issuer call decision during rollback.

- `hw_bond_oas` takes a quoted clean price of a regular dated bond and adds
  accrued interest to determine target dirty price.
- `hw_oas_cashflows` takes explicit flows and a **dirty** target in those
  cash-flow units. Exercise and coupon conventions match
  [the callable tree](HULL_WHITE_CALLABLE.md).
- The solver searches continuous spreads between −50% and +50% (decimal
  bounds −0.50 and +0.50). Invalid, unreachable, or numerically flat targets
  are flagged, not clipped. Effective spread duration and convexity use
  centered 1 bp OAS shifts with re-exercise and dirty-price normalization.
  These are not quote-bump risk measures.

```text
fpm run --profile release hw_callable_bonds -- --oas < fixtures/hw_oas.txt
```

Input matches the callable CLI except the fourth field is a dirty target
rather than a spread. Results include the continuous decimal spread, target
and fitted dirty prices, straight price at solved spread, residual,
duration, convexity, and number of rollbacks. A straight bond's OAS equals
its continuous z-spread when the curve and cash-flow basis match.

The 48 synthetic cases in `tools/check_hw_oas.py` matched QuantLib 1.44
within 1.85e−13 in decimal spread on matched grids. The date-wrapper tests
also check accrued interest explicitly. The model does not infer calls
from market prices, or make the result independent of rate volatility
or exercise-grid resolution.
