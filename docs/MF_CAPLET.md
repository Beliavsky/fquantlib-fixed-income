# Single-expiry Markov-functional caplet smile

This is a targeted, one-reset specialization of
[QuantLib 1.44 MarkovFunctional](https://github.com/lballabio/QuantLib/blob/v1.44/ql/models/shortrate/onefactormodels/markovfunctional.cpp),
not a port of the full multi-expiry model.

The single calibration caplet fixes at the start of its accrual period and
pays at the end. Under the payment-forward measure, its normalized digital
call price is `Pr(L > K)`. The state map inverts these digitals against the
standard Gaussian state distribution to recover `L(z)`. The reset-date
payment discount bond then follows as `1/(1 + accrual*L(z))`; negative rates
are allowed as long as this bond is positive. The expected rate under the
payment measure matches the supplied forward. This is a single-curve
construction: the implied initial reset discount is
`df_payment*(1+accrual*forward)`. It does not specify a path of discount curves
or a joint distribution of rates for other dates.

## Inputs

- `fit_mf_caplet_calls(forward,accrual,df,lower,upper,strikes,calls)` takes
  time-zero call PVs per unit notional and two caller-supplied support bounds.
  It joins the quotes by straight lines, with intrinsic value at the lower
  bound and zero at the upper. Convex, decreasing calls with slopes between
  minus one and zero after division by the annuity define a discrete
  distribution. The fit reproduces the supplied calls to roundoff and
  rejects an inconsistent butterfly or incompatible support rather than
  silently repairing it. The state map is a step function; wings are
  assumptions implied by the supplied support, not data.
- `make_mf_caplet_mixture(forward,accrual,df,shift,weights,forwards,stddev)`
  takes a smooth market smile represented by a mixture of shifted Black
  laws. The weights and component forwards must preserve the supplied
  forward; `stddev` is total volatility to expiry. This routine does not
  estimate mixture parameters.
- `mf_caplet_rate(model,z)` and `mf_caplet_bond(model,z)` return the reset
  rate and payment bond for finite states from -12 to 12. This is a
  standardized payment-measure state, not a short rate.
- `mf_caplet_price(model,side,strike)` returns caplet or floorlet PV per unit
  notional, with `qf_call` or `qf_put`. `mf_caplet_digital` returns the
  **undiscounted** probability of a strictly positive payoff. At an atom,
  strict put and call probabilities need not sum to one.
- Check `mf_caplet_status(model)` after construction.

No calibration across multiple dates, annuity-weighted swaption smile,
separate projection curve, fixing/payment lag, or early-exercise pricing
is included. QuantLib's full implementation builds a numeraire recursively;
this specialization eliminates the recursion using the single terminal bond.
Its premium-anchored discrete law is a native input convention and not a
replication of QuantLib's smile smoothing or extrapolation.

## Verification

The regression builds actual QuantLib 1.44 `MarkovFunctional` instances with a
single calibration expiry and `Gaussian1dCapFloorEngine`, comparing prices,
rates in five standardized states and the corresponding payment bond. It
uses shifted Black and nonflat shifted-lognormal mixture market smiles,
including negative forward rates. The comparison surface is a stripped
optionlet surface so displacement passes through to QuantLib's smile.

```sh
fpm test test_mf_caplet --profile release
fpm run mf_caplet_demo --profile release
```

The fixture generator is `tools/make_mf_caplet_fixture.py` and requires
QuantLib Python 1.44 only when regenerating references. The tests and
library are native Fortran.
