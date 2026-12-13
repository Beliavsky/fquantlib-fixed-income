# Finite-difference Hull–White swaptions

Targeted Fortran adaptation of QuantLib 1.44's
[FdHullWhiteSwaptionEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/swaption/fdhullwhiteswaptionengine.cpp).
It covers physically settled, single-curve co-terminal swaps starting at
exercise, including negative fixed coupons and negative rates. Exercise
indices can skip payment dates. Payment lag, separate projection, cash
settlement and off-coupon exercise are not included.

`hw_fd_swaption(model,side,dates,discounts,accrual,exercise,strike[,space_steps,time_steps])`
returns a price per unit notional and status. Use the `hw_short_rate` type
from `qf_hw_bond` and `hw_payer`/`hw_receiver` from `qf_hw_swaption`.
Dates are increasing year fractions on the curve clock; the last date
is the last fixed payment. An accrual is supplied for each adjacent
date pair. At each selected exercise index the payoff is the positive
signed PV of the remaining swap. Discount factors may exceed one.
Each independent rollover uses the specified curve factors exactly at
payment and exercise dates; no intermediate forward differentiation
is needed. The optional space argument is an odd number of nodes;
the time argument sets the approximate total number of rollback steps.

This adaptation works under the last payment date's forward measure in a
centered Ornstein–Uhlenbeck state. The ratio of any conditional bond
to the terminal bond is exponential-affine; the common discount term
drops out of the backward PDE. The numerical method is a tridiagonal
Crank–Nicolson step with two implicit half-steps after each exercise
projection. Central differences fall back to one-sided drift when
necessary to preserve nonnegative off-diagonals. The grid extends eight
standard deviations at the last exercise. Zero volatility is evaluated
without a grid.

Run `fpm test test_fd_hw_swaption` for QuantLib benchmark comparison and
an independent Jamshidian cross-check of European cases with nonnegative
fixed coupons. `tools/make_fd_hw_swaption_fixture.py` regenerates the
benchmark file from QuantLib 1.44.

The negative-coupon, high-volatility fixture includes a rare European receiver
payoff. On that pair the QuantLib reference is intentionally not the accuracy
oracle: widening QuantLib's grid at fixed node count changes the tiny
premium materially. The independent Gaussian payoff integral (see
`tools/check_fd_hw_swaption_stress.py`) gives 0.001775983 per 100; the Fortran
PDE gives 0.001776432, while the pinned QuantLib grid gives 0.000660381.
The fixture retains those QuantLib quotes for reproducibility, but the
regression checks both sides against the independent integral instead.
