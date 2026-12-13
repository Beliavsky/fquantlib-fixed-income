# Finite-difference G2++ swaptions

Targeted Fortran adaptation of QuantLib 1.44
[FdG2SwaptionEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/swaption/fdg2swaptionengine.cpp).
It uses a two-dimensional centered terminal-forward PDE and Craig–Sneyd
alternating-direction steps, rather than reproducing QuantLib's default
Hundsdorfer/mesher implementation. Correlation enters the mixed derivative
and the exponential-affine bond loadings. Calibrating the deterministic
shift explicitly at each time step is not required: the ratio of each
payment bond to the common terminal bond is centered using the supplied
initial discount curve and the factor covariance.

`g2_fd_swaption(model,side,dates,discounts,accrual,exercise,strike[,space_points,time_steps])`
uses the [Hull–White engine conventions](FD_HW_SWAPTION.md) for the co-terminal
single-curve schedule, strike, signed payoff, and return value. Supply
`g2_short_rate(a,sigma,b,eta,rho)` from `qf_g2_rates`. The number of space
points is per axis, not the total. Exercise is physical, at strictly increasing
indices of the coupon schedule, with no notice or payment lag. Set an odd
grid size and refine both space and time before relying on extreme tails.
This port covers negative rates, negative fixed coupons, and correlation
of either sign. Distinct mean reversions with exactly ±1 correlation are
outside scope. If either factor is inactive, or both mean reversions are
equal, it reduces to the equivalent one-factor PDE.

Run `fpm test test_fd_g2_swaption` for two-factor QuantLib cases, comparison
to the semi-analytic G2++ European prices and a one-factor limit. Regenerate
the fixtures with `tools/make_fd_g2_swaption_fixture.py` and QuantLib 1.44.
