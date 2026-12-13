# Fitted Treasury exponential splines

Targeted adaptation of QuantLib 1.44
[ExponentialSplinesFitting](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/yield/nonlinearfittingmethods.cpp#L23-L89).
Its discount factor is the sum of (c_jexp(-jkappa t)) for j = 1 through
the requested count. Coefficients sum to one, so the origin is normalized
even when some coefficients are negative. Negative short rates are allowed.

Use `fit_treasury_exponential_splines(ref,quotes,coefficient_count[,kappa,decay_range,horizon])`
in `qf_treasury_fit` with the existing clean-price quote constructor.
This port requires common settlement equal to the reference date and
2–9 terms. It fits weighted clean prices, taking accrued interest explicitly.
Define the constraint end with `horizon` (years); the default is the last
training cashflow. Discount factors are unavailable beyond it.
The resulting curve supports the existing discount, zero, instantaneous
forward, regular par and clean-price evaluation functions.

With a supplied decay, solve for coefficients by reorthogonalized QR.
Without a supplied decay, use a logarithmic scan and refine local minima of
the profiled clean-price objective. The default search range is 0.005–0.5;
pass `decay_range=[lower,upper]` to override it. The fit checks local
parameter rank and reports decay bounds. This avoids relying on a single
starting guess, but does not prove the global optimum outside the search
range. Rank deficiency and a low pricing error are distinct.

Before accepting an unconstrained least-squares coefficient set, certify
positivity over the requested horizon, not just at payment dates, using
subdivided polynomial Bernstein coefficients. A fit that cannot certify
positivity is rejected; the current solver does not optimize with inequality
constraints. This check ensures positive discount factors, not positive
instantaneous forwards. A common settlement and the normalized origin
are required for the conditional least-squares solve.

Run `fpm test test_exponential_spline` for four QuantLib fit panels
and the negative-extrapolation regression. Fixture regeneration uses the
upstream free-decay configuration. The fixed-decay solver is checked
independently by known coefficients.
