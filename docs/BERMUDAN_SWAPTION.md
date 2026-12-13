# Hull–White and Black–Karasinski Bermudan swaptions

Targeted QuantLib 1.44 TreeSwaptionEngine port for co-terminal,
physically settled Bermudan swaptions. The one-factor lattice fits
the input discount curve at every step. At exercise the fixed payer
receives the value of the remaining zero-spread swap or continues holding
the option. The receiver uses the opposite underlying payoff. Both engines
reuse the callable-bond lattice and require no QuantLib installation.

Use `hw_bermudan_swaption` or `bk_bermudan_swaption` from `qf_hw_callable`.
Supply the rate model, side (`qf_call` for the fixed payer, `qf_put` for
the receiver), term-structure times and factors, event times, fixed
coupons per unit notional, an aligned logical exercise mask and the
target step count. All times use the same consistent time clock. The
curve starts at time zero with discount one and covers the maturity.
Cash coupon entries are zero where no fixed cash is paid. Do not include
the synthetic unit of principal at maturity; the engine adds it.
The lattice accepts negative fixed coupons.

Input dates must already be aligned: each exercise starts on a floating
reset boundary, the fixed coupons included in the remaining swap have
not started at that point, and the floating leg has no spread, payment
lag, or gaps. A fixed coupon paid on an exercise date belongs to the
preceding period and is excluded from the newly exercised swap. Every
exercise starts the remaining portion of the same swap, with one
common maturity. The final event cannot be an exercise. No date
snapping, notice periods, stub inference, separate forecasting curve,
or par-yield cash settlement is provided. Black–Karasinski requires
strictly decreasing discounts; use Hull–White for negative forward rates.

```text
cd qf-fixedincome
fpm run --profile release hw_bermudan_demo
fpm test test_hw_bermudan --profile release
```

The fixture contains 96 Hull–White and 32 Black–Karasinski cases, each
compared with QuantLib on a matching time grid both with one exercise
and with multiple exercises. The test also checks a deterministic
discounted-payoff limit and a 750-step tree against the analytic
Hull–White Jamshidian engine. Matched-grid agreement does not imply
convergence for every contract; refine the time grid for a new case.
