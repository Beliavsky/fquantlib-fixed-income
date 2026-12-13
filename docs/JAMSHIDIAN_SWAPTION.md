# Hull–White European swaptions

A **targeted QuantLib 1.44 port** of
[JamshidianSwaptionEngine](https://github.com/lballabio/QuantLib/blob/v1.44/ql/pricingengines/swaption/jamshidianswaptionengine.cpp).
See [the license notice](../licenses/quantlib-jamshidian.txt).

The pure solver takes a constant-notional vanilla swap in a single
discount/projection curve, a European physical exercise date, and a swap
start at or after exercise. Fixed coupons must be nonnegative cash
amounts. There is no floating margin, separate projection curve, cash
annuity settlement, or early exercise. The schedule and time basis
are supplied by the caller; all times are measured from the curve anchor.

In the swap-start forward measure, all coupon bond price ratios are
monotone in one Gaussian factor. The code solves for the common state at
which the fixed leg plus principal has unit value per unit of notional.
Payer swaptions are a weighted sum of bond puts; receiver swaptions
are a weighted sum of calls. Forward-start contracts use the **deferred
bond-option** formula, not the immediate-delivery formula. At zero
volatility or exercise time the result is the discounted underlying's
intrinsic value. The result also includes the payer swap PV (payer–receiver
parity) and the common root residual.

## Run

From `qf-fixedincome`:

```text
fpm run --profile release hw_swaptions < fixtures/hw_swaptions.txt
```

First line is the number of cases. Each case starts with
`a sigma exercise start df_start nominal side n_payments`
(1 payer, −1 receiver). Then each payment row is
`pay_time df_pay coupon_cash`. Do not include principal in
`coupon_cash`; the engine adds notional to the final coupon internally.
Outputs are in the supplied notional currency units.

## Verification

`python tools/check_hw_swaption.py --exe PATH` runs 288 comparisons on
flat positive, flat negative, and nonflat curves, with immediate and
forward-starting swaps. The largest discrepancy against QuantLib 1.44
was 8.2e−7 per 100 face; independent one-dimensional Gaussian integration
of the full swap payoff agreed to better than 2e−13. A negative-rate
forward-start case in the native tests has payer 0.506489145575 and
receiver 8.199757662824 per 100. QuantLib and SciPy are reference
dependencies only.
