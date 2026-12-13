# Two-way conventional CDS spread and clean upfront conversion

**Targeted QuantLib 1.44 adaptation.** This uses the flat credit curve and
zero-value solve from
[CreditDefaultSwap::impliedHazardRate and conventionalSpread](https://github.com/lballabio/QuantLib/blob/v1.44/ql/instruments/creditdefaultswap.cpp#L311-L386)
with the [ISDA pricing engine](ISDA_CDS.md). The price/settlement conventions
follow the [ISDA standard converter specification](https://cdsmodel.com/assets/cds-model/docs/ISDA%20Standard%20CDS%20Contract%20Converter%20Specification%20-%20Sept%204%2C%202009.pdf#page=3).
This does not yet reconstruct the historical SOFR discount curve or validate
against the historical USD grids. It is distinct from the multi-pillar
[midpoint credit bootstrap](CDS_CURVE.md).

In `qf_cds_conversion`, call `convert_isda_cds_quote` with one of:

- `cds_from_spread`: the input is a decimal annual conventional spread.
  Find one nonnegative hazard that makes a CDS paying that spread have
  zero clean upfront. Reprice with the supplied contractual coupon to get
  clean upfront and settlement.
- `cds_from_upfront`: the input is the signed clean upfront fraction of
  notional, positive when the buyer pays. Fit one nonnegative hazard at
  the contractual coupon and supplied upfront, then compute the fair
  running spread at zero clean upfront.

Provide explicit protection start, dates of accrual boundaries and
payments, the upfront/accrued settlement date, notional, coupon,
recovery, accrued year fraction, and discount curve. The discount
reference is the evaluation date. No roll or date adjustment is
inferred; cash settlement and the contractual accrued rebate are on the
same supplied date. The solver reuses QuantLib-compatible ISDA pricing
(Taylor, half-day bias, piecewise accrual), not the optional exact
integration mode. It accepts zero conventional spread and zero
contractual coupon, and uses a bounded residual per unit of notional
rather than a step proportional to the running quote.

`clean_price=100*(1-clean_upfront)`. All cash outputs are stated for the
buyer. `accrued_premium` is the positive rebate, and buyer-paid
`settlement_cash=clean_amount-accrued_premium`. A negative result is
paid by the seller. A small positive clean upfront can therefore still
have negative settlement cash. Do not replace clean upfront with total
cash divided by face.

A zero-hazard endpoint is valid. A target outside the ending hazards of
the numerical bracket (zero to an integrated flat hazard of 39 over the
last accrual or payment horizon) is not clipped, and the converter
does not search for negative hazards. For a valid upfront input without
a fitted hazard, clean price and settlement arithmetic remain available,
while hazard and conventional spread remain NaN; check `status` before
using fitted results. The bracket is a computational bound, not a rule
about permissible market quotes.

## Reproduce

From `qf-fixedincome`:

```sh
fpm test test_cds_conversion --profile release
fpm run cds_conversion_demo --profile release
```

The fixture has 108 QuantLib 1.44 reference instruments, each tested in
both directions, including seasoning, accrual rebate, two coupons,
negative rates, varying recovery and signed upfronts. The generator
`python tools/make_cds_conversion_fixture.py` checks both pinned inverse
methods. It uses fixed-hazard fair spread for the tighter numerical
oracle because QuantLib's default conventional-spread solve has a
coarser stopping tolerance. Python is not needed for FPM tests.
The independent sign-changing case fits 2% hazard to 120.423780 bp:
$4,988.70 clean amount minus $8,611.11 accrued implies −$3,622.41 cash.
