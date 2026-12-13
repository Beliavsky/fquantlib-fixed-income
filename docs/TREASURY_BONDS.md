# Regular fixed-rate Treasury notes and bonds

A **targeted QuantLib 1.44 port** of the regular fixed-rate cash-flow schedule,
accrued interest, price/yield conversion and yield-risk calculations, with a
separate **qf-equity extension** for Treasury auction pricing. See the
[QuantLib notice](../licenses/quantlib-treasury-bond.txt) and
[31 CFR Part 356, Appendix B, sections I and II](https://www.govinfo.gov/content/pkg/CFR-2025-title31-vol2/xhtml/CFR-2025-title31-vol2-part356.html).

## Inputs and outputs

Supply the dated date (start of interest accrual), maturity, actual settlement
date, and annual coupon as a decimal. The schedule runs backward from
maturity every six months with unadjusted dates. By default a month-end
maturity anchors all coupon dates at month-end; the Fortran constructor
allows that choice to be overridden. The dated date must be a coupon boundary
in this release. On a reopening, the dated date can precede today's settlement.

Coupon and redemption cash flows, prices, accrued interest and DV01 are per
100 face. The settlement-date cash flow is excluded. At a coupon date
accrual resets to zero; before and after it accrual is prorated by the
actual days in that particular coupon period. Clean price equals dirty price
minus accrued. Yield is nominal annual with semiannual compounding. The
risk measures differentiate dirty price with respect to this scalar yield:
modified duration is `-P'/P`, convexity is `P''/P`, and positive DV01 is
`-0.0001*P'`, approximately the price loss for a one-basis-point increase.
These are not discount-curve or key-rate DV01.

## Two explicitly named pricing conventions

Let `r` be the fraction of the first remaining coupon period and `j=0,1,...`
index payments starting at the next coupon. Let `y` be annual nominal yield.

- **1, `bond_compounded`**: discount with `(1+y/2)^(-r-j)`, matched against
  QuantLib using unadjusted semiannual cash flows and Actual/Actual (Bond).
- **2, `bond_treasury_auction`**: discount with
  `(1+r*y/2)^(-1)*(1+y/2)^(-j)`, using simple interest for the first fractional
  period as in the regular/reopened examples in Appendix B. Use this mode
  to reproduce those auction examples. The two modes agree on coupon dates.

This distinction matters even on a regular schedule. For Treasury's 9.50%
reopening at 9.54% yield, auction clean is 99.730918, versus 99.738573 under
fractional-period compounding. These are per 100 face and not market quotes.

## Run

```text
fpm run --profile release treasury_bonds < fixtures/treasury_bonds.txt
```

First row is the count. Each following row is:
`dated maturity settlement annual_coupon convention mode value`.
Write dates as YYYY-MM-DD. Use mode `yield` to supply a yield and return a
price, or `clean` to supply a clean price and solve for yield. Output is CSV
with clean, dirty, accrued, yield, duration, convexity, DV01 and status.
The pure Fortran API is `make_treasury_bond`, `treasury_cashflows`,
`treasury_price`, and `treasury_yield` in `qf_treasury_bond`. Pricing and
inversion support elemental calls. Invalid or unsupported input, matured
positions, and yields outside the supported search interval are reported;
a zero status means success. Supported interval is −100% through +1000%
annual nominal yield.

No odd stubs, payment-date business-day adjustments, settlement-calendar
generation, TIPS, FRNs, bills or curve construction in this checkpoint.
The API takes the settlement date rather than computing it from a trade
date. Nominal prices are computed without six-decimal auction rounding.

## Reproducible checks

Run `python tools/check_treasury_bonds.py --exe PATH` for 160 QuantLib 1.44
comparisons, 160 separate high-precision mpmath comparisons for auction-mode
prices and derivatives, and two published Treasury examples. The cases
include negative and zero yields, end-of-month dates, leap days, and
settlement the day before, on, and after coupon dates. QuantLib and mpmath
are verification dependencies only.
