# One- and three-month SOFR futures

Targeted QuantLib 1.44 OvernightIndexFuture and SofrFutureRateHelper port.
SR1 uses an arithmetic average of effective overnight fixings weighted by
calendar days. SR3 compounds the ACT/360 fixings and annualizes the total
interest; its projected part telescopes to a discount-factor ratio. There
is no Treasury-curve dependency.

- `make_sofr_future(kind,start,finish,fixing_dates,known,convexity)` takes
  Gregorian ordinal dates and explicit **inclusive start, exclusive end**.
  The date array holds consecutive *full* overnight value-date boundaries,
  from the fixing effective on or before start to the date at or after end.
  Include actual holidays via those boundaries. The contract accrues only
  the intersection with each overnight period. QuantLib's quarterly helper
  names the start month; CME's delivery month is the end month. This API
  does not infer either from a symbol.
- `known` is a prefix of decimal effective-date rates. The caller decides
  which fixings have actually been published at valuation; a same-day
  fixing can be supplied or left projected. A missing past effective-date
  fixing is an error, not guessed. No publication timestamps, vintage
  data, contract calendar or ticker mappings are inferred.
- `sofr_future_price` returns the annualized rate before adjustment and
  the unrounded IMM quote `100*(1-rate-convexity)`. A supplied +10 bp
  convexity adjustment subtracts 0.10 IMM points; it is an input, not a
  calibrated convexity model. Only fully fixed results have a
  `rounded_final`. It excludes convexity and rounds the realized rate
  to the exchange precision (0.001 IMM points for SR1 and 0.0001 for SR3),
  not to a trading tick. A historical reconstruction does not establish
  that the exchange used the same fixing vintage.
- `bootstrap_sofr_futures` consumes supplied *unrounded* model quotes
  or quoted IMM prices, never internally rounded finals. It calibrates
  one log-linear discount curve using any mixture of SR1 and SR3 helpers,
  including partially fixed ones. The solver sorts by pillar and rejects
  duplicate pillars or any strip it cannot reprice. Use the returned curve
  with `ois_df` and other existing OIS pricing routines; simultaneous
  calibration to OIS quotes and futures is not supplied here.
- An SR1 forecast needs discount factors through the **full next value date**
  of its last fixing, even when fewer days accrue inside the contract.
  This implementation uses that date as the pillar if it lies past the
  contract end; the QuantLib helper reports the contractual end as its
  pillar. Direct bootstrap comparisons use coinciding pillars. A separate
  checked test covers this holiday-end difference with a closed-form
  answer. SR3 retains the contractual end as its pillar.

## Reproduce the checks

```text
cd qf-fixedincome
fpm run --profile release sofr_futures_demo
fpm test test_sofr_futures --profile release
```

Overnight rates in `fixtures/sofr_fixings_historical.csv` are effective
dates from the [New York Fed series via FRED](https://fred.stlouisfed.org/data/SOFR).
October–December 2018 SR1 rounded reconstructions match the
[CME published finals](https://www.cmegroup.com/content/dam/cmegroup/education/files/hedging-repo-exposure-in-the-treasury-basis-web.pdf).
The 2019 June–September SR3 reconstruction rounds to 97.6718; it is not
compared with an exchange final. The [CME contract rule](https://www.cmegroup.com/rulebook/CME/IV/400/460.pdf)
specifies SR3 delivery month and rounding. Separately, 60 synthetic futures
prices and four mixed SR1/SR3 curve panels compare against QuantLib 1.44.
Use `tools/make_sofr_futures_fixture.py` with QuantLib 1.44 to regenerate
the bundled fixture; the Fortran tests do not require Python or network access.
