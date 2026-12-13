# Historical ISDA/S&P USD SOFR CDS grid replay

This is a validation checkpoint for the existing Fortran ISDA pricing and
flat-hazard quote conversion, not another pricing model or a change to the
existing API. It compares directly with published model outputs rather than
using QuantLib as the oracle.

Download both official ZIPs for June 21 and June 22, 2022, from the
[ISDA/S&P Global RFR test grids](https://www.cdsmodel.com/rfr-test-grids.html).
Keep their original names in a local directory. Neither the original data nor
a derived copy of the grids is distributed here. The preparation tool checks
the input ZIP hashes before opening the workbooks.

From the directory containing the fixed-income package's `fpm.toml`, install
`openpyxl` in your Python environment, then run:

```sh
python tools/prepare_isda_sofr_grids.py path/to/official/zips --output replay_data
fpm run isda_grid_replay --profile release < replay_data/isda_sofr_20220621.txt
fpm run isda_grid_replay --profile release < replay_data/isda_sofr_20220622.txt
```

Python is needed only for preparing the optional replay inputs; the Fortran
application checks all pricing and inverse conversion results. In PowerShell,
use `Get-Content replay_data/isda_sofr_20220621.txt | fpm run isda_grid_replay --profile release`
instead of input redirection.

## Conventions

The preparation script reconstructs each day's 19-pillar curve from the
workbook's locked par SOFR rates. It starts the OIS instruments at T+2,
uses annual ACT/360 fixed payments (single payment through one year) and
modified following, solves for log-linear discount factors, then extrapolates
the first forward rate back to the trade date and rebases. It checks all 19
OIS par equations before writing each input. This is a historical replay,
not a general SOFR calendar or market-data loader.

The CDS schedule uses quarterly unadjusted twentieths, NYM following for cash
payments and intermediate accrual dates, unadjusted inclusive maturity,
and protection step-in T+1 calendar day. Cash settlement is T+3 business days.
Accrued premium is independently calculated from step-in and the adjusted
previous coupon, not supplied by the grid to the pricer. The only NYM holiday
within the contract-schedule range in this replay is June 20, 2022. See the
[ISDA curve and contract specifications](https://www.cdsmodel.com/documentation.html)
and [NYM calendar and fee settings](https://www.cdsmodel.com/fee-computations.html).

## Results

Both grids have 7,164 cases with $10 million notionals, or 14,328 total.
Maximum absolute errors over the two days:

| Quantity | Max error |
|---|---:|
| Clean upfront as a fraction of notional | 4.10e-10 |
| Clean price per 100 | 4.10e-8 |
| Buyer-paid settlement cash | $0.00410 |
| Accrued premium | less than $0.000001 |
| Conventional spread inferred from published upfront | 0.00000485 bp |

The replay asserts a one-cent cash tolerance and checks the other residuals
separately. Omitting the June 20 NYM holiday (`--weekdays-only` for preparation)
intentionally fails the same replay: the previous accrual start shifts by a day
and cash on the June 21 grid misses by up to $1,395.13. This is not an error in
the SOFR quotes or the CDS root solve. The reference calendar matters even when
the valuation date itself is a business day.
