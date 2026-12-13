# qf-fixedincome

qf-fixedincome is a native Fortran library for valuing bonds, interest-rate
derivatives, and credit instruments. It provides tools to construct yield
and credit curves from market quotes, calibrate interest-rate models, and
measure how prices change with yields, spreads, and market scenarios. An
OpenAI dot wrote the code.

The project brings selected [QuantLib](https://github.com/lballabio/quantlib) functionality to Fortran, with
documented numerical methods, example programs, and reference comparisons.
It is a numerical library rather than an API-compatible port of QuantLib.
It builds with the Fortran Package Manager (FPM) and uses the companion
`[qf-equity](https://github.com/Beliavsky/fquantlib-equity)` package for shared dates, numerical solvers, and pricing primitives.

## Features and guides

See [Core QuantLib coverage and limits](docs/CORE_QUANTLIB_PORTS.md) for the
scope of the implemented ports. Detailed guides cover:

- [Regular Treasury bond pricing and yield risk](docs/TREASURY_BONDS.md)
- [Treasury discount curve bootstrap](docs/TREASURY_CURVE.md)
- [Nelson–Siegel and Svensson clean-price Treasury curves](docs/TREASURY_FIT.md)
- [Exponential-spline fitted Treasury discount curves](docs/EXPONENTIAL_SPLINES.md)
- [Z-spreads for bonds outside the curve fit](docs/TREASURY_ZSPREAD.md)
- [Single-bond forwards](docs/BOND_FORWARD.md)
- [Par and market asset swaps](docs/ASSET_SWAP.md)
- [Credit-default swaps using the midpoint engine](docs/MIDPOINT_CDS.md)
- [ISDA CDS pricing on explicit curves](docs/ISDA_CDS.md)
- [ISDA CDS conventional spread and upfront conversion](docs/CDS_CONVERSION.md)
- [Official USD SOFR CDS historical grid replay](docs/ISDA_SOFR_GRID.md)
- [Bootstrapping survival curves from CDS quotes](docs/CDS_CURVE.md)
- [ISDA piecewise credit curve from mixed CDS quotes](docs/ISDA_CDS_CURVE.md)
- [Risky bond valuation with survival and recovery](docs/RISKY_BOND.md)
- [Hull–White zero-coupon bond options](docs/HULL_WHITE_BONDS.md)
- [Hull–White callable-bond tree](docs/HULL_WHITE_CALLABLE.md)
- [Callable-bond option-adjusted spreads](docs/HULL_WHITE_OAS.md)
- [Hull–White Jamshidian European swaptions](docs/JAMSHIDIAN_SWAPTION.md)
- [Finite-difference Hull–White European and Bermudan swaptions](docs/FD_HW_SWAPTION.md)
- [Piecewise Gaussian short-rate European swaptions](docs/GSR_SWAPTION.md)
- [GSR volatility calibration by swaption expiry](docs/GSR_VOL_CALIBRATION.md)
- [Gaussian1d GSR Bermudan swaption pricing](docs/GSR_BERMUDAN_SWAPTION.md)
- [Dual-curve GSR swaptions](docs/GSR_DUAL_CURVE_SWAPTION.md)
- [Dual-curve GSR volatility calibration](docs/GSR_DUAL_CALIBRATION.md)
- [Single-expiry Markov-functional caplet smile](docs/MF_CAPLET.md)
- [Contiguous Markov-functional caplet calibration](docs/MF_CURVE.md)
- [Co-terminal Markov-functional swaption calibration](docs/MF_SWAPTION.md)
- [Smile-calibrated co-terminal Bermudan swaptions](docs/MF_BERMUDAN.md)
- [G2++ bond options and European swaptions](docs/G2_RATES.md)
- [Finite-difference G2++ European and Bermudan swaptions](docs/FD_G2_SWAPTION.md)
- [Hull–White swaption calibration](docs/HULL_WHITE_CALIBRATION.md)
- [Black–Karasinski swaption premium calibration](docs/BK_CALIBRATION.md)
- [Analytic Hull–White and G2++ caps and floors](docs/ANALYTIC_CAPFLOOR.md)
- [Market-volatility Black and Bachelier caps and floors](docs/MARKET_CAPFLOOR.md)
- [Stripping optionlet vols from term quotes](docs/OPTIONLET_STRIPPING.md)
- [Fitting a separate ATM cap quote curve](docs/OPTIONLET_ATM.md)
- [Linear TSR constant-maturity swap coupons](docs/CMS_TSR.md)
- [Correlated constant-maturity swap spreads](docs/CMS_SPREAD.md)
- [Black–Karasinski callable bonds and OAS](docs/BLACK_KARASINSKI_TREE.md)
- [CIR discount bonds and bond options](docs/CIR_RATES.md)
- [Compounded SOFR coupons and OIS bootstrap](docs/SOFR_OIS.md)
- [Overnight-versus-term basis swaps and term curve bootstrap](docs/RATE_BASIS.md)
- [SOFR lookback, observation shift and lockout](docs/SOFR_OBSERVATIONS.md)
- [Valuation of already-started SOFR swaps](docs/SEASONED_SOFR_OIS.md)
- [Compounded SOFR floating-rate notes](docs/SOFR_FRN.md)
- [Clean-price z-spreads for SOFR floaters](docs/SOFR_FRN_ZSPREAD.md)
- [Black and Bachelier European swaptions](docs/MARKET_SWAPTION.md)
- [Quote-spread and sparse SABR swaption volatility cubes](docs/SWAPTION_CUBES.md)
- [Hull–White and Black–Karasinski Bermudan swaptions](docs/BERMUDAN_SWAPTION.md)
- [G2++ calibration and holdout checks](docs/G2_CALIBRATION.md)
- [One- and three-month SOFR futures and curve helpers](docs/SOFR_FUTURES.md)
- [Combined SOFR futures and OIS curve](docs/COMBINED_SOFR_CURVE.md)
- [SOFR OIS and futures portfolio scenarios](docs/SOFR_SCENARIOS.md)
- [Fixed-income coverage and limits](docs/FIXED_INCOME_COVERAGE.md)

The only dependency is the parent `qf-equity` FPM package, supplied in the
combined source ZIP. It provides dates, numerical solvers, and pricing
primitives. No dependency points in the reverse direction. QuantLib,
SciPy, and mpmath are not required to build or run the Fortran packages;
the fixed-income reference scripts use QuantLib and mpmath for comparisons.

From the combined archive's root:

```text
cd qf-fixedincome
fpm build --profile release
fpm test --profile release
fpm run --profile release treasury_bonds < fixtures/treasury_bonds.txt
fpm run --profile release treasury_curve < fixtures/treasury_zspread.txt
```

Keep this directory under the equity root when using the bundled manifest,
which uses the local path `..`. The equity-only archive omits this
directory altogether. The existing equity build/test commands continue to
run from the root, with or without the subdirectory present.

If you move a Treasury program from v0.207, its Fortran module and API
names are unchanged. To run it with FPM, change into `qf-fixedincome`
first; the Treasury programs, tests, fixtures, verification scripts, and
per-port license notices moved together. This checkpoint changes packaging,
not pricing formulas.
