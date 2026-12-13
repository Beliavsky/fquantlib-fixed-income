# Fixed-income coverage and boundaries

This package is a native Fortran selection of QuantLib methods, not a
replacement for all of QuantLib. The equity package remains an unchanged
dependency, with no reverse dependency.

| Area | Verified now | Not supplied by this checkpoint |
|---|---|---|
| Nominal bonds | Regular fixed cash flows, clean/dirty, yields and yield risk; Treasury auction comparison | odd stubs, exchange calendars, inflation-indexed and floating-rate schedules |
| SOFR floating-rate notes | Bullet redemption, compounded coupons with lookback, shift and lockout, accrued interest, clean and dirty prices, continuous z-spread and spread DV01 | Amortizing principal, ex-coupon, credit/default valuation |
| Credit-risky bonds | Explicit survival curve and midpoint recovery, separate coupon/principal/recovery PV | CDS calibration, conditional forward settlement, issuer-specific default laws |
| Bond forwards | Single regular bullet, clean/dirty forward prices, coupon income and signed NPV | Ex-coupon periods, maturity redemption delivery, futures delivery baskets |
| Treasury analytics | Bill/bond bootstrap with log-linear discounts, held-out z-spreads | Automatic trade-date rolls, quote-bump risk |
| Overnight rates | ACT/360 compounded SOFR coupons, explicit-schedule OIS and single-curve bootstrap; single-coupon lookback, observation shift, and lockout; seasoned OIS swap valuation; separate discount curve in valuation | Automatic calendars, two-curve bootstrap, realized portfolio P&L |
| SOFR futures | SR1/SR3 explicit-date pricing, historical settlement arithmetic, short futures/long OIS curve with holdouts | Model-implied convexity adjustments and market quote feeds |
| Callable bonds | Hull–White and Black–Karasinski trees, explicit issuer calls, continuous OAS | Put rights, notice-period adjustment, automatic call schedules |
| European rates options | Hull–White and G2++ bond options and physical single-curve swaptions; plain/shifted CIR bond options; Black/Bachelier European swaptions with dual curves and par-yield or collateralized cash conventions | Multi-curve short-rate model swaptions |
| Bermudan swaptions | Hull–White and Black–Karasinski trees for aligned co-terminal physical exercise | Notice periods, multi-curve or two-factor trees |
| Caps and floors | Hull–White analytic cap/floor and G2++ optionlet extension; explicit known fixings; Black and Bachelier market-vol cap, floor and collar strips with payment lags; optionlet stripping from nested term quotes and separate ATM fit | Sparse-term interpolation, automatic fixing schedules |
| Calibration | Hull–White and G2++ weighted swaption-premium fits with rank and holdouts | Model selection and calibration on live panels |
| CMS coupons | Linear TSR swaption-smile replication, explicit rate bounds, caps and floors; normal and shifted-lognormal CMS spreads | Joint smile and correlation calibration, smile cube calibration, automatic bound strategies |

The native SOFR scenario extension reprices signed OIS and futures portfolios under parallel, bucket, and twist shocks.
