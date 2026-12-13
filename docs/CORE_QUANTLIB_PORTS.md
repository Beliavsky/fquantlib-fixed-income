# Core qf-fixedincome scope

This is a numerical Fortran library with selected QuantLib 1.44 model and
algorithm adaptations, not a translation of QuantLib's object hierarchy
or a substitute for its full product, calendar, market-data and risk APIs.

| Area | In the fixed-income package | Important boundary |
| --- | --- | --- |
| Cash bonds and discount curves | Regular fixed coupons, bills, SOFR floaters, clean/dirty and accrued, bond forwards, asset swaps, z-spreads; bootstrapped and Nelson–Siegel, Svensson and exponential-spline Treasury curves | No general ex-coupon/irregular bond framework; spline fit uses common settlement |
| Term rates and overnight | Compounded SOFR coupons and OIS; historic fixings, lookback, observation shift and lockout; SR1/SR3, mixed OIS/futures bootstrap; term/SOFR basis and forecast curve | Conventions and economic accrual dates are explicit; no live quotes; futures convexity is separate |
| Cap/floor and swaption market vols | Shifted Black and Bachelier; strip term quotes and separate ATM quotes; quote-spread and sparse fixed-beta SABR swaption cubes; CMS and two-index CMS spreads | Not all market convention combinations; no dense ATM SABR resynchronization or arbitrage claim |
| One-factor rates | Hull–White bond options, callable bonds and OAS, Jamshidian, cap/floor, tree and finite-difference Bermudans, calibration; Black–Karasinski tree and calibration; CIR bond/option analytics | Black–Karasinski needs positive forwards; physical Bermudan schedule limitations are explicit |
| Gaussian two-factor and smile models | G2++ analytics/quadrature, calibration and finite differences; GSR single and dual curve pricing and vol calibration; Markov-functional caplet and co-terminal swaption calibration and Bermudan exercise | Model-specific discount/forecast and cashflow simplifications; not all models support dual curves, delayed settlement or arbitrary exercise dates |
| Credit | Risky bonds and midpoint CDS; ISDA CDS, upfront/spread conversion, midpoint and ISDA survival bootstraps, official SOFR grid replay | No general credit portfolios, indices/tranches, or stochastic credit term-structure models |

Native extensions are identified separately in their module documentation.
The core pass leaves inflation, convertibles, portfolio credit, and full
interest-rate market-model simulation and calibration for separate projects.
This is not a completeness claim for every QuantLib fixed-income engine.

The combined source archive includes the unchanged qf-equity 0.208.0 root
package. The optional `qf-fixedincome` package may depend on that root;
there is no reverse dependency. Go to the nested directory to run
`fpm test --profile release` for fixed income. From the root run the same
command for equity only. Checked Linux builds can add
`--flag "-fcheck=all -ffpe-trap=invalid,zero,overflow"` under the debug profile.
Python fixture generators are optional. Pinned QuantLib fixtures and
independent checks are identified in the respective docs. Do not infer a
native Windows test from Linux verification.
