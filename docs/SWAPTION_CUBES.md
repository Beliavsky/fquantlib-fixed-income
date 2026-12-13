# Swaption volatility cubes

Two targeted QuantLib 1.44 ports in `qf_swaption_cube`:

- [InterpolatedSwaptionVolatilityCube](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/volatility/swaption/interpolatedswaptionvolatilitycube.cpp):
  separate ATM and smile grids, bilinear ATM and spread interpolation in
  expiry and tenor, and linear interpolation between strike offsets.
  Supports normal and shifted-Black quoting. The ATM grid may be denser.
- [SabrSwaptionVolatilityCube](https://github.com/lballabio/QuantLib/blob/v1.44/ql/termstructures/volatility/swaption/sabrswaptionvolatilitycube.hpp):
  sparse shifted-Black smiles with fixed beta. It fits alpha, nu and rho at
  each quoted expiry/tenor, interpolates those parameters and the node
  forward bilinearly, and evaluates the shifted Hagan formula. It reuses
  qf-equity's native fixed-beta solver. It does not implement QuantLib's
  dense ATM recalibration, normal SABR, date/calendar machinery, or
  forward construction from swap indexes.

Build quote grids with `make_swaption_vol_cube`. All axes are strictly
increasing. ATM and shift arrays are indexed (expiry, tenor), and
spread arrays (smile expiry, smile tenor, strike offset). Volatilities
are decimals, not percentage points; for instance, `0.007` is a normal
volatility of 70 bp per square-root year. Strike offsets are absolute
rate differences from the par swap rate, not percentage moneyness.
A nonzero quoted spread at offset zero is kept, rather than silently
moving the ATM quote. Negative total volatility on the union of the
ATM and smile grids is rejected.

`swaption_cube_vol(cube,expiry,tenor,forward,strike)` returns the ATM vol,
vol spread, shift, and final volatility. Unlike the date-based C++ interface,
the caller supplies the forwards and time conventions directly. Feed the
result to the existing market swaption pricer, using curve-consistent terms.

`make_swaption_sabr_cube(quotes,forwards,beta[,vega_weighted,error_limit])`
requires one forward for each smile node. A nonconvergent, rank-deficient,
or high-residual fit is not replaced silently: check the status and call
`swaption_sabr_bad_node` for the failed indices. Inspect
`swaption_sabr_node_error` on a successful fit. The default maximum
absolute nodal volatility error is `0.0005`. `swaption_sabr_vol`
returns the parameters, interpolated forward, shift, and volatility.
It may differ from the independent ATM quote off-grid because it does
not run a second ATM calibration.

Neither interface extrapolates beyond the quoted expiry/tenor/offset
range. Smoothness or exact repricing does not guarantee a butterfly- or
calendar-arbitrage-free cube. The built-in tests cover off-grid queries,
negative forwards under normal and shifted-Black models, invalid interior
inputs and poorly fit nodes. Python generators use QuantLib 1.44; Python
is not needed for the Fortran tests.
