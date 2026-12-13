! Coupon model adapted from QuantLib 1.44 LognormalCmsSpreadPricer.
! Copyright (C) 2014, 2015, 2018 Peter Caspers; see licenses/quantlib-cms-spread.txt.
module qf_cms_spread
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp, qf_ok, qf_invalid, qf_no_convergence, qf_call, qf_put
    use qf_bachelier, only: normal_price, normal_result
    use qf_futures_spread, only: futures_spread_market, futures_premium_style, &
        quadrature_futures_spread, quadrature_spread_result
    use qf_market_capfloor, only: capfloor_black, capfloor_normal
    implicit none
    private
    public :: capfloor_black, capfloor_normal, price_cms_spread
    type, public :: cms_spread_result
        real(dp) :: rate, pv, adjusted_spread, uncapped_rate, caplet_rate, floorlet_rate, pv_error_estimate
        integer :: status
    end type cms_spread_result
contains
    ! adjusted1/2 are payment-measure CMS means: e.g. price_cms_tsr(...)%adjusted_index_rate.
    ! W = g1*R1+g2*R2, and cap/floor are strikes on gearing*W+spread.
    ! For a known fixing pass the observed W (all model inputs then ignored).
    pure elemental function price_cms_spread(adjusted1, adjusted2, g1, g2, vol1, vol2, rho, expiry_time, model, &
         notional, accrual, discount, gearing, spread, cap, floor, shift1, shift2, fixing_rate) result(out)
        real(dp), intent(in) :: adjusted1, adjusted2, g1, g2, vol1, vol2, rho, expiry_time
        integer, intent(in) :: model
        real(dp), intent(in) :: notional, accrual, discount, gearing, spread
        real(dp), intent(in), optional :: cap, floor, shift1, shift2, fixing_rate
        type(cms_spread_result) :: out
        type(futures_spread_market) :: kernel
        real(dp) :: nan, scale, mean, raw, s1, s2, net_shift, w1, w2, stddev, cp, fp, ce, fe
        integer :: cs, fs, status
        logical :: fixed
        nan = ieee_value(0.0_dp, ieee_quiet_nan)
        out = cms_spread_result(nan, nan, nan, nan, nan, nan, nan, qf_invalid)
        if (.not. all(ieee_is_finite([notional, accrual, discount, gearing, spread]))) return
        if (notional < 0 .or. notional > 1.e20_dp .or. accrual <= 0 .or. accrual > 100) return
        if (discount <= 0 .or. discount > 100 .or. gearing < 1.e-12_dp .or. gearing > 100) return
        if (abs(spread) > 100) return
        if (present(cap)) then
            if (.not. ieee_is_finite(cap)) return
            if (abs(cap) > 100) return
        end if
        if (present(floor)) then
            if (.not. ieee_is_finite(floor)) return
            if (abs(floor) > 100) return
            if (present(cap)) then
                if (floor > cap) return
            end if
        end if
        s1 = 0
        s2 = 0
        net_shift = 0
        w1 = 0
        w2 = 0
        stddev = 0
        kernel = futures_spread_market(1, 366, 366, 366, futures_premium_style, 1.0_dp, 1.0_dp, 1.0_dp)
        fixed = present(fixing_rate)
        if (fixed) then
            if (.not. ieee_is_finite(fixing_rate)) return
            if (abs(fixing_rate) > 1.e5_dp) return
            mean = fixing_rate
        else
            if (.not. all(ieee_is_finite([adjusted1, adjusted2, g1, g2, vol1, vol2, rho, expiry_time]))) return
            if (g1 <= 0 .or. g1 > 100 .or. g2 >= 0 .or. g2 < -100) return
            if (max(abs(adjusted1), abs(adjusted2)) > 5 .or. min(vol1, vol2) < 0 .or. max(vol1, vol2) > 5) return
            if (abs(rho) > 1 .or. expiry_time < 0 .or. expiry_time > 100) return
            if (present(shift1)) s1 = shift1
            if (present(shift2)) s2 = shift2
            if (.not. all(ieee_is_finite([s1, s2]))) return
            if (min(s1,s2) < 0 .or. max(s1,s2) > 5) return
            mean = g1*adjusted1+g2*adjusted2
            w1 = vol1*sqrt(expiry_time)
            w2 = vol2*sqrt(expiry_time)
            select case (model)
            case (capfloor_normal)
                if (s1 /= 0 .or. s2 /= 0) return
                stddev = hypot(g1*w1+rho*g2*w2, sqrt((1-rho)*(1+rho))*g2*w2)
            case (capfloor_black)
                net_shift = g1*s1+g2*s2
                kernel%first_price = g1*(adjusted1+s1)
                kernel%second_price = -g2*(adjusted2+s2)
                if (min(kernel%first_price, kernel%second_price) < 1.e-75_dp .or. max(w1, w2) > 6) return
            case default
                return
            end select
            fixed = (w1 == 0 .and. w2 == 0)
        end if
        scale = notional*accrual*discount
        raw = gearing*mean+spread
        cp = 0
        fp = 0
        ce = 0
        fe = 0
        cs = qf_ok
        fs = qf_ok
        if (present(cap)) then
            if (fixed) then
                cp = max(raw-cap, 0.0_dp)
            else
                call spread_option(qf_call, cap, cp, ce, cs)
            end if
        end if
        if (present(floor)) then
            if (fixed) then
                fp = max(floor-raw, 0.0_dp)
            else
                call spread_option(qf_put, floor, fp, fe, fs)
            end if
        end if
        if (cs == qf_invalid .or. fs == qf_invalid) return
        status = qf_ok
        if (cs == qf_no_convergence .or. fs == qf_no_convergence) status = qf_no_convergence
        out = cms_spread_result(raw-cp+fp, scale*(raw-cp+fp), mean, raw, cp, fp, scale*(ce+fe), status)
    contains
        pure subroutine spread_option(side, strike, rate, err, stat)
            integer, intent(in) :: side
            real(dp), intent(in) :: strike
            real(dp), intent(out) :: rate, err
            integer, intent(out) :: stat
            type(normal_result) :: normal
            type(quadrature_spread_result) :: quad
            real(dp) :: k, shifted_k
            k = (strike-spread)/gearing
            if (model == capfloor_normal) then
                normal = normal_price(side, mean, k, 1.0_dp, 1.0_dp, stddev)
                rate = gearing*normal%price
                stat = normal%status
                err = 0
            else
                shifted_k = k+net_shift
                if (abs(shifted_k) <= 4*epsilon(k)*max(abs(k),abs(net_shift))) shifted_k = 0
                ! Unit synthetic tenor and DF: w1/w2 already encode the actual volatility clock.
                ! The generic kernel swaps entire weighted shifted legs for negative shifted K.
                quad = quadrature_futures_spread(kernel, w1, w2, rho, side, shifted_k)
                rate = gearing*quad%price
                stat = quad%status
                err = gearing*(quad%quadrature_error+quad%omitted_tail_bound)
            end if
        end subroutine spread_option
    end function price_cms_spread
end module qf_cms_spread
