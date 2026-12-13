! Targeted adaptation of QuantLib 1.44 AnalyticCapFloorEngine.
! See licenses/quantlib-analytic-capfloor.txt.
module qf_analytic_capfloor
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_quiet_nan,ieee_value
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid
    use qf_hw_bond, only: hw_short_rate,hw_bond_option_result,hw_bond_option
    use qf_g2_rates, only: g2_short_rate,g2_bond_option
    implicit none
    private
    type, public :: rate_optionlet
        real(dp) :: reset,payment,accrual,nominal,gearing,df_reset,df_payment
    end type rate_optionlet
    type, public :: rate_optionlet_result
        real(dp) :: price,linear_pv
        integer :: status
    end type rate_optionlet_result
    interface analytic_optionlet
        module procedure hw_optionlet,g2_optionlet
    end interface
    public :: analytic_optionlet,known_rate_optionlet
contains
    pure elemental function invalid() result(p)
        type(rate_optionlet_result) :: p
        real(dp) :: nan
        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        p=rate_optionlet_result(nan,nan,qf_invalid)
    end function invalid

    pure elemental logical function valid(period,side,strike) result(ok)
        type(rate_optionlet), intent(in) :: period
        integer, intent(in) :: side
        real(dp), intent(in) :: strike
        ok=.false.
        if (side/=qf_call .and. side/=qf_put) return
        if (.not. all(ieee_is_finite([period%reset,period%payment,period%accrual,period%nominal, &
                                     period%gearing,period%df_reset,period%df_payment,strike]))) return
        ok=period%accrual>0 .and. period%accrual<=100 .and. period%payment>0 .and. period%payment<=1.e4_dp .and. &
           period%payment>period%reset .and. period%nominal>=0 .and. period%nominal<=1.e12_dp .and. &
           period%gearing>=0 .and. period%gearing<=1.e4_dp .and. &
           period%df_payment>=1.e-40_dp .and. period%df_payment<=1.e40_dp .and. abs(strike)<=100
    end function valid

    pure elemental function known_rate_optionlet(period,side,strike,fixing) result(out)
        type(rate_optionlet), intent(in) :: period
        integer, intent(in) :: side
        real(dp), intent(in) :: strike,fixing
        type(rate_optionlet_result) :: out
        real(dp) :: linear

        out=invalid()
        if (.not. valid(period,side,strike) .or. .not. ieee_is_finite(fixing)) return
        if (period%reset>0 .or. abs(fixing)>100.0_dp) return
        linear=period%nominal*period%gearing*period%accrual*period%df_payment*(fixing-strike)
        out=rate_optionlet_result(max(0.0_dp,side*linear),linear,qf_ok)
    end function known_rate_optionlet

    pure elemental function hw_optionlet(model,period,side,strike) result(out)
        type(hw_short_rate), intent(in) :: model
        type(rate_optionlet), intent(in) :: period
        integer, intent(in) :: side
        real(dp), intent(in) :: strike
        type(rate_optionlet_result) :: out
        type(hw_bond_option_result) :: p
        real(dp) :: k,scale,linear
        out=invalid()
        if (.not. valid(period,side,strike)) return
        if (period%reset<0) return
        k=1+strike*period%accrual
        ! A zero bond strike validates inputs before the deterministic limit.
        p=hw_bond_option(model,-side,0.0_dp,period%reset,period%reset,period%payment,period%df_reset,period%df_payment)
        if (p%status/=qf_ok) return
        scale=period%nominal*period%gearing
        linear=scale*(period%df_reset-k*period%df_payment)
        if (k<=0 .or. p%total_stddev==0) then
            out=rate_optionlet_result(max(0.0_dp,side*linear),linear,qf_ok)
            return
        end if
        p=hw_bond_option(model,-side,1/k,period%reset,period%reset,period%payment,period%df_reset,period%df_payment)
        if (p%status/=qf_ok) then
            out%status=p%status
        else
            out=rate_optionlet_result(scale*k*p%price,linear,qf_ok)
        end if
    end function hw_optionlet

    pure elemental function g2_optionlet(model,period,side,strike) result(out)
        type(g2_short_rate), intent(in) :: model
        type(rate_optionlet), intent(in) :: period
        integer, intent(in) :: side
        real(dp), intent(in) :: strike
        type(rate_optionlet_result) :: out
        type(hw_bond_option_result) :: p
        real(dp) :: k,scale,linear
        out=invalid()
        if (.not. valid(period,side,strike)) return
        if (period%reset<0) return
        k=1+strike*period%accrual
        p=g2_bond_option(model,-side,0.0_dp,period%reset,period%payment,period%df_reset,period%df_payment)
        if (p%status/=qf_ok) return
        scale=period%nominal*period%gearing
        linear=scale*(period%df_reset-k*period%df_payment)
        if (k<=0 .or. p%total_stddev==0) then
            out=rate_optionlet_result(max(0.0_dp,side*linear),linear,qf_ok)
            return
        end if
        p=g2_bond_option(model,-side,1/k,period%reset,period%payment,period%df_reset,period%df_payment)
        if (p%status/=qf_ok) then
            out%status=p%status
        else
            out=rate_optionlet_result(scale*k*p%price,linear,qf_ok)
        end if
    end function g2_optionlet
end module qf_analytic_capfloor
