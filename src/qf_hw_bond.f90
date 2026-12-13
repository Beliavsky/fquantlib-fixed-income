! Adapted from QuantLib 1.44 HullWhite::discountBondOption and HullWhite::A.
! Copyright (C) 2001-2003 Sadruddin Rejeb; 2006 Chiara Fornarola; 2007 StatPro Italia srl.
! See licenses/quantlib-hw-bond.txt.
module qf_hw_bond
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds,black_price
    use qf_dates, only: actual_365_fixed,valid_day
    use qf_treasury_curve, only: treasury_discount_curve,treasury_curve_df,treasury_curve_nodes
    implicit none
    private

    type, public :: hw_short_rate
        real(dp) :: mean_reversion, volatility
    end type hw_short_rate
    type, public :: hw_bond_option_result
        real(dp) :: price, total_stddev
        integer :: status
    end type hw_bond_option_result
    public :: hw_bond_option,hw_dated_bond_option,hw_conditional_bond

contains
    pure elemental logical function model_ok(model) result(ok)
        type(hw_short_rate), intent(in) :: model
        ok=.false.
        if (.not. all(ieee_is_finite([model%mean_reversion,model%volatility]))) return
        ok=min(model%mean_reversion,model%volatility)>=0.0_dp .and. &
           max(model%mean_reversion,model%volatility)<=10000.0_dp
    end function model_ok

    ! (1-exp(-x))/x for x>=0, without cancellation at the Ho--Lee limit.
    pure elemental function phi(x) result(value)
        real(dp), intent(in) :: x
        real(dp) :: value
        integer :: j
        if (x<=0.125_dp) then
            value=1.0_dp
            do j=12,2,-1
                value=1.0_dp-x*value/j
            end do
        else
            value=(1.0_dp-exp(-x))/x
        end if
    end function phi

    pure elemental function hw_bond_option(model,side,strike,exercise,delivery,maturity,df_delivery,df_maturity) result(out)
        type(hw_short_rate), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: strike,exercise,delivery,maturity,df_delivery,df_maturity
        type(hw_bond_option_result) :: out
        real(dp) :: a,span,width,discounted_strike,nan,price

        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=hw_bond_option_result(nan,nan,qf_invalid)
        if (.not. model_ok(model)) return
        if (side/=qf_call .and. side/=qf_put) return
        if (.not. all(ieee_is_finite([strike,exercise,delivery,maturity,df_delivery,df_maturity]))) return
        if (exercise<0.0_dp .or. delivery<exercise .or. maturity<delivery .or. maturity>1.0e4_dp) return
        if (min(df_delivery,df_maturity)<1.0e-40_dp .or. max(df_delivery,df_maturity)>1.0e40_dp) return
        if (strike<0.0_dp .or. strike>1.0e40_dp) return
        if (delivery==0.0_dp .and. df_delivery/=1.0_dp) return
        if (delivery==maturity .and. df_delivery/=df_maturity) return

        a=model%mean_reversion
        span=maturity-delivery
        ! Factoring the deferred-delivery formula avoids cancellation in the difference of six exponentials.
        width=model%volatility*sqrt(exercise*phi(2*a*exercise))*span*phi(a*span)*exp(-a*(delivery-exercise))
        discounted_strike=strike*df_delivery
        if (discounted_strike<1.0e-100_dp .or. width==0.0_dp) then
            price=max(0.0_dp,side*(df_maturity-discounted_strike))
        else
            out%status=qf_outside_bounds
            if (width>32.0_dp) return
            price=black_price(side,df_maturity,discounted_strike,1.0_dp,width)
        end if
        out=hw_bond_option_result(price,width,qf_ok)
    end function hw_bond_option

    pure elemental function hw_dated_bond_option(model,curve,valuation,exercise,delivery,maturity,side,strike) result(out)
        type(hw_short_rate), intent(in) :: model
        type(treasury_discount_curve), intent(in) :: curve
        integer, intent(in) :: valuation,exercise,delivery,maturity,side
        real(dp), intent(in) :: strike
        type(hw_bond_option_result) :: out
        integer, allocatable :: nodes(:)
        real(dp), allocatable :: discounts(:)
        real(dp) :: nan
        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=hw_bond_option_result(nan,nan,qf_invalid)
        if (.not. all(valid_day([valuation,exercise,delivery,maturity]))) return
        ! For a fitted Treasury curve the valuation clock must share its settlement anchor.
        call treasury_curve_nodes(curve,nodes,discounts)
        if (size(nodes)<1) return
        if (nodes(1)/=valuation) return
        out=hw_bond_option(model,side,strike,actual_365_fixed(valuation,exercise), &
                           actual_365_fixed(valuation,delivery),actual_365_fixed(valuation,maturity), &
                           treasury_curve_df(curve,delivery),treasury_curve_df(curve,maturity))
    end function hw_dated_bond_option

    ! State is r(t) minus today's instantaneous forward at t, not a raw rate or a centered OU factor.
    pure elemental function hw_conditional_bond(model,t,maturity,state,df_t,df_maturity) result(value)
        type(hw_short_rate), intent(in) :: model
        real(dp), intent(in) :: t,maturity,state,df_t,df_maturity
        real(dp) :: value,b,v,logp

        value=ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not. model_ok(model)) return
        if (.not. all(ieee_is_finite([t,maturity,state,df_t,df_maturity]))) return
        if (t<0.0_dp .or. maturity<t .or. maturity>1.0e4_dp .or. abs(state)>1.0e4_dp) return
        if (min(df_t,df_maturity)<1.0e-40_dp .or. max(df_t,df_maturity)>1.0e40_dp) return
        if (t==0.0_dp .and. df_t/=1.0_dp) return
        if (t==maturity .and. df_t/=df_maturity) return
        b=(maturity-t)*phi(model%mean_reversion*(maturity-t))
        v=model%volatility*sqrt(t*phi(2*model%mean_reversion*t))*b
        logp=log(df_maturity)-log(df_t)-b*state-0.5_dp*v*v
        if (abs(logp)>700.0_dp) return
        value=exp(logp)
    end function hw_conditional_bond
end module qf_hw_bond
