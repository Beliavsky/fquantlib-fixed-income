! Targeted QuantLib 1.44 BlackCapFloorEngine and BachelierCapFloorEngine adaptation.
module qf_market_capfloor
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds,black_price
    use qf_bachelier, only: normal_price,normal_result
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_curve_reference_day,ois_df
    implicit none
    private
    integer, parameter, public :: capfloor_black=1,capfloor_normal=2
    real(dp), parameter :: phi0=1.0_dp/sqrt(2*acos(-1.0_dp)),invsqrt2=1.0_dp/sqrt(2.0_dp)
    type, public :: optionlet_terms
        integer :: fixing_day=0,payment_day=0
        real(dp) :: notional=0,accrual=0,gearing=1,spread=0,index_rate=0,expiry_time=0
        logical :: fixed=.false.
    end type optionlet_terms
    type, public :: market_optionlet_result
        real(dp) :: price,vega,forward_delta,discount,stddev
        integer :: status
    end type market_optionlet_result
    public :: price_market_optionlet,price_market_capfloor
contains
    pure elemental function price_market_optionlet(terms,discount_curve,side,strike,vol,model,shift) result(out)
        type(optionlet_terms), intent(in) :: terms
        type(ois_discount_curve), intent(in) :: discount_curve
        integer, intent(in) :: side,model
        real(dp), intent(in) :: strike,vol
        real(dp), optional, intent(in) :: shift
        type(market_optionlet_result) :: out
        type(normal_result) :: g
        real(dp) :: na,s,k,f,df,a,t,rt,w,z,la,d
        integer :: asof
        na=ieee_value(0.0_dp,ieee_quiet_nan)
        out=market_optionlet_result(na,na,na,na,na,qf_invalid)
        asof=ois_curve_reference_day(discount_curve)
        if (asof==0.or..not.valid_day(terms%fixing_day).or..not.valid_day(terms%payment_day)) return
        if (terms%fixing_day>terms%payment_day) return
        if (side/=qf_call.and.side/=qf_put) return
        if (model/=capfloor_black.and.model/=capfloor_normal) return
        s=0.0_dp
        if (present(shift)) s=shift
        if (.not.ieee_is_finite(s)) return
        if (s<0.0_dp.or.s>100.0_dp) return
        if (model==capfloor_normal.and.s/=0.0_dp) return
        if (terms%payment_day<=asof) then
            out=market_optionlet_result(0._dp,0._dp,0._dp,0._dp,0._dp,qf_ok)
            return
        end if
        if (.not.all(ieee_is_finite([terms%notional,terms%accrual,terms%gearing,terms%spread,terms%index_rate,strike]))) return
        if (terms%notional<0.0_dp.or.terms%notional>1.0e20_dp.or.terms%accrual<=0.0_dp.or.terms%accrual>100.0_dp) return
        if (terms%gearing<1.0e-12_dp.or.terms%gearing>100.0_dp) return
        if (max(abs(terms%spread),abs(terms%index_rate),abs(strike))>100.0_dp) return
        if (terms%fixed.neqv.(terms%fixing_day<=asof)) return
        df=ois_df(discount_curve,terms%payment_day)
        if (.not.ieee_is_finite(df)) then
            out%status=qf_outside_bounds
            return
        end if
        a=terms%notional*terms%accrual*terms%gearing*df
        f=terms%index_rate
        k=(strike-terms%spread)/terms%gearing
        if (terms%fixed.or.a==0.0_dp) then
            ! A known fixing is a cash flow, independent of both forecast and volatility.
            out=market_optionlet_result(a*max(0.0_dp,side*(f-k)),0._dp,0._dp,df,0._dp,qf_ok)
            return
        end if
        t=terms%expiry_time
        if (.not.all(ieee_is_finite([vol,t]))) return
        if (vol<0.0_dp.or.vol>100.0_dp.or.t<=0.0_dp.or.t>100.0_dp.or.t<1.0e-24_dp) return
        rt=sqrt(t)
        w=vol*rt
        if (model==capfloor_black) then
            if (f+s<=0.0_dp.or.k+s<0.0_dp.or.w>32.0_dp) return
        end if
        out=market_optionlet_result(0._dp,0._dp,0._dp,df,w,qf_ok)
        if (w==0.0_dp) then
            out%price=a*max(0.0_dp,side*(f-k))
            out%forward_delta=side*a*merge(1.0_dp,merge(0.5_dp,0.0_dp,f==k),side*(f-k)>0.0_dp)
            if (f==k) out%vega=a*phi0*rt*merge(f+s,1.0_dp,model==capfloor_black)
        else if (model==capfloor_normal) then
            g=normal_price(side,f,k,t,1.0_dp,vol)
            if (g%status/=qf_ok) then
                out=market_optionlet_result(na,na,na,na,na,g%status)
                return
            end if
            out%price=a*g%price
            out%forward_delta=a*g%delta
            out%vega=a*g%vega
        else if (k+s==0.0_dp) then
            if (side==qf_call) then
                out%price=a*(f+s)
                out%forward_delta=a
            end if
        else
            out%price=a*black_price(side,f+s,k+s,1.0_dp,w)
            if (.not.ieee_is_finite(out%price)) then
                out=market_optionlet_result(na,na,na,na,na,qf_invalid)
                return
            end if
            z=(f-k)/max(f+s,k+s)
            if (abs(z)<1.0e-4_dp) then
                la=z*(1+abs(z)*(0.5_dp+abs(z)*(1.0_dp/3+abs(z)*0.25_dp)))
            else
                la=log(f+s)-log(k+s)
            end if
            d=sign(40.0_dp,la)+w/2
            if (abs(la)<40*w) d=la/w+w/2
            out%forward_delta=side*a*0.5_dp*erfc(-side*d*invsqrt2)
            out%vega=a*(f+s)*rt*phi0*exp(-0.5_dp*d*d)
        end if
    end function price_market_optionlet

    ! side=qf_call for a cap; side=qf_put for a floor. Supplying both
    ! short-floor arrays with side=qf_call makes a long-cap/short-floor collar.
    pure subroutine price_market_capfloor(terms,discount_curve,side,strikes,vols,model, &
                                          rows,price,vega,status,failed_input,shift,floor_strikes,floor_vols)
        type(optionlet_terms), intent(in) :: terms(:)
        type(ois_discount_curve), intent(in) :: discount_curve
        integer, intent(in) :: side,model
        real(dp), intent(in) :: strikes(:),vols(:)
        type(market_optionlet_result), allocatable, intent(out) :: rows(:)
        real(dp), intent(out) :: price,vega
        integer, intent(out) :: status,failed_input
        real(dp), optional, intent(in) :: shift,floor_strikes(:),floor_vols(:)
        type(market_optionlet_result), allocatable :: trial(:)
        type(market_optionlet_result) :: floor
        logical :: collar
        integer :: n,i
        price=ieee_value(0.0_dp,ieee_quiet_nan)
        vega=price
        status=qf_invalid
        failed_input=0
        n=size(terms)
        if (n<1.or.size(strikes)/=n.or.size(vols)/=n) return
        collar=present(floor_strikes).or.present(floor_vols)
        if (collar) then
            if (.not.present(floor_strikes).or..not.present(floor_vols).or.side/=qf_call) return
            if (size(floor_strikes)/=n.or.size(floor_vols)/=n) return
        end if
        allocate(trial(n))
        do i=1,n
            trial(i)=price_market_optionlet(terms(i),discount_curve,side,strikes(i),vols(i),model,shift)
            status=trial(i)%status
            failed_input=i
            if (status/=qf_ok) return
            if (.not.collar) cycle
            floor=price_market_optionlet(terms(i),discount_curve,qf_put,floor_strikes(i),floor_vols(i),model,shift)
            status=floor%status
            if (status/=qf_ok) return
            trial(i)%price=trial(i)%price-floor%price
            trial(i)%vega=trial(i)%vega-floor%vega
            trial(i)%forward_delta=trial(i)%forward_delta-floor%forward_delta
            trial(i)%stddev=ieee_value(0.0_dp,ieee_quiet_nan)
        end do
        price=sum(trial%price)
        vega=sum(trial%vega)
        call move_alloc(trial,rows)
        status=qf_ok
        failed_input=0
    end subroutine price_market_capfloor
end module qf_market_capfloor
