! Targeted adaptation of QuantLib 1.44 OptionletStripper1.
module qf_optionlet_stripper
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds,qf_no_convergence,qf_at_lower
    use qf_ois, only: ois_discount_curve,ois_curve_reference_day
    use qf_market_capfloor, only: optionlet_terms,market_optionlet_result,price_market_optionlet,capfloor_black,capfloor_normal
    implicit none
    private
    integer, parameter, public :: strip_not_run=-1
    type, public :: optionlet_strip_result
        integer :: status=qf_invalid,failed_expiry=0,failed_strike=0
        real(dp) :: switch_strike
        integer, allocatable :: side(:),cell_status(:,:)
        real(dp), allocatable :: volatility(:,:),term_price(:,:),optionlet_price(:,:),intrinsic(:,:),term_residual(:,:)
    end type optionlet_strip_result
    public :: strip_optionlet_vols
contains
    ! Each term quote at (i,j) covers the first i optionlets at strike j.
    ! A failed cell stops that strike column, but other columns are still evaluated.
    pure subroutine strip_optionlet_vols(terms,curve,strikes,term_vol,model,result,shift,switch_strike)
        type(optionlet_terms), intent(in) :: terms(:)
        type(ois_discount_curve), intent(in) :: curve
        real(dp), intent(in) :: strikes(:),term_vol(:,:)
        integer, intent(in) :: model
        type(optionlet_strip_result), intent(out) :: result
        real(dp), optional, intent(in) :: shift,switch_strike
        real(dp) :: na,cut,disp,total,last,fit,increment,tolerance,vol,premium
        integer :: n,m,i,j,k,side,status,asof
        type(market_optionlet_result) :: row

        na=ieee_value(0.0_dp,ieee_quiet_nan)
        result%switch_strike=na
        n=size(terms)
        m=size(strikes)
        if (n<1.or.m<1.or.size(term_vol,1)/=n.or.size(term_vol,2)/=m) return
        if (model/=capfloor_black.and.model/=capfloor_normal) return
        if (.not.all(ieee_is_finite(strikes))) return
        if (any(abs(strikes)>100.0_dp).or.any(strikes(2:)<=strikes(:m-1))) return
        asof=ois_curve_reference_day(curve)
        if (asof==0.or.any(terms%fixed).or.any(terms%fixing_day<=asof)) return
        if (any(terms(2:)%fixing_day<=terms(:n-1)%fixing_day)) return
        if (any(terms(2:)%payment_day<=terms(:n-1)%payment_day)) return
        if (.not.all(ieee_is_finite(terms%index_rate))) return
        if (any(abs(terms%index_rate)>100.0_dp)) return
        if (.not.all(ieee_is_finite(terms%notional))) return
        if (any(terms%notional<=0.0_dp)) return
        disp=0
        if (present(shift)) disp=shift
        if (.not.ieee_is_finite(disp)) return
        if (disp<0.or.disp>100.or.(model==capfloor_normal.and.disp/=0)) return

        cut=sum(terms%index_rate)/real(n,dp)
        if (present(switch_strike)) cut=switch_strike
        if (.not.ieee_is_finite(cut)) return
        result%switch_strike=cut
        allocate(result%side(m),result%cell_status(n,m),source=strip_not_run)
        allocate(result%volatility(n,m),result%term_price(n,m),result%optionlet_price(n,m), &
                 result%intrinsic(n,m),result%term_residual(n,m),source=na)
        result%side=merge(qf_put,qf_call,strikes<cut)
        result%status=qf_ok
        do j=1,m
            side=result%side(j)
            last=0
            fit=0
            do i=1,n
                total=0
                do k=1,i
                    row=price_market_optionlet(terms(k),curve,side,strikes(j),term_vol(i,j),model,disp)
                    if (row%status/=qf_ok) exit
                    total=total+row%price
                end do
                status=row%status
                if (status==qf_ok) then
                    increment=total-last
                    result%term_price(i,j)=total
                    result%optionlet_price(i,j)=increment
                    tolerance=64*epsilon(total)*max(abs(total),abs(last),tiny(total))
                    call solve_optionlet(terms(i),curve,side,strikes(j),model,disp,increment,tolerance, &
                                         vol,premium,result%intrinsic(i,j),status)
                end if
                result%cell_status(i,j)=status
                if (status==qf_ok.or.status==qf_at_lower) then
                    result%volatility(i,j)=vol
                    fit=fit+premium
                    result%term_residual(i,j)=fit-total
                    last=total
                else
                    if (result%status==qf_ok) then
                        result%status=status
                        result%failed_expiry=i
                        result%failed_strike=j
                    end if
                    exit
                end if
            end do
        end do
    end subroutine strip_optionlet_vols

    pure subroutine solve_optionlet(terms,curve,side,strike,model,shift,target,tol,vol,premium,intrinsic,status)
        type(optionlet_terms), intent(in) :: terms
        type(ois_discount_curve), intent(in) :: curve
        integer, intent(in) :: side,model
        real(dp), intent(in) :: strike,shift,target,tol
        real(dp), intent(out) :: vol,premium,intrinsic
        integer, intent(out) :: status
        real(dp) :: lo,hi,mid,limit,root_t,effective
        integer :: k
        type(market_optionlet_result) :: row

        row=price_market_optionlet(terms,curve,side,strike,0.0_dp,model,shift)
        status=row%status
        intrinsic=row%price
        if (status/=qf_ok) return
        status=qf_outside_bounds
        if (target<intrinsic-tol) return
        if (abs(target-intrinsic)<=tol) then
            vol=0
            premium=intrinsic
            status=qf_at_lower
            return
        end if
        ! A shifted zero strike has no time value. For other strikes bracket
        ! within the market pricer's supported volatility domain.
        effective=(strike-terms%spread)/terms%gearing
        limit=100
        root_t=sqrt(terms%expiry_time)
        if (model==capfloor_black) then
            if (effective+shift==0.0_dp) return
            limit=min(limit,nearest(32/root_t,-1.0_dp))
        end if
        lo=0
        hi=merge(0.25_dp,0.01_dp,model==capfloor_black)
        hi=min(hi,limit)
        do
            row=price_market_optionlet(terms,curve,side,strike,hi,model,shift)
            if (row%status/=qf_ok) then
                status=row%status
                return
            end if
            if (row%price>=target) exit
            if (hi==limit) return
            hi=min(limit,hi*2)
        end do
        do k=1,100
            mid=lo+(hi-lo)/2
            row=price_market_optionlet(terms,curve,side,strike,mid,model,shift)
            if (row%status/=qf_ok) then
                status=row%status
                return
            end if
            if (row%price==target.or.mid==lo.or.mid==hi) exit
            if (row%price<target) then
                lo=mid
            else
                hi=mid
            end if
        end do
        status=qf_no_convergence
        if (abs(row%price-target)>max(tol,8*epsilon(target)*abs(target))) return
        vol=mid
        premium=row%price
        status=qf_ok
    end subroutine solve_optionlet
end module qf_optionlet_stripper
