! Targeted QuantLib 1.44 OptionletStripper2 and StrippedOptionletAdapter adaptation.
module qf_optionlet_atm
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds,qf_no_convergence,qf_call
    use qf_ois, only: ois_discount_curve,ois_curve_reference_day
    use qf_market_capfloor, only: optionlet_terms,market_optionlet_result,price_market_optionlet,capfloor_black,capfloor_normal
    implicit none
    private
    integer, parameter, public :: atm_conflicting_node=118
    type :: smile_row
        real(dp), allocatable :: strike(:),vol(:)
    end type smile_row
    type, public :: atm_optionlet_surface
        private
        real(dp), allocatable :: time(:)
        type(smile_row), allocatable :: row(:)
    end type atm_optionlet_surface
    type, public :: atm_fit_report
        integer :: status=qf_invalid,failed_quote=0,failed_row=0
        real(dp) :: existing_vol=0,requested_vol=0
        real(dp), allocatable :: strikes(:),spreads(:),target_price(:),repricing_error(:)
        logical, allocatable :: decreasing_violation(:),butterfly_violation(:)
    end type atm_fit_report
    public :: fit_atm_optionlet_surface,atm_optionlet_vol,atm_optionlet_nodes
contains
    pure subroutine fit_atm_optionlet_surface(terms,curve,strikes,base_vol,counts,atm_vol,model,surface,report,shift)
        type(optionlet_terms), intent(in) :: terms(:)
        type(ois_discount_curve), intent(in) :: curve
        real(dp), intent(in) :: strikes(:),base_vol(:,:),atm_vol(:)
        integer, intent(in) :: counts(:),model
        type(atm_optionlet_surface), intent(out) :: surface
        type(atm_fit_report), intent(out) :: report
        real(dp), optional, intent(in) :: shift
        type(atm_optionlet_surface) :: trial
        type(market_optionlet_result) :: p
        real(dp), allocatable :: weights(:),bv(:),prices(:)
        real(dp) :: na,s,strike,vol,target,got,lo,hi,mid,minv,tol,p1,p2
        integer :: n,m,h,i,j,k,l,asof,stat

        na=ieee_value(0.0_dp,ieee_quiet_nan)
        n=size(terms)
        m=size(strikes)
        h=size(counts)
        if (n<1.or.m<2.or.h<1) return
        if (size(base_vol,1)/=n.or.size(base_vol,2)/=m.or.size(atm_vol)/=h) return
        if (model/=capfloor_black.and.model/=capfloor_normal) return
        if (any(counts<1).or.any(counts>n).or.any(counts(2:)<=counts(:h-1))) return
        if (.not.all(ieee_is_finite(strikes)).or..not.all(ieee_is_finite(base_vol))) return
        if (.not.all(ieee_is_finite(atm_vol)).or..not.all(ieee_is_finite(terms%expiry_time))) return
        if (any(abs(strikes)>100).or.any(strikes(2:)-strikes(:m-1)<1.e-11_dp)) return
        if (any(base_vol<0).or.any(base_vol>100).or.any(atm_vol<0).or.any(atm_vol>100)) return
        if (any(terms(2:)%expiry_time<=terms(:n-1)%expiry_time)) return
        if (any(terms(2:)%fixing_day<=terms(:n-1)%fixing_day)) return
        if (any(terms(2:)%payment_day<=terms(:n-1)%payment_day)) return
        asof=ois_curve_reference_day(curve)
        if (asof==0.or.any(terms%fixed).or.any(terms%fixing_day<=asof)) return
        s=0
        if (present(shift)) s=shift
        allocate(weights(n),bv(n),trial%row(n))
        trial%time=terms%expiry_time
        do i=1,n
            do j=1,m
                p=price_market_optionlet(terms(i),curve,qf_call,strikes(j),base_vol(i,j),model,s)
                if (p%status/=qf_ok) then
                    report%status=p%status
                    report%failed_row=i
                    return
                end if
            end do
            weights(i)=terms(i)%accrual*terms(i)%notional*p%discount
            if (weights(i)<=0) return
            trial%row(i)%strike=strikes
            trial%row(i)%vol=base_vol(i,:)
        end do
        allocate(report%strikes(h),report%spreads(h),report%target_price(h),report%repricing_error(h),source=na)
        do j=1,h
            report%failed_quote=j
            k=counts(j)
            strike=sum(weights(:k)*(terms(:k)%gearing*terms(:k)%index_rate+terms(:k)%spread))/sum(weights(:k))
            report%strikes(j)=strike
            do i=1,k
                bv(i)=linear_value(strikes,base_vol(i,:),strike)
                if (bv(i)<0) then
                    report%status=qf_outside_bounds
                    report%failed_row=i
                    return
                end if
            end do
            call premium(k,strike,spread(atm_vol(j),1,k),target,stat)
            if (stat/=qf_ok) then
                report%status=stat
                return
            end if
            report%target_price(j)=target
            tol=128*epsilon(target)*max(abs(target),tiny(target))
            minv=minval(bv(:k))
            lo=-minv
            hi=.1_dp
            call premium(k,strike,bv(:k)+lo,p1,stat)
            if (stat==qf_ok) call premium(k,strike,bv(:k)+hi,p2,stat)
            if (stat/=qf_ok) then
                report%status=stat
                return
            end if
            if (target<p1-tol.or.target>p2+tol) then
                report%status=qf_outside_bounds
                return
            end if
            do l=1,110
                mid=lo+(hi-lo)/2
                call premium(k,strike,bv(:k)+mid,got,stat)
                if (stat/=qf_ok) then
                    report%status=stat
                    return
                end if
                if (abs(got-target)<=tol.or.mid==lo.or.mid==hi) exit
                if (got<target) then
                    lo=mid
                else
                    hi=mid
                end if
            end do
            if (abs(got-target)>tol) then
                report%status=qf_no_convergence
                return
            end if
            report%spreads(j)=mid
            do i=1,k
                vol=bv(i)+mid
                call insert_node(trial%row(i),strike,vol,stat,report%existing_vol)
                if (stat/=qf_ok) then
                    report%status=stat
                    report%failed_row=i
                    report%requested_vol=vol
                    return
                end if
            end do
        end do
        do j=1,h
            report%failed_quote=j
            k=counts(j)
            strike=report%strikes(j)
            do i=1,k
                bv(i)=atm_optionlet_vol(trial,terms(i)%expiry_time,strike)
            end do
            call premium(k,strike,bv(:k),got,stat)
            if (stat/=qf_ok) then
                report%status=stat
                return
            end if
            target=report%target_price(j)
            report%repricing_error(j)=got-target
            if (abs(got-target)>2.e-10_dp*max(1.0_dp,abs(target))) then
                report%status=qf_no_convergence
                return
            end if
        end do
        report%failed_quote=0
        allocate(report%decreasing_violation(n),report%butterfly_violation(n),source=.false.)
        do i=1,n
            l=size(trial%row(i)%strike)
            allocate(prices(l))
            do j=1,l
                p=price_market_optionlet(terms(i),curve,qf_call,trial%row(i)%strike(j),trial%row(i)%vol(j),model,s)
                if (p%status/=qf_ok) then
                    report%status=p%status
                    report%failed_row=i
                    return
                end if
                prices(j)=p%price
            end do
            tol=128*epsilon(tol)*max(1.0_dp,maxval(abs(prices)))
            report%decreasing_violation(i)=any(prices(2:)>prices(:l-1)+tol)
            do j=2,l-1
                p1=trial%row(i)%strike(j)-trial%row(i)%strike(j-1)
                p2=trial%row(i)%strike(j+1)-trial%row(i)%strike(j)
                if (prices(j)>(p2*prices(j-1)+p1*prices(j+1))/(p1+p2)+tol) report%butterfly_violation(i)=.true.
            end do
            deallocate(prices)
        end do
        surface=trial
        report%status=qf_ok
        report%failed_quote=0
        report%existing_vol=0
    contains
        pure subroutine premium(count,strike,vol,total,status)
            integer, intent(in) :: count
            real(dp), intent(in) :: strike,vol(:)
            real(dp), intent(out) :: total
            integer, intent(out) :: status
            type(market_optionlet_result) :: value
            integer :: r
            total=0
            status=qf_ok
            do r=1,count
                value=price_market_optionlet(terms(r),curve,qf_call,strike,vol(r),model,s)
                status=value%status
                if (status/=qf_ok) return
                total=total+value%price
            end do
        end subroutine premium
    end subroutine fit_atm_optionlet_surface

    pure subroutine insert_node(row,strike,vol,status,existing)
        type(smile_row), intent(inout) :: row
        real(dp), intent(in) :: strike,vol
        real(dp), intent(out) :: existing
        integer, intent(out) :: status
        integer :: i,n
        real(dp), allocatable :: x(:),y(:)
        status=qf_ok
        existing=0
        n=size(row%strike)
        do i=1,n
            if (abs(row%strike(i)-strike)<=1.e-12_dp) then
                existing=row%vol(i)
                if (abs(existing-vol)>1.e-12_dp) status=atm_conflicting_node
                return
            end if
            if (row%strike(i)>strike) exit
        end do
        x=[row%strike(:i-1),strike,row%strike(i:)]
        y=[row%vol(:i-1),vol,row%vol(i:)]
        call move_alloc(x,row%strike)
        call move_alloc(y,row%vol)
    end subroutine insert_node

    pure real(dp) function linear_value(x,y,k) result(v)
        real(dp), intent(in) :: x(:),y(:),k
        integer :: i
        i=1
        do while (i<size(x)-1)
            if (k<=x(i+1)) exit
            i=i+1
        end do
        if (k==x(i+1)) then
            v=y(i+1)
        else
            v=y(i)+(y(i+1)-y(i))*((k-x(i))/(x(i+1)-x(i)))
        end if
    end function linear_value

    pure elemental real(dp) function atm_optionlet_vol(surface,t,strike) result(vol)
        type(atm_optionlet_surface), intent(in) :: surface
        real(dp), intent(in) :: t,strike
        integer :: i,n
        real(dp) :: v1,v2
        vol=ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not.allocated(surface%time)) return
        if (.not.all(ieee_is_finite([t,strike]))) return
        n=size(surface%time)
        if (t<surface%time(1).or.t>surface%time(n)) return
        do i=1,n
            if (t==surface%time(i)) then
                vol=row_vol(i)
                return
            end if
            if (t<surface%time(i)) exit
        end do
        v1=row_vol(i-1)
        v2=row_vol(i)
        if (.not.all(ieee_is_finite([v1,v2]))) return
        vol=v1+(v2-v1)*(t-surface%time(i-1))/(surface%time(i)-surface%time(i-1))
    contains
        pure real(dp) function row_vol(i) result(v)
            integer, intent(in) :: i
            associate(row=>surface%row(i))
                v=ieee_value(0.0_dp,ieee_quiet_nan)
                if (strike<row%strike(1).or.strike>row%strike(size(row%strike))) return
                v=linear_value(row%strike,row%vol,strike)
            end associate
        end function row_vol
    end function atm_optionlet_vol

    pure subroutine atm_optionlet_nodes(surface,i,strike,vol)
        type(atm_optionlet_surface), intent(in) :: surface
        integer, intent(in) :: i
        real(dp), allocatable, intent(out) :: strike(:),vol(:)
        if (.not.allocated(surface%row)) return
        if (i<1.or.i>size(surface%row)) return
        strike=surface%row(i)%strike
        vol=surface%row(i)%vol
    end subroutine atm_optionlet_nodes
end module qf_optionlet_atm
