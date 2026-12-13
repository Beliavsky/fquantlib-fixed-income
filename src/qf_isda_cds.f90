! Targeted adaptation of QuantLib 1.44 IsdaCdsEngine; see licenses/quantlib-isda-cds.txt.
module qf_isda_cds
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_curve_reference_day,ois_curve_nodes,ois_df
    use qf_risky_bond, only: bond_survival_curve,bond_survival_reference_day,bond_survival_probability,bond_survival_nodes
    use qf_midpoint_cds, only: cds_cash_settlement,cds_buyer,cds_seller,isda_cds_result=>midpoint_cds_result
    implicit none
    private
    public :: price_isda_cds,isda_cds_result,cds_cash_settlement,cds_buyer,cds_seller
contains
    pure elemental logical function is_live(day,cutoff,include_date)
        integer, intent(in) :: day,cutoff
        logical, intent(in) :: include_date
        is_live=day>cutoff.or.(day==cutoff.and.include_date)
    end function is_live

    pure function combine_knots(discount,credit) result(nodes)
        integer, intent(in) :: discount(:),credit(:)
        integer, allocatable :: nodes(:)
        integer :: scratch(size(discount)+size(credit)),i,j,n,k
        i=1
        j=1
        n=0
        do while (i<=size(discount).or.j<=size(credit))
            if (i>size(discount)) then
                k=credit(j)
            else if (j>size(credit)) then
                k=discount(i)
            else
                k=min(discount(i),credit(j))
            end if
            if (i<=size(discount)) then
                if (discount(i)==k) i=i+1
            end if
            if (j<=size(credit)) then
                if (credit(j)==k) j=j+1
            end if
            n=n+1
            scratch(n)=k
        end do
        nodes=scratch(:n)
    end function combine_knots

    ! The normalized moments of exp(-x*u), 0<=u<=1, with weights 1 and u.
    pure elemental subroutine moments(x,exact,m0,m1)
        real(dp), intent(in) :: x
        logical, intent(in) :: exact
        real(dp), intent(out) :: m0,m1
        real(dp) :: term,y,x2
        integer :: i
        if (.not.exact.and.x<1.e-4_dp) then
            x2=x*x
            m0=1-x/2+x2/6-x*x2/24+x2*x2/120
            m1=.5_dp-x/3+x2/8-x*x2/30
        else if (abs(x)<.05_dp) then
            term=1
            m0=1
            m1=.5_dp
            do i=1,11
                term=-term*x/i
                m0=m0+term/(i+1)
                m1=m1+term/(i+2)
            end do
        else
            y=exp(-x)
            m0=(1-y)/x
            m1=(m0-y)/x
        end if
    end subroutine moments

    pure subroutine integrate(first,last,nodes,skip_through,discount,survival,exact,is_accrual,origin,total,ok)
        integer, intent(in) :: first,last,nodes(:),skip_through
        type(ois_discount_curve), intent(in) :: discount
        type(bond_survival_curve), intent(in) :: survival
        logical, intent(in) :: exact,is_accrual
        real(dp), intent(in) :: origin
        real(dp), intent(out) :: total
        logical, intent(out) :: ok
        real(dp) :: d0,d1,s0,s1,x,h,m0,m1
        integer :: left,right,cursor
        total=0
        ok=.true.
        if (last<=first) return
        left=first
        d0=ois_df(discount,left)
        s0=bond_survival_probability(survival,left)
        ok=.false.
        if (.not.all(ieee_is_finite([d0,s0]))) return
        cursor=1
        do while (left<last)
            do while (cursor<=size(nodes))
                if (nodes(cursor)>max(left,skip_through)) exit
                cursor=cursor+1
            end do
            right=last
            if (cursor<=size(nodes)) right=min(right,nodes(cursor))
            d1=ois_df(discount,right)
            s1=bond_survival_probability(survival,right)
            if (.not.all(ieee_is_finite([d1,s1]))) return
            h=log(s0)-log(s1)
            x=log(d0)-log(d1)+h
            call moments(x,exact,m0,m1)
            if (is_accrual) then
                if (.not.exact.and.x<1.e-4_dp) m0=m0-x**4/120
                total=total+d0*s0*h*((left-origin)*m0+(right-left)*m1)/360
            else
                total=total+d0*s0*h*m0
            end if
            d0=d1
            s0=s1
            left=right
        end do
        ok=.true.
    end subroutine integrate

    pure function price_isda_cds(protection_start,accrual,payment,notional,spread,recovery,discount,survival,side, &
                                 day_basis,last_day_inclusive,include_cutoff_flows,cash,half_day_bias, &
                                 piecewise_accrual,exact_integration,include_cutoff_cash) result(out)
        integer, intent(in) :: protection_start,accrual(:),payment(:),side
        real(dp), intent(in) :: notional,spread,recovery
        type(ois_discount_curve), intent(in) :: discount
        type(bond_survival_curve), intent(in) :: survival
        integer, optional, intent(in) :: day_basis
        logical, optional, intent(in) :: last_day_inclusive,include_cutoff_flows,half_day_bias
        logical, optional, intent(in) :: piecewise_accrual,exact_integration,include_cutoff_cash
        type(cds_cash_settlement), optional, intent(in) :: cash
        type(isda_cds_result) :: out
        type(cds_cash_settlement) :: terms
        integer, allocatable :: dn(:),cn(:),nodes(:),coupon_nodes(:)
        real(dp), allocatable :: d_unused(:),s_unused(:)
        integer :: ref,effective,n,i,start,finish,skip,denom,extra
        real(dp) :: nan,d,s,yf,default_mass,scheduled,accrued,prot,rebate,upfront,updf,bias,part,net,sd,fs,fu
        logical :: include_day,include_cash,inclusive,piecewise,exact,ok

        nan=ieee_value(0._dp,ieee_quiet_nan)
        out=isda_cds_result(nan,nan,nan,nan,nan,nan,nan,nan,nan,nan,nan,qf_invalid)
        ref=ois_curve_reference_day(discount)
        n=size(payment)
        if (ref==0.or.n<1.or.size(accrual)/=n+1) return
        if (bond_survival_reference_day(survival)/=ref) return
        if (.not.valid_day(ref+1).or..not.valid_day(protection_start)) return
        if (.not.all(valid_day(accrual)).or..not.all(valid_day(payment))) return
        if (any(accrual(2:)<=accrual(:n)).or.any(payment<=accrual(:n))) return
        if (any(payment(2:)<=payment(:n-1)).or.protection_start>accrual(n+1)) return
        if (side/=cds_buyer.and.side/=cds_seller) return
        if (.not.all(ieee_is_finite([notional,spread,recovery]))) return
        if (notional<1.e-20_dp.or.notional>1.e20_dp.or.spread<0.or.spread>10.or.recovery<0.or.recovery>1) return
        denom=360
        if (present(day_basis)) denom=day_basis
        if (denom/=360.and.denom/=365) return
        include_day=.false.
        inclusive=.false.
        piecewise=.true.
        exact=.false.
        bias=.5_dp
        if (present(include_cutoff_flows)) include_day=include_cutoff_flows
        ! A same-day upfront/rebate need not change the scheduled coupon cutoff.
        include_cash=include_day
        if (present(include_cutoff_cash)) include_cash=include_cutoff_cash
        if (present(last_day_inclusive)) inclusive=last_day_inclusive
        if (denom/=360.and.inclusive) return
        if (present(piecewise_accrual)) piecewise=piecewise_accrual
        if (present(exact_integration)) exact=exact_integration
        if (present(half_day_bias)) then
            if (.not.half_day_bias) bias=0
        end if
        if (present(cash)) terms=cash
        if (.not.all(ieee_is_finite([terms%upfront_fraction,terms%rebate_years]))) return
        if (abs(terms%upfront_fraction)>10.or.terms%rebate_years<0.or.terms%rebate_years>100) return
        if (terms%upfront_day/=0.and..not.valid_day(terms%upfront_day)) return
        if (terms%rebate_day/=0.and..not.valid_day(terms%rebate_day)) return
        if (terms%upfront_day==0.and.terms%upfront_fraction/=0) return
        if (terms%rebate_day==0.and.terms%rebate_years/=0) return
        if (exact.and..not.piecewise) return

        call ois_curve_nodes(discount,dn,d_unused)
        call bond_survival_nodes(survival,cn,s_unused)
        nodes=combine_knots(dn,cn)
        if (piecewise) then
            coupon_nodes=nodes
        else
            allocate(coupon_nodes(0))
        end if
        effective=max(ref+1,protection_start)
        ! Match the upstream protection knot cutoff unless explicitly using exact integration.
        skip=merge(effective-1,effective,exact)
        out%status=qf_outside_bounds
        call integrate(effective-1,accrual(n+1),nodes,skip,discount,survival,exact,.false.,0._dp,default_mass,ok)
        if (.not.ok) return
        prot=(1-recovery)*default_mass
        scheduled=0
        accrued=0
        do i=1,n
            if (is_live(payment(i),effective,include_day)) then
                d=ois_df(discount,payment(i))
                s=bond_survival_probability(survival,payment(i)-1)
                if (.not.all(ieee_is_finite([d,s]))) return
                extra=merge(1,0,i==n.and.inclusive)
                yf=real(accrual(i+1)-accrual(i)+extra,dp)/denom
                scheduled=scheduled+d*s*yf
            end if
            if (accrual(i+1)<=effective) cycle
            start=max(accrual(i),effective)-1
            finish=payment(i)-1
            call integrate(start,finish,coupon_nodes,start,discount,survival,exact,.true., &
                           accrual(i)-1-bias,part,ok)
            if (.not.ok) return
            accrued=accrued+part
        end do

        rebate=0
        upfront=0
        updf=0
        if (is_live(terms%upfront_day,ref,include_cash)) then
            updf=ois_df(discount,terms%upfront_day)
            if (.not.ieee_is_finite(updf)) return
            upfront=updf*terms%upfront_fraction
        end if
        if (is_live(terms%rebate_day,ref,include_cash).and.terms%rebate_years/=0) then
            d=ois_df(discount,terms%rebate_day)
            if (.not.ieee_is_finite(d)) return
            rebate=d*terms%rebate_years
        end if
        net=scheduled+accrued-rebate
        fs=nan
        fu=nan
        if (net>0) fs=prot/net
        if (updf>0) fu=(prot-spread*net)/updf
        sd=side*notional
        out=isda_cds_result(sd*(prot-spread*net-upfront),sd*prot,-sd*spread*(scheduled+accrued), &
                            -sd*spread*scheduled,-sd*spread*accrued,-sd*upfront,sd*spread*rebate, &
                            -sd*1.e-4_dp*(scheduled+accrued),-sd*1.e-4_dp*net,fs,fu,qf_ok)
    end function price_isda_cds
end module qf_isda_cds
