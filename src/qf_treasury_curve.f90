! Targeted QuantLib adaptation: sequential PiecewiseYieldCurve<Discount,LogLinear>.
! Continuous z-spread adaptation: see licenses/quantlib-treasury-zspread.txt.
! See licenses/quantlib-treasury-curve.txt for copyright and terms.
module qf_treasury_curve
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp, qf_ok, qf_invalid, qf_outside_bounds, qf_no_convergence
    use qf_dates, only: valid_day, actual_365_fixed
    use qf_brent, only: brent
    use qf_treasury_bond, only: treasury_bond, treasury_bond_result, treasury_cashflows, treasury_price, bond_compounded
    implicit none
    private
    integer, parameter :: max_instruments=2048, max_flows=2048
    real(dp), parameter :: log_limit=100.0_dp

    type, public :: treasury_curve_quote
        private
        integer :: settlement=0
        integer, allocatable :: dates(:)
        real(dp), allocatable :: flows(:)
        real(dp) :: dirty=0.0_dp
    end type treasury_curve_quote
    type, public :: treasury_discount_curve
        private
        integer, allocatable :: days(:)
        real(dp), allocatable :: logdf(:)
    end type treasury_discount_curve
    type, public :: treasury_curve_report
        real(dp) :: max_abs_repricing_error
        integer :: status, failed_input, rising_discount_segments
    end type treasury_curve_report

    type, public :: treasury_zspread_result
        real(dp) :: spread, base_dirty, target_dirty, fitted_dirty, price_residual, spread_duration, spread_dv01
        integer :: status
    end type treasury_zspread_result

    public :: treasury_zspread, treasury_spread_dirty
    public :: treasury_bill_quote, treasury_bill_discount_price, treasury_coupon_quote, make_treasury_curve_quote
    public :: bootstrap_treasury_curve, treasury_curve_df, treasury_curve_zero, treasury_curve_nodes
    public :: treasury_curve_dirty, treasury_quote_residual
contains
    pure elemental function treasury_bill_discount_price(settlement,maturity,discount_rate) result(price)
        integer, intent(in) :: settlement,maturity
        real(dp), intent(in) :: discount_rate
        real(dp) :: price
        price = ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not. valid_day(settlement) .or. .not. valid_day(maturity)) return
        if (maturity <= settlement .or. maturity-settlement > 366) return
        if (.not. ieee_is_finite(discount_rate)) return
        if (abs(discount_rate)>100.0_dp) return
        price = 100.0_dp*(1.0_dp-discount_rate*real(maturity-settlement,dp)/360.0_dp)
        if (price <= 0.0_dp) price = ieee_value(0.0_dp,ieee_quiet_nan)
    end function treasury_bill_discount_price

    pure function make_treasury_curve_quote(settlement,dates,flows,dirty) result(quote)
        integer, intent(in) :: settlement,dates(:)
        real(dp), intent(in) :: flows(:),dirty
        type(treasury_curve_quote) :: quote
        integer :: n
        n=size(dates)
        if (n<1 .or. n>max_flows .or. size(flows)/=n) return
        if (.not. valid_day(settlement) .or. .not. all(valid_day(dates))) return
        if (dates(1)<=settlement .or. any(dates(2:)<=dates(:n-1))) return
        if (.not. ieee_is_finite(dirty) .or. .not. all(ieee_is_finite(flows))) return
        if (dirty < 1.0e-12_dp .or. dirty>1.0e12_dp .or. any(flows<0.0_dp) .or. any(flows>1.0e12_dp)) return
        if (flows(n)<=0.0_dp) return
        quote=treasury_curve_quote(settlement,dates,flows,dirty)
    end function make_treasury_curve_quote

    pure elemental function treasury_bill_quote(settlement,maturity,clean) result(quote)
        integer, intent(in) :: settlement,maturity
        real(dp), intent(in) :: clean
        type(treasury_curve_quote) :: quote
        if (.not. valid_day(settlement) .or. .not. valid_day(maturity)) return
        if (maturity<=settlement .or. maturity-settlement>366) return
        quote=make_treasury_curve_quote(settlement,[maturity],[100.0_dp],clean)
    end function treasury_bill_quote

    pure elemental function treasury_coupon_quote(bond,settlement,clean) result(quote)
        type(treasury_bond), intent(in) :: bond
        integer, intent(in) :: settlement
        real(dp), intent(in) :: clean
        type(treasury_curve_quote) :: quote
        type(treasury_bond_result) :: accrued
        integer, allocatable :: dates(:)
        real(dp), allocatable :: flows(:)
        integer :: first
        if (.not. ieee_is_finite(clean)) return
        if (clean <= 0.0_dp .or. clean>1.0e12_dp) return
        accrued=treasury_price(bond,settlement,0.0_dp,bond_compounded)
        if (accrued%status /= qf_ok) return
        call treasury_cashflows(bond,dates,flows)
        first=1+count(dates<=settlement)
        quote=make_treasury_curve_quote(settlement,dates(first:),flows(first:),clean+accrued%accrued)
    end function treasury_coupon_quote

    pure function interpolated_log(days,logdf,when) result(value)
        integer, intent(in) :: days(:),when
        real(dp), intent(in) :: logdf(:)
        real(dp) :: value,w
        integer :: i,j,k
        i=1
        j=size(days)
        do while (j-i>1)
            k=(i+j)/2
            if (days(k)>when) then
                j=k
            else
                i=k
            end if
        end do
        if (i==j) then
            value=logdf(i)
        else
            w=real(when-days(i),dp)/(days(j)-days(i))
            value=(1-w)*logdf(i)+w*logdf(j)
        end if
    end function interpolated_log

    pure elemental function treasury_curve_df(curve,when) result(df)
        type(treasury_discount_curve), intent(in) :: curve
        integer, intent(in) :: when
        real(dp) :: df
        df=ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not. allocated(curve%days)) return
        if (when<curve%days(1) .or. when>curve%days(size(curve%days))) return
        df=exp(interpolated_log(curve%days,curve%logdf,when))
    end function treasury_curve_df

    pure elemental function treasury_curve_zero(curve,when) result(rate)
        type(treasury_discount_curve), intent(in) :: curve
        integer, intent(in) :: when
        real(dp) :: rate
        rate=ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not. allocated(curve%days)) return
        if (when<=curve%days(1) .or. when>curve%days(size(curve%days))) return
        rate=-interpolated_log(curve%days,curve%logdf,when)/actual_365_fixed(curve%days(1),when)
    end function treasury_curve_zero

    pure subroutine treasury_curve_nodes(curve,dates,factors)
        type(treasury_discount_curve), intent(in) :: curve
        integer, allocatable, intent(out) :: dates(:)
        real(dp), allocatable, intent(out) :: factors(:)
        if (.not. allocated(curve%days)) then
            allocate(dates(0),factors(0))
        else
            dates=curve%days
            factors=exp(curve%logdf)
        end if
    end subroutine treasury_curve_nodes

    pure elemental function treasury_curve_dirty(curve,quote) result(value)
        type(treasury_discount_curve), intent(in) :: curve
        type(treasury_curve_quote), intent(in) :: quote
        real(dp) :: value
        value=ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not. allocated(curve%days) .or. .not. allocated(quote%dates)) return
        if (quote%settlement/=curve%days(1)) return
        if (maxval(quote%dates)>curve%days(size(curve%days))) return
        value=dot_product(quote%flows,treasury_curve_df(curve,quote%dates))
    end function treasury_curve_dirty

    pure elemental function treasury_quote_residual(curve,quote) result(value)
        type(treasury_discount_curve), intent(in) :: curve
        type(treasury_curve_quote), intent(in) :: quote
        real(dp) :: value
        value=treasury_curve_dirty(curve,quote)-quote%dirty
    end function treasury_quote_residual

    ! Continuous spread on the ACT/365F zero curve; as-of and settlement are the same anchor.
    pure elemental function treasury_spread_dirty(curve,quote,spread) result(value)
        type(treasury_discount_curve), intent(in) :: curve
        type(treasury_curve_quote), intent(in) :: quote
        real(dp), intent(in) :: spread
        real(dp) :: value,span
        value=ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not. covered(curve,quote) .or. .not. ieee_is_finite(spread)) return
        span=actual_365_fixed(quote%settlement,quote%dates(size(quote%dates)))
        if (abs(spread)>log_limit/span) return
        value=dot_product(quote%flows*treasury_curve_df(curve,quote%dates), &
                          exp(-spread*actual_365_fixed(quote%settlement,quote%dates)))
    end function treasury_spread_dirty

    pure elemental logical function covered(curve,quote) result(ok)
        type(treasury_discount_curve), intent(in) :: curve
        type(treasury_curve_quote), intent(in) :: quote
        ok=.false.
        if (.not. allocated(curve%days) .or. .not. allocated(quote%dates)) return
        if (quote%settlement/=curve%days(1)) return
        ok=quote%dates(size(quote%dates))<=curve%days(size(curve%days))
    end function covered

    pure function spread_objective(x,context) result(error)
        real(dp), intent(in) :: x,context(:)
        real(dp) :: error
        integer :: n
        n=(size(context)-1)/2
        error=log(dot_product(context(2:n+1),exp(-x*context(n+2:))))-context(1)
    end function spread_objective

    pure elemental function treasury_zspread(curve,quote) result(out)
        type(treasury_discount_curve), intent(in) :: curve
        type(treasury_curve_quote), intent(in) :: quote
        type(treasury_zspread_result) :: out
        real(dp), allocatable :: ctx(:), weighted(:), times(:)
        real(dp) :: span,left,right,x,nan,contribution
        integer :: n
        logical :: ok

        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=treasury_zspread_result(nan,nan,nan,nan,nan,nan,nan,qf_invalid)
        if (.not. covered(curve,quote)) return
        n=size(quote%dates)
        times=actual_365_fixed(quote%settlement,quote%dates)
        span=times(n)
        weighted=quote%flows*treasury_curve_df(curve,quote%dates)
        out%base_dirty=sum(weighted)
        out%target_dirty=quote%dirty
        if (out%base_dirty<=tiny(1.0_dp)) return
        ! Normalize first so the log objective also works for a tiny base price.
        weighted=weighted/out%base_dirty
        ctx=[log(quote%dirty)-log(out%base_dirty),weighted,times/span]
        left=spread_objective(-log_limit,ctx)
        right=spread_objective(log_limit,ctx)
        out%status=qf_outside_bounds
        if (left<0.0_dp .or. right>0.0_dp) return
        call brent(spread_objective,ctx,-log_limit,log_limit,left,right,x,ok)
        out%status=qf_no_convergence
        if (.not. ok .or. abs(spread_objective(x,ctx))>1.0e-12_dp) return
        out%spread=x/span
        weighted=weighted*exp(-out%spread*times)
        out%fitted_dirty=out%base_dirty*sum(weighted)
        out%price_residual=out%fitted_dirty-out%target_dirty
        contribution=dot_product(weighted,times)
        out%spread_duration=contribution/sum(weighted)
        out%spread_dv01=out%base_dirty*contribution*1.e-4_dp
        out%status=qf_ok
    end function treasury_zspread

    pure function residual(logdf,context) result(error)
        real(dp), intent(in) :: logdf,context(:)
        real(dp) :: error
        integer :: n
        n=(size(context)-2)/2
        error=(context(1)+dot_product(context(3:2+n),exp(context(3+n:)*logdf)))/context(2)-1
    end function residual

    pure subroutine bootstrap_treasury_curve(settlement,quotes,curve,report)
        integer, intent(in) :: settlement
        type(treasury_curve_quote), intent(in) :: quotes(:)
        type(treasury_discount_curve), intent(out) :: curve
        type(treasury_curve_report), intent(out) :: report
        integer :: n,i,j,k,m,date,used,idx,order(size(quotes)),pillar(size(quotes)),days(size(quotes)+1)
        real(dp) :: nodes(size(quotes)+1),ctx(2+2*max_flows),w,cost,left,right,root
        logical :: ok

        report=treasury_curve_report(ieee_value(0.0_dp,ieee_quiet_nan),qf_invalid,0,0)
        n=size(quotes)
        if (n<1 .or. n>max_instruments .or. .not. valid_day(settlement)) return
        do i=1,n
            report%failed_input=i
            if (quotes(i)%settlement/=settlement .or. .not. allocated(quotes(i)%dates)) return
            pillar(i)=maxval(quotes(i)%dates)
            order(i)=i
        end do

        ! Sort only indices, leaving the input quote order and error attribution unchanged.
        do i=2,n
            idx=order(i)
            j=i-1
            do while (j>=1)
                if (pillar(order(j))<=pillar(idx)) exit
                order(j+1)=order(j)
                j=j-1
            end do
            order(j+1)=idx
        end do
        days(1)=settlement
        nodes(1)=0.0_dp
        do i=1,n
            idx=order(i)
            report%failed_input=idx
            days(i+1)=pillar(idx)
            if (days(i+1)<=days(i)) return
            m=size(quotes(idx)%dates)
            used=count(quotes(idx)%dates<=days(i))
            cost=0
            do j=1,used
                cost=cost+quotes(idx)%flows(j)*exp(interpolated_log(days(:i),nodes(:i),quotes(idx)%dates(j)))
            end do
            ctx(1)=cost
            ctx(2)=quotes(idx)%dirty
            if (cost>=ctx(2)) then
                report%status=qf_outside_bounds
                return
            end if
            k=m-used
            do j=1,k
                date=quotes(idx)%dates(used+j)
                w=real(date-days(i),dp)/(days(i+1)-days(i))
                ctx(2+j)=quotes(idx)%flows(used+j)*exp((1-w)*nodes(i))
                ctx(2+k+j)=w
            end do
            left=residual(-log_limit,ctx(:2+2*k))
            right=residual(log_limit,ctx(:2+2*k))
            if (left>0.0_dp .or. right<0.0_dp) then
                report%status=qf_outside_bounds
                return
            end if
            call brent(residual,ctx(:2+2*k),-log_limit,log_limit,left,right,root,ok)
            if (.not. ok .or. abs(residual(root,ctx(:2+2*k)))>1.0e-12_dp) then
                report%status=qf_no_convergence
                return
            end if
            nodes(i+1)=root
        end do
        curve=treasury_discount_curve(days,nodes)
        report=treasury_curve_report(maxval(abs(treasury_quote_residual(curve,quotes))),qf_ok,0, &
                                     count(nodes(2:)>nodes(:n)+1.0e-13_dp))
    end subroutine bootstrap_treasury_curve
end module qf_treasury_curve
