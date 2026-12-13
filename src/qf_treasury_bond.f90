! Targeted QuantLib 1.44 adaptation: regular fixed-rate cash flows and bond price/risk.
! Copyright notices and terms: licenses/quantlib-treasury-bond.txt.
module qf_treasury_bond
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp, qf_ok, qf_invalid, qf_expired, qf_outside_bounds, qf_no_convergence
    use qf_dates, only: iso_day, valid_day
    use qf_brent, only: brent
    implicit none
    private
    integer, parameter, public :: bond_compounded = 1, bond_treasury_auction = 2
    integer, parameter :: max_periods = 200
    real(dp), parameter :: min_yield = -1.0_dp, max_yield = 10.0_dp

    type, public :: treasury_bond
        private
        integer :: days(0:max_periods) = 0
        integer :: periods = 0
        real(dp) :: coupon = 0.0_dp
    end type treasury_bond

    type, public :: treasury_bond_result
        real(dp) :: clean, dirty, accrued, yield, modified_duration, convexity, dv01
        integer :: status
    end type treasury_bond_result

    public :: make_treasury_bond, treasury_cashflows, treasury_price, treasury_yield, treasury_accrual
contains
    pure elemental integer function month_length(y,m) result(n)
        integer, intent(in) :: y,m
        integer, parameter :: lengths(12) = [31,28,31,30,31,30,31,31,30,31,30,31]
        n = lengths(m)
        if (m == 2 .and. mod(y,4) == 0 .and. (mod(y,100) /= 0 .or. mod(y,400) == 0)) n = 29
    end function month_length

    pure function make_treasury_bond(dated, maturity, annual_coupon, end_of_month) result(bond)
        character(*), intent(in) :: dated, maturity
        real(dp), intent(in) :: annual_coupon
        logical, intent(in), optional :: end_of_month
        type(treasury_bond) :: bond
        integer :: first, last, anchor_month, anchor_year, anchor_day, i, y, m, d, serial, ios, ordinal
        logical :: eom
        character(10) :: date
        integer :: reversed(0:max_periods)

        if (.not. ieee_is_finite(annual_coupon)) return
        if (annual_coupon < 0.0_dp .or. annual_coupon > 1.0_dp) return
        first = iso_day(dated)
        last = iso_day(maturity)
        if (first == 0 .or. last <= first) return
        read(maturity,'(i4,1x,i2,1x,i2)',iostat=ios) anchor_year,anchor_month,anchor_day
        if (ios /= 0) return
        eom = anchor_day == month_length(anchor_year,anchor_month)
        if (present(end_of_month)) eom = end_of_month
        if (eom .and. anchor_day /= month_length(anchor_year,anchor_month)) return
        reversed(0) = last
        do i = 1, max_periods
            serial = (anchor_year-1)*12+anchor_month-1-6*i
            if (serial < 0) return
            y = 1+serial/12
            m = 1+mod(serial,12)
            d = min(anchor_day,month_length(y,m))
            if (eom) d = month_length(y,m)
            write(date,'(i4.4,a,i2.2,a,i2.2)') y,'-',m,'-',d
            ordinal = iso_day(date)
            if (ordinal < first) return    ! Off-cycle dated date requires a stub convention.
            reversed(i) = ordinal
            if (ordinal /= first) cycle
            bond%periods = i
            bond%days(:i) = reversed(i:0:-1)
            bond%coupon = 50.0_dp*annual_coupon
            return
        end do
    end function make_treasury_bond

    pure subroutine treasury_cashflows(bond, dates, amount)
        type(treasury_bond), intent(in) :: bond
        integer, allocatable, intent(out) :: dates(:)
        real(dp), allocatable, intent(out) :: amount(:)
        integer :: n
        n = bond%periods
        dates = bond%days(1:n)
        allocate(amount(n),source=bond%coupon)
        if (n > 0) amount(n) = amount(n)+100.0_dp
    end subroutine treasury_cashflows

    pure elemental subroutine settlement_terms(bond,settlement,n,r,accrued,status)
        type(treasury_bond), intent(in) :: bond
        integer, intent(in) :: settlement
        integer, intent(out) :: n,status
        real(dp), intent(out) :: r,accrued
        integer :: i,k
        n = 0
        r = 0
        accrued = 0
        status = qf_invalid
        k = bond%periods
        if (k == 0 .or. .not. valid_day(settlement)) return
        if (settlement < bond%days(0)) return
        status = qf_expired
        if (settlement >= bond%days(k)) return
        i = count(bond%days(1:k)<=settlement)
        n = k-i
        r = real(bond%days(i+1)-settlement,dp)/(bond%days(i+1)-bond%days(i))
        accrued = bond%coupon*(real(settlement-bond%days(i),dp)/(bond%days(i+1)-bond%days(i)))
        status = qf_ok
    end subroutine settlement_terms

    pure elemental subroutine treasury_accrual(bond,settlement,accrued,status)
        type(treasury_bond), intent(in) :: bond
        integer, intent(in) :: settlement
        real(dp), intent(out) :: accrued
        integer, intent(out) :: status
        integer :: n
        real(dp) :: remaining_fraction
        call settlement_terms(bond,settlement,n,remaining_fraction,accrued,status)
    end subroutine treasury_accrual

    pure elemental function empty_result(status) result(out)
        integer, intent(in) :: status
        type(treasury_bond_result) :: out
        real(dp) :: nan
        nan = ieee_value(0.0_dp,ieee_quiet_nan)
        out = treasury_bond_result(nan,nan,nan,nan,nan,nan,nan,status)
    end function empty_result

    pure subroutine discounted(n, r, coupon, y, convention, p, d1, d2)
        integer, intent(in) :: n,convention
        real(dp), intent(in) :: r,coupon,y
        real(dp), intent(out) :: p,d1,d2
        real(dp) :: a,b,fac,first,second,tc,qp,pv,period_discount
        integer :: i

        b = 1+y/2
        a = 1+r*y/2
        period_discount = 1/b
        if (convention == bond_treasury_auction) then
            fac = 1/a
            first = -r/(2*a)
            second = first**2
            tc = 0
        else
            fac = b**(-r)
            first = 0
            second = 0
            tc = r
        end if
        p = 0
        d1 = 0
        d2 = 0
        do i = 0,n-1
            pv = fac*coupon
            if (i == n-1) pv = fac*(coupon+100)
            qp = first-tc/(2*b)
            p = p+pv
            d1 = d1+pv*qp
            d2 = d2+pv*(qp**2+second+tc/(4*b*b))
            fac = fac*period_discount
            tc = tc+1
        end do
    end subroutine discounted

    pure elemental function treasury_price(bond,settlement,yield,convention) result(out)
        type(treasury_bond), intent(in) :: bond
        integer, intent(in) :: settlement,convention
        real(dp), intent(in) :: yield
        type(treasury_bond_result) :: out
        integer :: n,status
        real(dp) :: r,accrued,p,d1,d2
        out = empty_result(qf_invalid)
        if (convention /= bond_treasury_auction .and. convention /= bond_compounded) return
        if (.not. ieee_is_finite(yield)) return
        if (yield < min_yield .or. yield > max_yield) return
        call settlement_terms(bond,settlement,n,r,accrued,status)
        out%status = status
        if (status /= qf_ok) return
        call discounted(n,r,bond%coupon,yield,convention,p,d1,d2)
        out = treasury_bond_result(p-accrued,p,accrued,yield,-d1/p,d2/p,-d1*0.0001_dp,qf_ok)
    end function treasury_price

    pure function yield_objective(y,context) result(residual)
        real(dp), intent(in) :: y,context(:)
        real(dp) :: residual,p,d1,d2
        call discounted(int(context(1)),context(2),context(3),y,int(context(4)),p,d1,d2)
        residual = log(p)-context(5)
    end function yield_objective

    pure elemental function treasury_yield(bond,settlement,clean,convention) result(out)
        type(treasury_bond), intent(in) :: bond
        integer, intent(in) :: settlement,convention
        real(dp), intent(in) :: clean
        type(treasury_bond_result) :: out
        real(dp) :: r,accrued,context(5),left,right,y,dirty
        integer :: n,status
        logical :: ok
        out = empty_result(qf_invalid)
        if (convention /= bond_treasury_auction .and. convention /= bond_compounded) return
        if (.not. ieee_is_finite(clean)) return
        call settlement_terms(bond,settlement,n,r,accrued,status)
        out%status = status
        if (status /= qf_ok) return
        dirty = clean+accrued
        out%status = qf_invalid
        if (dirty <= 0.0_dp) return
        context = [real(n,dp),r,bond%coupon,real(convention,dp),log(dirty)]
        left = yield_objective(min_yield,context)
        right = yield_objective(max_yield,context)
        out%status = qf_outside_bounds
        if (left < 0.0_dp .or. right > 0.0_dp) return
        call brent(yield_objective,context,min_yield,max_yield,left,right,y,ok)
        out%status = qf_no_convergence
        if (.not. ok) return
        out = treasury_price(bond,settlement,y,convention)
    end function treasury_yield
end module qf_treasury_bond
