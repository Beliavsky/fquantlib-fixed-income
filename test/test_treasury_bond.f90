program test_treasury_bond
    use qf_equity, only: dp, qf_ok, qf_expired, qf_invalid, qf_outside_bounds
    use qf_dates, only: iso_day
    use qf_treasury_bond
    implicit none
    type(treasury_bond) :: bond
    type(treasury_bond_result) :: p, p0, p1, p2
    integer, allocatable :: days(:)
    real(dp), allocatable :: amounts(:)
    integer :: d,k,convention
    real(dp), parameter :: h=1.0e-4_dp
    real(dp) :: y
    bond = make_treasury_bond('1985-11-15','1995-11-15',0.095_dp)
    d = iso_day('1985-11-29')
    p = treasury_price(bond,d,.0954_dp,bond_treasury_auction)
    if (p%status /= qf_ok .or. abs(p%clean-99.730918_dp)>=0.5e-6_dp) error stop 'Treasury Appendix B reopening'
    p0 = treasury_price(bond,d,.0954_dp,bond_compounded)
    if (abs(p0%clean-99.738572757954_dp)>1.0e-10_dp) error stop 'compounded convention'
    call treasury_cashflows(bond,days,amounts)
    if (size(days) /= 20 .or. sum(amounts) /= 195.0_dp) error stop 'coupon schedule and redemption'

    bond = make_treasury_bond('2024-02-29','2034-02-28',0.04_dp)
    call treasury_cashflows(bond,days,amounts)
    if (size(days) /= 20) error stop 'end of month dates'
    if (days(1)/=iso_day('2024-08-31') .or. days(8)/=iso_day('2028-02-29')) error stop 'leap roll'
    d = iso_day('2026-08-31')
    p = treasury_price(bond,d,0.04_dp,bond_compounded)
    p0 = treasury_price(bond,d-1,0.04_dp,bond_compounded)
    p1 = treasury_price(bond,d+1,0.04_dp,bond_compounded)
    if (p%accrued/=0.0_dp .or. abs(p%clean-100.0_dp)>2.0e-12_dp) error stop 'settlement coupon excluded'
    if (p0%accrued<1.98_dp .or. p1%accrued>0.02_dp) error stop 'accrual reset'
    do convention = bond_compounded,bond_treasury_auction
        do k = -1,2
            y = k*0.035_dp
            p = treasury_price(bond,d+7,y,convention)
            p0 = treasury_yield(bond,d+7,p%clean,convention)
            if (p0%status/=qf_ok .or. abs(p0%yield-y)>1.0e-12_dp) error stop 'yield round trip'
            p1 = treasury_price(bond,d+7,y-h,convention)
            p2 = treasury_price(bond,d+7,y+h,convention)
            if (abs((p1%dirty-p2%dirty)/2-p%dv01)>1.0e-7_dp) error stop 'DV01 derivative'
            if (abs((p2%dirty-2*p%dirty+p1%dirty)/(h*h*p%dirty)-p%convexity)>3.0e-5_dp) &
                error stop 'convexity derivative'
        end do
    end do
    p = treasury_price(bond,days(20),0.04_dp,bond_compounded)
    if (p%status /= qf_expired) error stop 'expired status'
    p = treasury_yield(bond,d,1.e100_dp,bond_compounded)
    if (p%status /= qf_outside_bounds) error stop 'outside priced range'
    bond = make_treasury_bond('2024-03-01','2034-02-28',0.04_dp)
    p = treasury_price(bond,d,0.04_dp,bond_compounded)
    if (p%status /= qf_invalid) error stop 'stub rejected'
end program test_treasury_bond
