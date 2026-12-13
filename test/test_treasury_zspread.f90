program test_treasury_zspread
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_dates, only: iso_day
    use qf_treasury_curve
    implicit none
    type(treasury_curve_quote) :: training(2), target, generic
    type(treasury_discount_curve) :: curve
    type(treasury_curve_report) :: report
    type(treasury_zspread_result) :: result
    real(dp) :: dirty, dv, p1,p2
    integer :: s,j
    real(dp), parameter :: spreads(3)=[-0.025_dp,0.0_dp,0.012_dp]
    s=iso_day('2026-02-15')
    training(1)=treasury_bill_quote(s,s+90,99.0_dp)
    training(2)=treasury_bill_quote(s,s+360,94.0_dp)
    call bootstrap_treasury_curve(s,training,curve,report)
    if (report%status/=qf_ok) error stop 'curve'
    result=treasury_zspread(curve,training(1))
    if (result%status/=qf_ok .or. abs(result%spread)>1.e-12_dp) error stop 'training zero spread'
    generic=make_treasury_curve_quote(s,[s+70,s+250],[3.0_dp,105.0_dp],100.0_dp)
    do j=1,size(spreads)
        dirty=treasury_spread_dirty(curve,generic,spreads(j))
        target=make_treasury_curve_quote(s,[s+70,s+250],[3.0_dp,105.0_dp],dirty)
        result=treasury_zspread(curve,target)
        if (result%status/=qf_ok .or. abs(result%spread-spreads(j))>1.e-12_dp) error stop 'known spread'
        if (abs(result%price_residual)>1.e-11_dp) error stop 'fitted price'
        p1=treasury_spread_dirty(curve,target,spreads(j)-0.0001_dp)
        p2=treasury_spread_dirty(curve,target,spreads(j)+0.0001_dp)
        dv=(p1-p2)/2
        if (abs(result%spread_dv01-dv)>1.e-10_dp) error stop 'spread DV01'
    end do
    target=treasury_bill_quote(s,s+361,94.0_dp)
    result=treasury_zspread(curve,target)
    if (result%status/=qf_invalid .or. .not. ieee_is_nan(result%spread)) error stop 'no extrapolation'
    target=treasury_bill_quote(s+1,s+359,94.0_dp)
    result=treasury_zspread(curve,target)
    if (result%status/=qf_invalid) error stop 'reject settlement mismatch'
end program test_treasury_zspread
