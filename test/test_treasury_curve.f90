program test_treasury_curve
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use qf_equity, only: dp, qf_ok, qf_invalid, qf_outside_bounds
    use qf_dates, only: iso_day
    use qf_treasury_bond, only: treasury_bond, make_treasury_bond
    use qf_treasury_curve
    implicit none
    type(treasury_curve_quote) :: q(3),dup(2)
    type(treasury_discount_curve) :: curve
    type(treasury_curve_report) :: report
    type(treasury_bond) :: bond
    integer :: s
    integer, allocatable :: days(:)
    real(dp), allocatable :: df(:)
    real(dp) :: bill_price,target
    s=iso_day('2026-02-15')
    bill_price=treasury_bill_discount_price(s,s+90,0.04_dp)
    if (abs(bill_price-99.0_dp)>1.e-13_dp) error stop 'bank discount basis'
    q(2)=treasury_bill_quote(s,s+90,bill_price)
    q(1)=treasury_bill_quote(s,s+180,98.0_dp)
    target=3.0_dp*0.99_dp+4.0_dp*sqrt(0.98_dp*0.9_dp)+100.0_dp*0.9_dp
    q(3)=make_treasury_curve_quote(s,[s+90,s+270,s+360],[3.0_dp,4.0_dp,100.0_dp],target)
    call bootstrap_treasury_curve(s,q,curve,report)
    if (report%status/=qf_ok .or. report%max_abs_repricing_error>1.e-11_dp) error stop 'bootstrap'
    call treasury_curve_nodes(curve,days,df)
    if (any(days/=[s,s+90,s+180,s+360])) error stop 'sort dates'
    if (maxval(abs(df-[1.0_dp,0.99_dp,0.98_dp,0.9_dp]))>1.e-13_dp) error stop 'recover nodes'
    if (abs(treasury_curve_df(curve,s+270)-sqrt(0.98_dp*0.9_dp))>1.e-13_dp) error stop 'off-pillar interpolation'
    if (.not. ieee_is_nan(treasury_curve_df(curve,s+361))) error stop 'no extrapolation'
    if (.not. ieee_is_nan(treasury_curve_zero(curve,s))) error stop 'no zero at time zero'
    dup=[q(2),q(2)]
    call bootstrap_treasury_curve(s,dup,curve,report)
    if (report%status/=qf_invalid .or. report%failed_input/=2) error stop 'duplicate pillar'
    if (.not. ieee_is_nan(treasury_curve_df(curve,s))) error stop 'no partial curve'
    dup(2)=make_treasury_curve_quote(s,[s+90,s+180],[5.0_dp,100.0_dp],4.0_dp)
    call bootstrap_treasury_curve(s,dup,curve,report)
    if (report%status/=qf_outside_bounds .or. report%failed_input/=2) error stop 'impossible instrument'
    dup(2)=treasury_bill_quote(s+1,s+180,98.0_dp)
    call bootstrap_treasury_curve(s,dup,curve,report)
    if (report%status/=qf_invalid) error stop 'mixed settlement'
    bond=make_treasury_bond('2025-02-15','2027-02-15',0.04_dp)
    dup(1)=treasury_bill_quote(s,s+80,100.1_dp)
    dup(2)=treasury_coupon_quote(bond,s,104.3_dp)
    call bootstrap_treasury_curve(s,dup,curve,report)
    if (report%status/=qf_ok .or. report%rising_discount_segments/=2) error stop 'negative rates'
    if (abs(treasury_curve_dirty(curve,dup(2))-104.3_dp)>1.e-11_dp) error stop 'coupon on settlement excluded'
end program test_treasury_curve
