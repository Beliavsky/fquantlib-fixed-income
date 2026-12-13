program cds_curve_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: make_ois_curve,ois_discount_curve
    use qf_cds_curve
    use qf_risky_bond, only: risky_bond_result,price_risky_bond
    implicit none
    type(cds_curve_quote) :: q(2),heldout
    type(cds_curve_result) :: fit
    type(ois_discount_curve) :: discount
    type(risky_bond_result) :: bond
    integer :: ref,j,status
    real(dp) :: fair
    ref=iso_day('2027-01-04')
    q(1)%protection_start=ref
    q(1)%accrual=[(ref+90*j,j=0,4)]
    q(1)%payment=q(1)%accrual(2:)
    q(1)%quote=.005944828295153039_dp
    q(2)%kind=cds_quote_upfront
    q(2)%protection_start=ref
    q(2)%accrual=[(ref+90*j,j=0,8)]
    q(2)%payment=q(2)%accrual(2:)
    q(2)%quote=.008668121194592036_dp
    q(2)%running_coupon=.01_dp
    q(2)%cash%upfront_day=ref+3
    discount=make_ois_curve(ref+[0,800],[1._dp,exp(-.037_dp*800/365)])
    fit=bootstrap_cds_curve(q,discount,.4_dp)
    if (fit%status/=qf_ok) error stop 'credit fit failed'
    print '(a)', 'Synthetic midpoint curve: 40% recovery, 59.4483bp running at day 360, 0.866812% upfront at day 720'
    print '(a,2f11.5)', 'Interval hazards (%): ',100*fit%hazard
    print '(a,2f11.5)', 'Pillar survival (%):  ',100*fit%survival(2:)
    heldout=q(1)
    heldout%accrual=[(ref+90*j,j=0,6)]
    heldout%payment=heldout%accrual(2:)
    call implied_cds_quote(heldout,discount,fit%curve,.4_dp,fair,status)
    if (status/=qf_ok) error stop 'held-out quote failed'
    print '(a,f12.6)', 'Held-out day-540 running spread (bp): ',10000*fair
    bond=price_risky_bond(ref,ref,ref+[180,360,540,720],[2._dp,2._dp,2._dp,2._dp], &
                         100._dp,100._dp,.4_dp,discount,fit%curve)
    if (bond%status/=qf_ok) error stop 'bond failed'
    print '(a,f12.6)', 'Two-year 4% risky bond price per 100: ',bond%npv
end program cds_curve_demo
