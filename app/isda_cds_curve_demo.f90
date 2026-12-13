program isda_cds_curve_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: make_ois_curve,ois_discount_curve
    use qf_cds_curve, only: cds_curve_quote,cds_curve_result,cds_quote_upfront, &
                            bootstrap_isda_cds_curve,implied_isda_cds_quote
    implicit none
    type(cds_curve_quote) :: quotes(2),holdout
    type(cds_curve_result) :: fit
    type(ois_discount_curve) :: discount
    integer :: today,status
    real(dp) :: spread

    today=iso_day('2027-01-04')
    discount=make_ois_curve(today+[0,200],[1._dp,exp(-.03_dp*200/365)])
    quotes(1)%kind=cds_quote_upfront
    quotes(1)%protection_start=today+1
    quotes(1)%accrual=today+[0,90]
    quotes(1)%payment=today+[92]
    quotes(1)%running_coupon=.01_dp
    quotes(1)%cash%upfront_day=today+3
    quotes(1)%quote=-.0017435809102813063_dp
    quotes(2)%protection_start=today+1
    quotes(2)%accrual=today+[0,90,180]
    quotes(2)%payment=today+[92,180]
    quotes(2)%quote=.05801502455451559_dp
    fit=bootstrap_isda_cds_curve(quotes,discount,.4_dp)
    if (fit%status/=qf_ok) error stop 'ISDA curve fit failed'
    holdout=quotes(2)
    holdout%accrual=today+[0,90,120]
    holdout%payment=today+[92,120]
    call implied_isda_cds_quote(holdout,discount,fit%curve,.4_dp,spread,status)
    if (status/=qf_ok) error stop 'ISDA curve pricing failed'

    print '(a)', 'Synthetic mixed-quote ISDA credit curve'
    print '(a,2i7)', 'Pillar days:              ',fit%dates(2:)-today
    print '(a,2f12.6)', 'Annual segment hazards (%): ',100*fit%hazard
    print '(a,f12.6)', 'Held-out day-120 par spread (bp): ',10000*spread
end program isda_cds_curve_demo
