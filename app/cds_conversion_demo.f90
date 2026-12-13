program cds_conversion_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_cds_conversion
    implicit none
    integer :: today,accrual(2),pay(1)
    type(ois_discount_curve) :: discount
    type(cds_conversion_result) :: answer
    today=iso_day('2027-01-04')
    accrual=today+[-30,90]
    pay=today+[90]
    discount=make_ois_curve(today+[0,100],[1._dp,exp(-.03_dp*100/365)])
    answer=convert_isda_cds_quote(cds_from_spread,.012042378040647948_dp,accrual(1),accrual,pay,today+3, &
                                  1.e7_dp,.01_dp,.4_dp,31._dp/360,discount)
    if (answer%status/=qf_ok) error stop 'CDS conversion failed'
    print '(a)', 'Synthetic $10m CDS with a 100bp coupon, 40% recovery, 31 days of accrued premium'
    print '(a,f13.6)', 'Conventional spread (bp): ',10000*answer%conventional_spread
    print '(a,f13.6)', 'Flat hazard (%):          ',100*answer%flat_hazard
    print '(a,f13.6)', 'Clean upfront (%):        ',100*answer%clean_upfront
    print '(a,f13.2)', 'Clean amount ($):         ',answer%clean_amount
    print '(a,f13.2)', 'Accrued premium ($):      ',answer%accrued_premium
    print '(a,f13.2)', 'Buyer-paid cash ($):       ',answer%settlement_cash
end program cds_conversion_demo
