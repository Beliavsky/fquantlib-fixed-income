program isda_cds_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_risky_bond, only: bond_survival_curve,make_bond_survival_curve
    use qf_isda_cds
    implicit none
    type(ois_discount_curve) :: discount
    type(bond_survival_curve) :: credit
    type(isda_cds_result) :: p,x
    type(cds_cash_settlement) :: cash
    integer :: ref
    real(dp), parameter :: face=1.e7_dp
    ref=iso_day('2027-01-04')
    cash%upfront_day=ref+3
    discount=make_ois_curve(ref+[0,28,91],[1._dp,exp(-.02_dp*28/365),exp(-(.02_dp*28+.065_dp*63)/365)])
    credit=make_bond_survival_curve(ref+[0,61,91],[1._dp,exp(-.01_dp*61/365),exp(-(.01_dp*61+.08_dp*30)/365)])
    p=price_isda_cds(ref,ref+[0,90],ref+[90],face,.01_dp,.4_dp,discount,credit,cds_buyer,cash=cash)
    if (p%status/=qf_ok) error stop 'ISDA CDS price failed'
    print '(a)', 'Synthetic 90-day buyer CDS, $10m notional, 100bp coupon, 40% recovery'
    print '(a,f12.6)', 'Fair running spread (bp): ',10000*p%fair_spread
    print '(a,f12.6)', 'Fair upfront (%):        ',100*p%fair_upfront
    print '(a,f12.2)', 'NPV ($):                 ',p%npv
    discount=make_ois_curve(ref+[0,3651],[1._dp,exp(.05_dp*3651/365)])
    credit=make_bond_survival_curve(ref+[0,3651],[1._dp,exp(-.0025_dp*3651/365)])
    p=price_isda_cds(ref,ref+[0,3650],ref+[3650],face,.01_dp,.4_dp,discount,credit,cds_buyer)
    x=price_isda_cds(ref,ref+[0,3650],ref+[3650],face,.01_dp,.4_dp,discount,credit,cds_buyer,exact_integration=.true.)
    if (p%status/=qf_ok.or.x%status/=qf_ok) error stop 'stress failed'
    print '(a,2f13.2)', 'Extreme negative-rate stress, protection PV ($), QuantLib-compatible and exact: ', &
          p%protection_pv,x%protection_pv
end program isda_cds_demo
