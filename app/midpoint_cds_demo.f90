program midpoint_cds_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_risky_bond, only: bond_survival_curve,make_bond_survival_curve
    use qf_midpoint_cds
    implicit none
    type(ois_discount_curve) :: disc
    type(bond_survival_curve) :: surv
    type(midpoint_cds_result) :: value
    type(cds_cash_settlement) :: cash
    integer :: ref,accrual(21),i
    real(dp) :: intensity
    ref=iso_day("2027-01-04")
    accrual=[(ref+i*91,i=0,20)]
    disc=make_ois_curve(accrual,exp(-.04_dp*(accrual-ref)/365))
    cash%upfront_day=ref+3
    print '(a)', 'Synthetic $10m protection buyer, five-year quarterly CDS, 100bp running, 40% recovery'
    print '(a)', 'Hazard (%)  Protection PV ($)  Running premium PV ($)  Fair spread (bp)  Fair upfront (%)'
    do i=1,3
        intensity=.015_dp*i
        surv=make_bond_survival_curve(accrual,exp(-intensity*(accrual-ref)/365))
        value=price_midpoint_cds(ref,ref,accrual,accrual(2:),1.e7_dp,.01_dp, &
                                 .40_dp,disc,surv,cds_buyer,.true.,.true.,cash=cash)
        if (value%status/=qf_ok) error stop 'CDS pricing failed'
        print '(f9.2,2f21.2,f19.2,f18.4)',intensity*100,value%protection_pv,value%premium_pv, &
              10000*value%fair_spread,100*value%fair_upfront
    end do
end program midpoint_cds_demo
