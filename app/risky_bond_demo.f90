program risky_bond_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_risky_bond
    implicit none
    integer :: ref,days(6),i
    real(dp),parameter :: rates(*)=[0._dp,.025_dp,.15_dp],face=1000._dp,recovery=.4_dp,rate=.04_dp
    real(dp) :: exact_recovery
    type(ois_discount_curve) :: disc
    type(bond_survival_curve) :: surv
    type(risky_bond_result) :: p

    ref=iso_day("2027-01-04")
    days=[(ref+365*i,i=0,5)]
    disc=make_ois_curve(days,exp(-rate*real(days-ref,dp)/365))
    print '(a)',"Synthetic five-year 5% coupon bond, $1,000 face, 40% recovery, flat 4% rate"
    print '(a)',"Hazard (%)  Default by 5Y (%)    Bond PV      Recovery PV (midpoint / exact)"
    do i=1,size(rates)
        surv=make_bond_survival_curve(days,exp(-rates(i)*real(days-ref,dp)/365))
        p=price_risky_bond(ref,ref,days(2:),[50._dp,50._dp,50._dp,50._dp,50._dp],face,100._dp,recovery,disc,surv)
        if (p%status/=qf_ok) error stop "bond unavailable"
        exact_recovery=face*recovery*rates(i)/(rate+rates(i))*(1-exp(-5*(rate+rates(i))))
        print '(f10.2,f19.2,f13.2,3x,f12.4,a,f12.4)',100*rates(i),100*(1-exp(-5*rates(i))),p%npv,p%recovery_pv, &
            " / ",exact_recovery
    end do
end program risky_bond_demo
