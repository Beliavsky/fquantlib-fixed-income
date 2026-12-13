program optionlet_atm_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_market_capfloor, only: optionlet_terms,capfloor_normal
    use qf_optionlet_atm
    implicit none
    type(optionlet_terms) :: terms(2)
    type(ois_discount_curve) :: curve
    type(atm_optionlet_surface) :: surface
    type(atm_fit_report) :: report
    integer :: a,i
    real(dp) :: base(2,2)
    a=iso_day("2027-01-15")
    curve=make_ois_curve([a,a+1000],[1._dp,1._dp])
    terms(1)=optionlet_terms(a+365,a+450,490000._dp,1._dp,1._dp,0._dp,.02_dp,1._dp,.false.)
    terms(2)=optionlet_terms(a+730,a+820,490000._dp,1._dp,1._dp,0._dp,.02_dp,2._dp,.false.)
    base(1,:)=.006_dp
    base(2,:)=.008_dp
    call fit_atm_optionlet_surface(terms,curve,[.01_dp,.03_dp],base,[1,2],[.007_dp,.010_dp], &
                                  capfloor_normal,surface,report)
    if (report%status/=atm_conflicting_node) error stop "expected repeated-strike conflict"
    print '(a,2f12.6)',"Conflicting first-row ATM normal vols (bp): ",1.e4_dp*report%existing_vol,1.e4_dp*report%requested_vol
    terms(2)%index_rate=.03_dp
    call fit_atm_optionlet_surface(terms,curve,[.01_dp,.035_dp],base,[1,2],[.007_dp,.010_dp], &
                                  capfloor_normal,surface,report)
    if (report%status/=qf_ok) error stop "expected distinct-strike fit"
    print '(a)',"Quote  ATM strike (%)  Additive spread (bp)   Cap PV     Repricing error"
    do i=1,2
        print '(i4,2f18.6,f12.2,es17.6)',i,100*report%strikes(i),1.e4_dp*report%spreads(i), &
                                        report%target_price(i),report%repricing_error(i)
    end do
end program optionlet_atm_demo
