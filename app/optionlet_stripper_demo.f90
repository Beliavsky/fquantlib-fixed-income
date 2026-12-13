program optionlet_stripper_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_market_capfloor, only: capfloor_normal,optionlet_terms
    use qf_optionlet_stripper
    implicit none
    type(ois_discount_curve) :: curve
    type(optionlet_terms) :: terms(4)
    type(optionlet_strip_result) :: r
    real(dp) :: term(4,1)
    integer :: a,i
    a=iso_day("2027-01-15")
    curve=make_ois_curve([a,a+700],[1._dp,.96_dp])
    do i=1,4
        terms(i)=optionlet_terms(a+90*i,a+90*(i+1),1.e6_dp,.25_dp,1._dp,0._dp,.03_dp,90*i/365._dp,.false.)
    end do
    term(:,1)=[.006_dp,.007_dp,.008_dp,.009_dp]
    call strip_optionlet_vols(terms,curve,[.03_dp],term,capfloor_normal,r)
    if (r%status/=qf_ok) error stop "strip calibration failed"
    print '(a)',"Synthetic ATM normal cap vols; each term adds one quarterly optionlet."
    print '(a)',"Term   Quoted vol (bp)   Optionlet vol (bp)      Cap PV"
    do i=1,4
        print '(i4,3f19.4)', i, 1.e4_dp*term(i,1), 1.e4_dp*r%volatility(i,1),r%term_price(i,1)
    end do
end program optionlet_stripper_demo
