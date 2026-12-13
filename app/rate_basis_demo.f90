program rate_basis_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_schedule,make_ois_curve,ois_df
    use qf_rate_basis
    implicit none
    type(ois_discount_curve) :: overnight,discount,term
    type(basis_swap_terms) :: swap(2)
    type(basis_bootstrap_report) :: report
    type(basis_swap_result) :: quote,mispriced
    integer :: ref

    ref=iso_day('2027-01-04')
    overnight=make_ois_curve(ref+[0,90,180],[1._dp,.991_dp,.980_dp])
    discount=make_ois_curve(ref+[0,90,180],[1._dp,.991_dp,.979_dp])
    swap(1)=make_basis_swap_terms(make_ois_schedule(ref+[0,90],ref+[90],[.25_dp]), &
                                 ref+[0,90],ref+[90],ref+[0],ref+[90],[.25_dp],[.25_dp])
    swap(2)=make_basis_swap_terms(make_ois_schedule(ref+[0,180],ref+[180],[.5_dp]), &
                                 ref+[0,90,180],ref+[90,180],ref+[0,90],ref+[90,180],[.25_dp,.25_dp],[.25_dp,.25_dp])
    call bootstrap_term_basis_curve(swap,[.0040770979216997_dp,.0052087655955955_dp], &
                                    [basis_on_overnight,basis_on_overnight],overnight,discount,term,report)
    if (report%status/=qf_ok) error stop 'basis swap bootstrap failed'
    quote=price_rate_basis_swap(swap(2),overnight,term,discount,0._dp,basis_on_overnight)
    if (quote%status/=qf_ok) error stop 'basis swap pricing failed'
    mispriced=price_rate_basis_swap(swap(2),overnight,term,term,quote%fair_on_overnight,basis_on_overnight)
    if (mispriced%status/=qf_ok) error stop 'self-discounting comparison failed'
    print '(a)', 'Synthetic term projection from overnight-versus-term basis swaps'
    print '(a,2f12.8)', 'Term forecast factors at 90 and 180 days: ',ois_df(term,ref+[90,180])
    print '(a,f12.6)', '180-day fair basis on overnight leg (bp): ',1.e4_dp*quote%fair_on_overnight
    print '(a,f12.6)', '180-day fair basis on term leg (bp):      ',1.e4_dp*quote%fair_on_term
    print '(a,f10.4)', 'NPV if discounting with term curve ($1m): ',1.e6_dp*mispriced%npv
end program rate_basis_demo
