program treasury_fit_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_treasury_bond, only: treasury_bond,make_treasury_bond
    use qf_treasury_fit
    implicit none
    integer, parameter :: maturities(12)=[1,2,3,4,5,6,8,10,12,16,22,30]
    integer :: ref,settle,i
    character(10) :: maturity
    type(treasury_bond) :: bond
    type(treasury_fit_quote) :: quotes(size(maturities)),spec
    type(treasury_fit_result) :: fit
    type(fitted_treasury_curve) :: truth

    ref=iso_day('2026-02-10')
    settle=iso_day('2026-02-12')
    truth=fitted_treasury_curve(fit_svensson,ref,[.041_dp,-.035_dp,.033_dp,-.026_dp],[1.15_dp,5.8_dp])
    do i=1,size(maturities)
        write(maturity,'(i4.4,a)') 2025+maturities(i),'-09-15'
        bond=make_treasury_bond('2025-09-15',maturity,.013_dp+.002_dp*i)
        spec=treasury_fit_bond_quote(bond,settle,100._dp)
        quotes(i)=treasury_fit_bond_quote(bond,settle,fitted_clean_price(truth,spec))
    end do
    fit=fit_treasury_curve(fit_svensson,ref,quotes)
    if (fit%status/=qf_ok.or.fit%weighted_rmse>1.e-7_dp) error stop 'Treasury fit did not converge'
    print '(a)', 'Svensson clean-price fit to twelve synthetic Treasury bonds'
    print '(a,f12.7)', '10-year continuous zero (%): ',100*fitted_zero(fit%curve,10._dp)
    print '(a,2f12.7)', 'Decay times (years):          ',fit%curve%tau
    print '(a,es12.4)', 'Max clean price residual:     ',fit%max_abs_price_error
    print '(a,i0,a,l1)', 'Local rank: ',fit%rank,', weak identification: ',fit%weak_identification
end program treasury_fit_demo
