program exponential_spline_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_treasury_fit
    implicit none
    integer :: i,ref
    real(dp) :: t,x
    type(treasury_fit_quote) :: quote(10)
    type(treasury_spline_result) :: fit
    ref=iso_day('2026-12-12')
    do i=1,10
        t=real(2*i,dp)
        x=exp(-.045_dp*t)
        quote(i)=make_treasury_fit_quote(ref,[ref+365*2*i],[100._dp],100*x*(.75_dp+.15_dp*x+.10_dp*x*x),0._dp)
    end do
    fit=fit_treasury_exponential_splines(ref,quote,3,decay_range=[.023_dp,.079_dp],horizon=25._dp)
    if (fit%status/=qf_ok) error stop 'spline fit'
    print '(a,f12.8,a,f12.8)', 'Decay: ',fit%curve%kappa,', 20Y zero: ',fitted_zero(fit%curve,20._dp)
end program exponential_spline_demo
