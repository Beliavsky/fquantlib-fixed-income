program bk_calibration_demo
    use qf_equity, only: dp,qf_ok,qf_call
    use qf_hw_callable, only: bk_short_rate
    use qf_bk_calibration
    implicit none
    real(dp), parameter :: t(5)=[0._dp,1._dp,3._dp,7._dp,12._dp]
    type(bk_swaption_quote) :: q(4)
    type(bk_short_rate), parameter :: truth=bk_short_rate(.11_dp,.25_dp)
    type(bk_fit_result) :: fit
    real(dp) :: d(5)
    integer :: i,j,n
    d=exp(-.03_dp*t)
    do i=1,4
        n=3+i
        q(i)%times=[(real(i+j-1,dp),j=1,n)]
        allocate(q(i)%coupons(n),source=.0305_dp)
        q(i)%coupons(1)=0
        allocate(q(i)%exercise(n),source=.false.)
        q(i)%exercise(1)=.true.
        q(i)%side=qf_call
        q(i)%premium=bk_swaption_quote_price(truth,t,d,q(i),32)
        q(i)%scale=.01_dp
    end do
    fit=bk_fit_swaptions(t,d,q,32)
    if (fit%status/=qf_ok) error stop 'BK calibration demo'
    print '(a,2f12.8)', 'Mean reversion, log-rate volatility ',fit%model%mean_reversion,fit%model%log_rate_volatility
    print '(a,i0,a,es12.4)', 'Local rank ',fit%rank,', scaled premium RMS ',fit%scaled_rms
end program bk_calibration_demo
