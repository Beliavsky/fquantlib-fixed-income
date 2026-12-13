program gsr_dual_calibration_demo
    use qf_equity, only: dp,qf_ok,qf_outside_bounds
    use qf_gsr
    implicit none
    type(gsr_dual_calibration_quote) :: q(2)
    type(gsr_calibration_result) :: fit
    real(dp), parameter :: rd=.025_dp,rp=log(1.04_dp),quotes(2)=[.364029107079_dp,.721251819728_dp]
    real(dp) :: s,u,e
    integer :: i
    do i=1,2
        e=real(i,dp)
        s=e+.25_dp
        u=s+1
        q(i)%side=gsr_receiver
        q(i)%exercise=e
        q(i)%nominal=100
        q(i)%premium=quotes(i)
        q(i)%pay_fixed=[u]
        q(i)%df_fixed=[exp(-rd*u)]
        q(i)%fixed_cash=[4._dp]
        q(i)%floating=[gsr_term_coupon(s,u,u,exp(-rp*s),exp(-rp*u),q(i)%df_fixed(1),1._dp,1._dp,0._dp)]
    end do
    fit=calibrate_gsr_dual_volatilities([real(dp)::],[.06_dp],q)
    if (fit%status/=qf_ok) error stop 'dual curve demo'
    print '(a)','Expiry   Premium / 100       Fitted sigma (%)'
    do i=1,2
        print '(f5.1,2f19.8)',q(i)%exercise,q(i)%premium,100*fit%sigma(i)
    end do
    q(1)%floating%projection_start=exp(-rd*1.25_dp)
    q(1)%floating%projection_end=exp(-rd*2.25_dp)
    fit=calibrate_gsr_dual_volatilities([real(dp)::],[.06_dp],q)
    if (fit%status/=qf_outside_bounds.or.fit%failed_quote/=1) error stop 'wrong curve demo'
    print '(a,f10.6,a)','Forecasting on the discount curve raises the first quote floor to ',fit%floor(1),' per 100.'
end program gsr_dual_calibration_demo
