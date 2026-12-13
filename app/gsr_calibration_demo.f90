program gsr_calibration_demo
    use qf_equity, only: dp,qf_ok,qf_outside_bounds
    use qf_gsr
    implicit none
    real(dp), parameter :: knots(2)=[1._dp,2._dp],kappa(3)=[.04_dp,.04_dp,.09_dp]
    type(gsr_model) :: truth
    type(gsr_calibration_quote) :: q(3)
    type(gsr_calibration_result) :: fit
    type(gsr_swaption_result) :: p
    integer :: i
    truth=make_gsr_model(knots,kappa,[.011_dp,.017_dp,.009_dp])
    do i=1,3
        q(i)%exercise=real(i,dp)
        q(i)%start=q(i)%exercise
        q(i)%pay_times=q(i)%start+[.5_dp,1._dp,1.5_dp,2._dp]
        q(i)%df_pay=exp(-.03_dp*q(i)%pay_times)
        q(i)%df_start=exp(-.03_dp*q(i)%start)
        q(i)%coupons=spread(100*(exp(.015_dp)-1),1,4)
        q(i)%nominal=100
        p=gsr_swaption(truth,q(i)%side,q(i)%exercise,q(i)%start,q(i)%pay_times,q(i)%df_start, &
                       q(i)%df_pay,q(i)%nominal,q(i)%coupons)
        if (p%status/=qf_ok) error stop 'demo quotes'
        q(i)%premium=p%price
    end do
    fit=calibrate_gsr_volatilities(knots,kappa,q)
    if (fit%status/=qf_ok) error stop 'demo fit'
    print '(a)','Expiry     Quote per 100   Fitted sigma (%)    Residual'
    do i=1,3
        print '(f5.1,2f17.8,es16.4)',q(i)%exercise,q(i)%premium,100*fit%sigma(i),fit%residual(i)
    end do
    q(2)%premium=.01_dp
    fit=calibrate_gsr_volatilities(knots,kappa,q)
    if (fit%status/=qf_outside_bounds.or.fit%failed_quote/=2) error stop 'expected infeasible quote'
    print '(a,f9.6,a)','Quote of 0.01 at year 2 is below its floor of ',fit%floor(2),' per 100.'
end program gsr_calibration_demo
