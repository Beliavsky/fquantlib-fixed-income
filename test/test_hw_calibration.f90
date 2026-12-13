program test_hw_calibration
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption, only: hw_payer,hw_receiver
    use qf_hw_calibration
    implicit none
    type(hw_short_rate), parameter :: model=hw_short_rate(.14_dp,.027_dp)
    type(hw_swaption_quote) :: train(8)
    type(hw_fit_result) :: fit
    real(dp) :: u
    integer :: i,j
    do i=1,8
        u=.5_dp*i
        train(i)%exercise=u-.2_dp
        train(i)%start=u
        train(i)%nominal=100
        train(i)%side=merge(hw_payer,hw_receiver,mod(i,2)==0)
        train(i)%pay_times=[(u+j,j=1,i+2)]
        train(i)%df_pay=exp(-.03_dp*train(i)%pay_times)
        train(i)%df_start=exp(-.03_dp*u)
        allocate(train(i)%coupon_cash(i+2),source=3._dp)
        train(i)%scale=.01_dp
        train(i)%premium=hw_swaption_quote_price(model,train(i))
    end do
    fit=hw_fit_swaptions(train)
    if (fit%status/=qf_ok.or.fit%local_rank/=2.or.fit%at_bound) error stop 'fit status'
    if (abs(fit%model%mean_reversion-.14_dp)>1.e-8_dp .or. abs(fit%model%volatility-.027_dp)>1.e-9_dp) error stop 'fit'
    fit=hw_fit_swaptions(train(:1))
    if (fit%local_rank/=1) error stop 'rank-one quote panel'
    train(1)%scale=0
    fit=hw_fit_swaptions(train)
    if (fit%status/=qf_invalid) error stop 'invalid scale'
end program test_hw_calibration
