program test_hw_swaption
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption
    implicit none
    type(hw_short_rate) :: model
    type(hw_swaption_result) :: p,r
    real(dp), parameter :: t(5)=[3.25_dp,4.25_dp,5.25_dp,6.25_dp,7.25_dp], coupon(5)=1.0_dp
    real(dp) :: df(5),d0
    model=hw_short_rate(.12_dp,.015_dp)
    df=exp(.005_dp*t)
    d0=exp(.005_dp*2.25_dp)
    p=hw_jamshidian_swaption(model,hw_payer,2.0_dp,2.25_dp,t,d0,df,100._dp,coupon)
    r=hw_jamshidian_swaption(model,hw_receiver,2.0_dp,2.25_dp,t,d0,df,100._dp,coupon)
    if (p%status/=qf_ok .or. r%status/=qf_ok) error stop 'decomposition'
    if (abs(p%price-.506489145575_dp)>2.e-10_dp .or. abs(r%price-8.199757662824_dp)>2.e-10_dp) &
        error stop 'independent forward-start negative curve fixture'
    if (abs(p%price-r%price-p%payer_swap_pv)>2.e-12_dp) error stop 'swaption parity'
    model%volatility=0
    r=hw_jamshidian_swaption(model,hw_receiver,2.0_dp,2.25_dp,t,d0,df,100._dp,coupon)
    if (r%status/=qf_ok .or. abs(r%price+r%payer_swap_pv)>1.e-13_dp) error stop 'deterministic option'
    p=hw_jamshidian_swaption(model,hw_payer,2.0_dp,2.25_dp,t,d0,df,100._dp,-coupon)
    if (p%status/=qf_invalid) error stop 'signed cashflows out of scope'
end program test_hw_swaption
