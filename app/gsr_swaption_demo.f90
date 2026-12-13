program gsr_swaption_demo
    use qf_equity, only: dp,qf_ok
    use qf_gsr
    implicit none
    type(gsr_model) :: full,frozen
    type(gsr_swaption_result) :: p,r,approx
    real(dp), parameter :: e=1.75_dp,start=2._dp,rate=.035_dp
    real(dp), parameter :: pay(4)=[2.5_dp,3._dp,3.5_dp,4._dp],coupons(4)=[2._dp,2._dp,2._dp,2._dp]
    full=make_gsr_model([1._dp,2.25_dp],[0._dp,.13_dp,.04_dp],[.010_dp,.018_dp,.006_dp])
    frozen=make_gsr_model([1._dp],[0._dp,.13_dp],[.010_dp,.018_dp])
    p=gsr_swaption(full,gsr_payer,e,start,pay,exp(-rate*start),exp(-rate*pay),100._dp,coupons)
    r=gsr_swaption(full,gsr_receiver,e,start,pay,exp(-rate*start),exp(-rate*pay),100._dp,coupons)
    approx=gsr_swaption(frozen,gsr_payer,e,start,pay,exp(-rate*start),exp(-rate*pay),100._dp,coupons)
    if (p%status/=qf_ok.or.r%status/=qf_ok.or.approx%status/=qf_ok) error stop 'GSR pricing failed'
    print '(a)', 'European synthetic forward-starting rate swaption; prices per 100 notional'
    print '(a,2f14.9)', 'Payer and receiver premiums:      ',p%price,r%price
    print '(a,f14.9)', 'Payer with reversion frozen:     ',approx%price
    print '(a,f14.9)', 'Variance at expiry (both models): ',p%expiry_variance
end program gsr_swaption_demo
