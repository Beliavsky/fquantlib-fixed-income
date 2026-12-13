program test_g2_rates
    use qf_equity, only: dp,qf_ok,qf_call,qf_put,qf_invalid
    use qf_hw_bond, only: hw_short_rate,hw_bond_option,hw_bond_option_result
    use qf_hw_swaption, only: hw_jamshidian_swaption,hw_swaption_result,hw_payer,hw_receiver
    use qf_g2_rates
    implicit none
    type(g2_short_rate) :: model,other
    type(hw_bond_option_result) :: c,p
    type(g2_swaption_result) :: pay,rec,swapped
    type(hw_swaption_result) :: hw
    real(dp), parameter :: ts(4)=[3._dp,4._dp,5._dp,6._dp], coupons(4)=2.5_dp
    real(dp) :: dfs(4),d0
    model=g2_short_rate(.09_dp,.016_dp,.31_dp,.025_dp,-.5_dp)
    c=g2_bond_option(model,qf_call,.96_dp,1.0_dp,3.0_dp,.98_dp,.94_dp)
    p=g2_bond_option(model,qf_put,.96_dp,1.0_dp,3.0_dp,.98_dp,.94_dp)
    if (c%status/=qf_ok .or. abs(c%price-p%price-(.94_dp-.98_dp*.96_dp))>1.e-14_dp) error stop 'bond parity'
    dfs=exp(-.025_dp*ts)
    d0=exp(-.025_dp*2.5_dp)
    pay=g2_swaption(model,hw_payer,2._dp,2.5_dp,ts,d0,dfs,100._dp,coupons)
    rec=g2_swaption(model,hw_receiver,2._dp,2.5_dp,ts,d0,dfs,100._dp,coupons)
    if (pay%status/=qf_ok .or. rec%status/=qf_ok) error stop 'G2 quadrature'
    if (abs(pay%price-rec%price-pay%payer_swap_pv)>1.e-12_dp) error stop 'swaption parity'
    other=g2_short_rate(model%b,model%eta,model%a,model%sigma,model%rho)
    swapped=g2_swaption(other,hw_payer,2._dp,2.5_dp,ts,d0,dfs,100._dp,coupons)
    if (swapped%status/=qf_ok .or. abs(pay%price-swapped%price)>1.e-10_dp) error stop 'factor permutation invariance'
    other%eta=0
    pay=g2_swaption(other,hw_payer,2._dp,2.5_dp,ts,d0,dfs,100._dp,coupons)
    hw=hw_jamshidian_swaption(hw_short_rate(other%a,other%sigma),hw_payer,2._dp,2.5_dp,ts,d0,dfs,100._dp,coupons)
    if (pay%status/=qf_ok .or. abs(pay%price-hw%price)>1.e-12_dp) error stop 'one-factor limit'
    other=g2_short_rate(.07_dp,.015_dp,.07_dp,.015_dp,-1._dp)
    pay=g2_swaption(other,hw_payer,2._dp,2.5_dp,ts,d0,dfs,100._dp,coupons)
    if (pay%status/=qf_ok .or. abs(pay%price-max(0._dp,pay%payer_swap_pv))>1.e-12_dp) error stop 'cancelling factors'
    other%rho=1.01_dp
    p=g2_bond_option(other,qf_put,.96_dp,1.0_dp,3.0_dp,.98_dp,.94_dp)
    if (p%status/=qf_invalid) error stop 'invalid correlation'
end program test_g2_rates
