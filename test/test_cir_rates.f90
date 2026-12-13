program test_cir_rates
    use qf_equity, only: dp,qf_call,qf_put,qf_ok
    use qf_cir_rates
    implicit none
    type(cir_short_rate) :: model
    type(cir_bond_option_result) :: c,p,x
    real(dp) :: d0,d1,expected
    model=cir_short_rate(.03_dp,.07_dp,.21_dp,.14_dp)
    d0=cir_zero_bond(model,1.0_dp)
    d1=cir_zero_bond(model,5.0_dp)
    c=cir_bond_option(model,qf_call,.84_dp,1._dp,5._dp)
    p=cir_bond_option(model,qf_put,.84_dp,1._dp,5._dp)
    if (c%status/=qf_ok .or. p%status/=qf_ok .or. abs(c%price-p%price-(d1-.84_dp*d0))>2.e-14_dp) error stop 'parity'
    x=cir_bond_option(model,qf_call,.84_dp*(.91_dp/d1)/(1.01_dp/d0),1._dp,5._dp,1.01_dp,.91_dp)
    if (x%status/=qf_ok .or. abs(x%price-c%price*.91_dp/d1)>2.e-14_dp) error stop 'deterministic market curve shift'
    model%volatility=0
    expected=exp(-.07_dp*5+(.07_dp-.03_dp)*(1-exp(-.21_dp*5))/.21_dp)
    d1=cir_zero_bond(model,5._dp)
    if (abs(expected-d1)>1.e-14_dp) error stop 'zero volatility discount'
    d1=cir_zero_bond(model,1.e-7_dp)
    if (abs(d1-(1-.03_dp*1.e-7_dp))>2.e-16_dp) error stop 'short time discount'
    model%volatility=.24_dp
    x=cir_bond_option(model,qf_put,.95_dp,2._dp,8._dp)
    if (x%status/=qf_ok .or. x%price<=0) error stop 'Feller-violating option'
end program test_cir_rates
