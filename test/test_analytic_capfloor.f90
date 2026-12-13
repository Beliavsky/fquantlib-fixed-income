program test_analytic_capfloor
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid
    use qf_hw_bond, only: hw_short_rate
    use qf_g2_rates, only: g2_short_rate
    use qf_analytic_capfloor
    implicit none
    type(rate_optionlet) :: period
    type(rate_optionlet_result) :: cap,floor,g2
    type(hw_short_rate) :: model
    period=rate_optionlet(3._dp,3.5_dp,.5_dp,100._dp,1.2_dp,1.01_dp,1.009_dp)
    model=hw_short_rate(.10_dp,.022_dp)
    cap=analytic_optionlet(model,period,qf_call,-.015_dp)
    floor=analytic_optionlet(model,period,qf_put,-.015_dp)
    if (cap%status/=qf_ok .or. floor%status/=qf_ok) error stop 'signed strike'
    if (abs(cap%price-floor%price-cap%linear_pv)>2.e-13_dp) error stop 'cap floor parity'
    g2=analytic_optionlet(g2_short_rate(.10_dp,.022_dp,.30_dp,0._dp,.4_dp),period,qf_call,-.015_dp)
    if (g2%status/=qf_ok .or. abs(cap%price-g2%price)>2.e-13_dp) error stop 'G2 one-factor limit'
    cap=analytic_optionlet(model,period,qf_call,-2._dp)
    if (abs(cap%price-121.2_dp)>1.e-12_dp) error stop 'certain payoff'
    period%reset=-.1_dp
    floor=known_rate_optionlet(period,qf_put,-.005_dp,-.025_dp)
    if (floor%status/=qf_ok .or. abs(floor%price-1.2108_dp)>1.e-12_dp) error stop 'realized fixing'
    cap=analytic_optionlet(model,period,qf_call,.03_dp)
    if (cap%status/=qf_invalid) error stop 'historical fixing required'
end program test_analytic_capfloor
