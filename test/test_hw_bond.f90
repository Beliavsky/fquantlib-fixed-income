program test_hw_bond
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,black_price
    use qf_hw_bond
    use qf_dates, only: iso_day
    use qf_treasury_curve
    implicit none
    type(hw_short_rate) :: model
    type(hw_bond_option_result) :: c,p,x
    type(treasury_curve_quote) :: quote(2)
    type(treasury_discount_curve) :: curve
    type(treasury_curve_report) :: report
    real(dp) :: v,b,ve,y
    integer :: s

    model=hw_short_rate(.10_dp,.025_dp)
    b=(1-exp(-.1_dp*5))/.1_dp
    ve=.025_dp*b*exp(-.1_dp*3)*sqrt((1-exp(-.4_dp))/.2_dp)
    c=hw_bond_option(model,qf_call,.80_dp,2.0_dp,5.0_dp,10.0_dp,.85_dp,.68_dp)
    p=hw_bond_option(model,qf_put,.80_dp,2.0_dp,5.0_dp,10.0_dp,.85_dp,.68_dp)
    if (c%status/=qf_ok .or. p%status/=qf_ok) error stop 'valid deferred delivery'
    if (abs(c%total_stddev-ve)>2.e-15_dp) error stop 'deferred volatility'
    if (abs(c%price-p%price-(.68_dp-.85_dp*.8_dp))>2.e-15_dp) error stop 'parity'
    if (abs(c%price-black_price(qf_call,.68_dp,.85_dp*.8_dp,1.0_dp,ve))>2.e-15_dp) error stop 'deferred price'
    v=hw_conditional_bond(model,0.0_dp,10.0_dp,0.0_dp,1.0_dp,.68_dp)
    if (abs(v-.68_dp)>2.e-15_dp) error stop 'initial curve fit'
    v=hw_conditional_bond(model,2.0_dp,2.0_dp,.5_dp,.94_dp,.94_dp)
    if (abs(v-1.0_dp)>2.e-15_dp) error stop 'redemption'
    model%mean_reversion=0
    x=hw_bond_option(model,qf_call,.72_dp,2.0_dp,2.0_dp,10.0_dp,.94_dp,.68_dp)
    if (abs(x%total_stddev-.025_dp*8*sqrt(2.0_dp))>2.e-15_dp) error stop 'zero mean reversion'
    model%mean_reversion=1.0e-15_dp
    c=hw_bond_option(model,qf_call,.72_dp,2.0_dp,2.0_dp,10.0_dp,.94_dp,.68_dp)
    if (abs(c%price-x%price)>2.e-15_dp) error stop 'near zero stability'
    model%volatility=0
    x=hw_bond_option(model,qf_call,.95_dp,2.0_dp,2.0_dp,2.0_dp,.94_dp,.94_dp)
    if (x%total_stddev/=0.0_dp .or. abs(x%price-.05_dp*.94_dp)>2.e-15_dp) error stop 'intrinsic'
    x=hw_bond_option(model,qf_call,0.0_dp,0.0_dp,0.0_dp,10.0_dp,1.0_dp,.68_dp)
    if (x%price/=.68_dp) error stop 'zero strike'
    x=hw_bond_option(model,qf_call,.95_dp,3.0_dp,2.0_dp,4.0_dp,.94_dp,.9_dp)
    if (x%status/=qf_invalid) error stop 'invalid ordering'

    model=hw_short_rate(.12_dp,.02_dp)
    s=iso_day('2026-01-15')
    quote(1)=treasury_bill_quote(s,s+365,99.0_dp)
    quote(2)=make_treasury_curve_quote(s,[s+1825],[100.0_dp],93.0_dp)
    call bootstrap_treasury_curve(s,quote,curve,report)
    if (report%status/=qf_ok) error stop 'test curve'
    x=hw_dated_bond_option(model,curve,s,s+365,s+365,s+1825,qf_call,.95_dp)
    c=hw_bond_option(model,qf_call,.95_dp,1.0_dp,1.0_dp,5.0_dp,.99_dp,.93_dp)
    y=x%price
    if (x%status/=qf_ok .or. abs(y-c%price)>1.e-14_dp) error stop 'dated interface'
    x=hw_dated_bond_option(model,curve,s,s+365,s+365,s+1826,qf_call,.95_dp)
    if (x%status/=qf_invalid) error stop 'no curve extrapolation'
    x=hw_dated_bond_option(model,curve,s+1,s+365,s+365,s+1825,qf_call,.95_dp)
    if (x%status/=qf_invalid) error stop 'anchor mismatch'
end program test_hw_bond
