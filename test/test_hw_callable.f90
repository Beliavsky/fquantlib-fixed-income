program test_hw_callable
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_call
    use qf_dates, only: iso_day
    use qf_hw_bond, only: hw_short_rate,hw_bond_option,hw_bond_option_result
    use qf_hw_callable
    use qf_treasury_bond, only: treasury_bond,make_treasury_bond
    use qf_treasury_curve
    implicit none
    real(dp), parameter :: times(4)=[0._dp,1._dp,2._dp,5._dp], discounts(4)=[1._dp,1.01_dp,.98_dp,.90_dp]
    real(dp), parameter :: ev(3)=[1._dp,2._dp,5._dp], cash(3)=[3._dp,3._dp,103._dp]
    real(dp), parameter :: none(3)=-1._dp
    type(hw_short_rate) :: model
    type(hw_callable_result) :: straight,callable,fine
    type(hw_bond_option_result) :: option
    type(treasury_bond) :: bond
    type(treasury_discount_curve) :: curve
    type(treasury_curve_quote) :: q(2)
    type(treasury_curve_report) :: report
    integer :: s,call_day

    model=hw_short_rate(.08_dp,.025_dp)
    straight=hw_tree_cashflows(model,times,discounts,ev,cash,none,160,0.0_dp)
    if (straight%status/=qf_ok .or. straight%curve_fit_error>1.e-13_dp) error stop 'tree fit'
    if (abs(straight%price-dot_product(cash,discounts(2:)))>1.e-10_dp) error stop 'noncallable PV'
    callable=hw_tree_cashflows(model,times,discounts,ev,cash,[100._dp,100._dp,-1._dp],160,0.0_dp)
    if (callable%status/=qf_ok .or. callable%price>=straight%price) error stop 'issuer option'
    option=hw_bond_option(model,qf_call,.94_dp,2._dp,2._dp,5._dp,.98_dp,.90_dp)
    fine=hw_tree_cashflows(model,times,discounts,ev,[0._dp,0._dp,100._dp],[-1._dp,94._dp,-1._dp],1200,0.0_dp)
    if (fine%status/=qf_ok .or. abs(fine%price-(90-100*option%price))>.012_dp) error stop 'single-call analytic'
    model%volatility=0
    callable=hw_tree_cashflows(model,times,discounts,ev,cash,[90._dp,-1._dp,-1._dp],20,0.0_dp)
    if (callable%status/=qf_ok .or. abs(callable%price-93*1.01_dp)>1.e-11_dp) error stop 'coupon paid on call'
    callable=hw_tree_cashflows(model,times,discounts,ev,cash,[90._dp,-1._dp,100._dp],20,0.0_dp)
    if (callable%status/=qf_invalid) error stop 'terminal cap convention'
    s=iso_day('2027-01-15')
    q(1)=treasury_bill_quote(s,s+181,98.0_dp)
    q(2)=make_treasury_curve_quote(s,[s+365],[100._dp],94.0_dp)
    call bootstrap_treasury_curve(s,q,curve,report)
    bond=make_treasury_bond('2027-01-15','2028-01-15',.12_dp)
    call_day=iso_day('2027-07-15')
    callable=hw_callable_bond(bond,curve,s,model,[call_day],[95._dp],.true.,40,0.0_dp)
    if (callable%status/=qf_ok .or. abs(callable%price-101*.98_dp)>1.e-10_dp) error stop 'dated clean call'
    call_day=iso_day('2027-05-15')
    callable=hw_callable_bond(bond,curve,s,model,[call_day],[92._dp],.true.,40,0.0_dp)
    if (callable%status/=qf_ok .or. abs(callable%price-(92+6._dp*(call_day-s)/181)*.98_dp** &
        (real(call_day-s,dp)/181))>1.e-10_dp) error stop 'off-coupon clean accrual'
end program test_hw_callable
