program test_bk_tree
    use qf_equity, only: dp,qf_ok,qf_outside_bounds
    use qf_hw_callable
    implicit none
    type(bk_short_rate) :: model
    type(hw_callable_result) :: p,w
    type(hw_oas_result) :: o
    real(dp), parameter :: t(3)=[0._dp,1._dp,4._dp], df(3)=[1._dp,.97_dp,.88_dp]
    real(dp), parameter :: e(2)=[1._dp,4._dp],cash(2)=[4._dp,104._dp],call(2)=[100._dp,-1._dp]
    model=bk_short_rate(.12_dp,.28_dp)
    p=bk_tree_cashflows(model,t,df,e,cash,[-1._dp,-1._dp],80,0._dp)
    if (p%status/=qf_ok .or. abs(p%price-dot_product(cash,df(2:)))>1.e-10_dp) error stop 'fit'
    w=bk_tree_cashflows(model,t,df,e,cash,call,80,.006_dp)
    if (w%status/=qf_ok .or. w%price>p%price) error stop 'call and spread'
    o=bk_oas_cashflows(model,t,df,e,cash,call,80,w%price)
    if (o%status/=qf_ok .or. abs(o%spread-.006_dp)>2.e-12_dp) error stop 'OAS'
    p=bk_tree_cashflows(model,t,[1._dp,1.02_dp,.88_dp],e,cash,call,80,0._dp)
    if (p%status/=qf_outside_bounds) error stop 'positive-rate constraint'
    model%log_rate_volatility=0
    p=bk_tree_cashflows(model,t,df,e,cash,call,80,0._dp)
    if (p%status/=qf_ok .or. abs(p%price-.97_dp*(4+min(100._dp,104*.88_dp/.97_dp)))>1.e-10_dp) error stop 'zero vol'
end program test_bk_tree
