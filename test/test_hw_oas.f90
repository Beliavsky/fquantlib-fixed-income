program test_hw_oas
    use qf_equity, only: dp,qf_ok,qf_outside_bounds
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_callable
    use qf_dates, only: iso_day
    use qf_treasury_bond, only: treasury_bond,make_treasury_bond,treasury_bond_result,treasury_price,bond_compounded
    use qf_treasury_curve
    implicit none
    type(hw_short_rate), parameter :: model=hw_short_rate(.08_dp,.02_dp)
    real(dp), parameter :: t(3)=[0._dp,1._dp,3._dp], df(3)=[1._dp,.97_dp,.89_dp]
    real(dp), parameter :: e(2)=[1._dp,3._dp], cash(2)=[4._dp,104._dp], cap(2)=[100._dp,-1._dp]
    type(hw_oas_result) :: oas
    type(hw_callable_result) :: p
    type(treasury_discount_curve) :: curve
    type(treasury_curve_report) :: rep
    type(treasury_curve_quote) :: qs(2)
    type(treasury_bond) :: bond
    type(treasury_bond_result) :: accrued
    type(treasury_zspread_result) :: z
    integer :: s
    p=hw_tree_cashflows(model,t,df,e,cash,cap,180,-.0175_dp)
    oas=hw_oas_cashflows(model,t,df,e,cash,cap,180,p%price)
    if (oas%status/=qf_ok .or. abs(oas%spread+.0175_dp)>2.e-12_dp) error stop 'oas round trip'
    if (abs(oas%fitted_dirty-p%price)>1.e-10_dp .or. oas%effective_duration<=0) error stop 'price and duration'
    oas=hw_oas_cashflows(model,t,df,e,cash,cap,180,1.e8_dp)
    if (oas%status/=qf_outside_bounds) error stop 'unattainable price'
    ! At zero spread the call is exercised; at the target it is not.
    oas=hw_oas_cashflows(hw_short_rate(.12_dp,0._dp),[0._dp,2._dp],[1._dp,exp(-.06_dp)], &
                        [1._dp,2._dp],[4._dp,104._dp],[100._dp,-1._dp],80,96.0067835529013_dp)
    if (oas%status/=qf_ok .or. abs(oas%spread-.03_dp)>2.e-11_dp) error stop 'call decision during OAS changes'
    s=iso_day('2026-02-15')
    qs(1)=treasury_bill_quote(s,s+100,99.0_dp)
    qs(2)=make_treasury_curve_quote(s,[s+3650],[100._dp],74._dp)
    call bootstrap_treasury_curve(s,qs,curve,rep)
    bond=make_treasury_bond('2025-01-15','2030-01-15',.04_dp)
    accrued=treasury_price(bond,s,0._dp,bond_compounded)
    p=hw_callable_bond(bond,curve,s,model,[integer::],[real(dp)::],.true.,120,.009_dp)
    oas=hw_bond_oas(bond,curve,s,model,[integer::],[real(dp)::],.true.,120,p%price-accrued%accrued)
    z=treasury_zspread(curve,treasury_coupon_quote(bond,s,p%price-accrued%accrued))
    if (oas%status/=qf_ok .or. z%status/=qf_ok .or. abs(oas%spread-z%spread)>1.e-11_dp) error stop 'straight equivalence'
    p=hw_callable_bond(bond,curve,s,model,[iso_day('2028-01-15')],[100._dp],.true.,120,.009_dp)
    oas=hw_bond_oas(bond,curve,s,model,[iso_day('2028-01-15')],[100._dp],.true.,120,p%price-accrued%accrued)
    if (oas%status/=qf_ok .or. abs(oas%spread-.009_dp)>1.e-11_dp) error stop 'clean to dirty'
end program test_hw_oas
