program bond_forward_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_treasury_bond, only: treasury_bond,make_treasury_bond
    use qf_bond_forward, only: bond_forward_result,price_bond_forward
    implicit none
    type(treasury_bond) :: bond
    type(ois_discount_curve) :: curve
    type(bond_forward_result) :: fwd
    integer :: s,t
    s=iso_day("2027-01-06")
    t=iso_day("2027-05-14")
    bond=make_treasury_bond("2026-10-14","2027-10-14",.05_dp)
    curve=make_ois_curve([iso_day("2027-01-04"),s,iso_day("2027-04-14"),t,iso_day("2027-10-14")], &
                         [1.0_dp,.9995_dp,.985_dp,.98_dp,.96_dp])
    fwd=price_bond_forward(bond,s,t,(2.50_dp*.985_dp+102.50_dp*.96_dp)/.9995_dp,100.0_dp,100000.0_dp,curve)
    if (fwd%status/=qf_ok) error stop "bond forward rejected"
    print '(a,f14.8)',"Dirty forward per 100: ",fwd%dirty
    print '(a,f14.8)',"Clean forward per 100: ",fwd%clean
    print '(a,f14.8)',"Coupon PV per 100:     ",fwd%coupon_pv
    print '(a,f14.2)',"Long NPV on 100,000:   ",fwd%npv
end program bond_forward_demo
