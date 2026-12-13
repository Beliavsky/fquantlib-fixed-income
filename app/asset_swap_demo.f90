program asset_swap_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_asset_swap
    implicit none
    type(asset_swap_bond_leg) :: bond
    type(asset_swap_result) :: par,market
    type(ois_discount_curve) :: discount
    integer :: ref
    real(dp) :: z,yield,swap_rate
    ref=iso_day('2027-01-04')
    discount=make_ois_curve(ref+[0,180,360],[1._dp,.980_dp,.956_dp])
    bond=make_asset_swap_bond(ref,ref+[180,360],[2.5_dp,102.5_dp],0._dp)
    par=price_asset_swap(bond,97.2_dp,1.e6_dp,ref+[180,360],[.5_dp,.5_dp],[.032_dp,.038_dp], &
                         discount,0._dp,asset_swap_par,asw_receive_float)
    market=price_asset_swap(bond,97.2_dp,1.e6_dp,ref+[180,360],[.5_dp,.5_dp],[.032_dp,.038_dp], &
                            discount,0._dp,asset_swap_market,asw_receive_float)
    if (par%status/=qf_ok.or.market%status/=qf_ok) error stop 'asset swap pricing failed'
    z=(-.025_dp+sqrt(.025_dp**2+4*1.025_dp*.972_dp))/(2*1.025_dp)
    yield=2*(1/z-1)
    swap_rate=(.032_dp*.980_dp+.038_dp*.956_dp)/(.980_dp+.956_dp)
    print '(a)', 'Synthetic bond priced at 97.20, with separate forecast rates and payment discounts'
    print '(a,f12.6)', 'Cash bond yield minus par swap rate (bp): ',1.e4_dp*(yield-swap_rate)
    print '(a,f12.6)', 'Fair par asset-swap spread (bp):          ',1.e4_dp*par%fair_spread
    print '(a,f12.6)', 'Fair market asset-swap spread (bp):       ',1.e4_dp*market%fair_spread
    print '(a,2f14.2)', 'Par and market floating notionals:        ',par%float_notional,market%float_notional
end program asset_swap_demo
