program cms_spread_demo
    use qf_equity, only: dp,qf_ok
    use qf_cms_spread, only: price_cms_spread,cms_spread_result,capfloor_normal
    implicit none
    type(cms_spread_result) :: low,high
    real(dp), parameter :: spreads(*)=[.002_dp,.005_dp,.008_dp]
    integer :: i
    print '(a)', 'Synthetic CMS spread collar, $1000 face, quarterly coupon, 20x gearing, floor 0%, cap 20%'
    print '(a)', 'Adjusted spread (bp)       PV at rho=.60       PV at rho=.95'
    do i=1,size(spreads)
        low=price_cms_spread(.025_dp+spreads(i),.025_dp,1._dp,-1._dp,.0075_dp,.009_dp,.60_dp,1._dp, &
            capfloor_normal,1000._dp,.25_dp,.98_dp,20._dp,0._dp,cap=.20_dp,floor=0._dp)
        high=price_cms_spread(.025_dp+spreads(i),.025_dp,1._dp,-1._dp,.0075_dp,.009_dp,.95_dp,1._dp, &
            capfloor_normal,1000._dp,.25_dp,.98_dp,20._dp,0._dp,cap=.20_dp,floor=0._dp)
        if (low%status/=qf_ok.or.high%status/=qf_ok) error stop "coupon failed"
        print '(f17.1,2f20.5)',spreads(i)*1.e4_dp,low%pv,high%pv
    end do
end program cms_spread_demo
