program cms_tsr_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_cms_tsr
    implicit none
    type(ois_discount_curve) :: curve
    type(cms_tsr_result) :: flat,smile
    integer :: a,s,p,days(10),j
    real(dp), parameter :: tau(10)=1._dp, no_grid(0)=[real(dp)::]
    a=iso_day("2027-01-04")
    s=a+730
    p=a+912
    days=[(a+(j+2)*365,j=1,10)]
    curve=make_ois_curve([a,a+20*365],[1._dp,exp(-.027_dp*20)])
    flat=price_cms_tsr(s,p,1.e6_dp,.5_dp,1._dp,0._dp,.031_dp,days,tau,curve,.03_dp,2._dp, &
        capfloor_normal,no_grid,[.010_dp],-.10_dp,.16_dp,cap=.043_dp,floor=.018_dp)
    smile=price_cms_tsr(s,p,1.e6_dp,.5_dp,1._dp,0._dp,.031_dp,days,tau,curve,.03_dp,2._dp, &
        capfloor_normal,[-.10_dp,.01_dp,.031_dp,.05_dp,.16_dp],[.020_dp,.014_dp,.010_dp,.011_dp,.018_dp], &
        -.10_dp,.16_dp,cap=.043_dp,floor=.018_dp)
    if (flat%status/=qf_ok.or.smile%status/=qf_ok) error stop "CMS demo"
    print '(a)',"Synthetic USD 1m CMS coupon: forward 3.10%, 10-year swap tenor, fixing in 2 years"
    print '(a)',"Volatility    Adjustment (bp)   Adjusted index (%)   Collared PV ($)"
    print '(a,3f19.4)',"Flat    ",1.e4_dp*flat%convexity,100*flat%adjusted_index_rate,flat%pv
    print '(a,3f19.4)',"Smile   ",1.e4_dp*smile%convexity,100*smile%adjusted_index_rate,smile%pv
end program cms_tsr_demo
