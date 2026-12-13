program sofr_frn_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve,make_ois_observation_schedule
    use qf_sofr_frn
    implicit none
    type(sofr_frn_coupon) :: leg(2)
    type(sofr_frn_result) :: r
    type(ois_discount_curve) :: disc,proj
    integer :: days(9),i
    real(dp) :: one_day_df
    real(dp),parameter :: rates(*)=[.0242_dp,.0251_dp,.0256_dp,.0259_dp,.0248_dp,.0245_dp]
    real(dp),parameter :: clean(*)=[100.006656785912_dp,99.999580969788_dp]
    character(10),parameter :: dates(*)=[character(10)::"2019-07-01","2019-07-02","2019-07-03", &
        "2019-07-05","2019-07-08","2019-07-09","2019-07-10","2019-07-11","2019-07-12"]
    days=iso_day(dates)
    leg(1)%schedule=make_ois_observation_schedule(days(1),days(6),days,0,0,.false.)
    leg(2)%schedule=make_ois_observation_schedule(days(6),days(9),days,0,0,.false.)
    leg%payment=days(8:9)
    leg%gearing=1
    leg%spread=.0035_dp
    disc=make_ois_curve(days(7:9),[1._dp,.9999_dp,.9998_dp])
    one_day_df=1/(1+.03_dp/360)
    proj=make_ois_curve(days(7:9),[1._dp,one_day_df,one_day_df/(1+.031_dp/360)])
    print '(a)',"Synthetic $100m note, historical SOFR through July 9 and synthetic forecasts"
    print '(a)',"Settlement        Reference NPV (USD)            Dirty          Accrued            Clean"
    do i=7,8
        r=price_sofr_frn(days(7),days(i),.false.,1.e8_dp,100._dp,leg,days(:6),rates,disc,proj)
        if (r%status/=qf_ok.or..not.r%has_price) error stop "note unavailable"
        if (abs(r%clean-clean(i-6))>2.e-12_dp.or.abs(r%npv-100070835.305438_dp)>1.e-6_dp) error stop "demo value"
        print '(a10,f27.2,3f17.9)',dates(i),r%npv,r%dirty,r%accrued,r%clean
    end do
end program sofr_frn_demo
