program ois_observations_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_observation_schedule,ois_observed_coupon_result, &
        make_ois_observation_schedule,observed_overnight_coupon
    implicit none
    type(ois_observation_schedule) :: schedule
    type(ois_observed_coupon_result) :: coupon
    character(10), parameter :: date_text(*)=[character(10):: &
        "2019-06-24","2019-06-25","2019-06-26","2019-06-27","2019-06-28", &
        "2019-07-01","2019-07-02","2019-07-03","2019-07-05","2019-07-08","2019-07-09"]
    integer :: days(11),i,j
    integer, parameter :: look(*)=[0,5,5,5,5], lock(*)=[0,0,0,2,2]
    logical, parameter :: shift(*)=[.false.,.false.,.true.,.false.,.true.]
    real(dp), parameter :: fixings(*)=[.0239_dp,.0241_dp,.0243_dp,.0242_dp,.0250_dp, &
                                      .0242_dp,.0251_dp,.0256_dp,.0259_dp,.0248_dp]
    days=iso_day(date_text)
    print '(a)', 'July 4 week, 2019 SOFR, $100 million face, constant principal'
    print '(a)', 'Lookback  Lockout   Shift   Interest days   Rate days    Annual rate (%)         Cash ($)'
    do i=1,size(look)
        schedule=make_ois_observation_schedule(days(6),days(11),days,look(i),lock(i),shift(i))
        j=6-look(i)
        coupon=observed_overnight_coupon(days(11),schedule,days(j:j+4),fixings(j:j+4))
        if (coupon%status/=qf_ok) error stop 'coupon unavailable'
        print '(i8,i9,l8,i16,i12,f19.8,f17.2)',look(i),lock(i),shift(i),coupon%interest_days,coupon%weight_days, &
            100*coupon%rate,1.e8_dp*coupon%cash_per_notional
    end do
end program ois_observations_demo
