program seasoned_ois_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: make_ois_curve,make_ois_observation_schedule,ois_discount_curve
    use qf_seasoned_ois
    implicit none
    character(10),parameter :: dates(*)=[character(10)::"2019-06-28","2019-07-01","2019-07-02","2019-07-03", &
        "2019-07-05","2019-07-08","2019-07-09","2019-07-10","2019-07-11","2019-07-12","2019-07-15","2019-07-16"]
    real(dp),parameter :: known(*)=[.025_dp,.0242_dp,.0251_dp,.0256_dp,.0259_dp,.0248_dp,.0245_dp]
    real(dp),parameter :: face=100000000._dp,k=.0261_dp
    integer,parameter :: pay_idx(*)=[9,12]
    integer :: d(size(dates)),j
    type(ois_fixed_payment) :: fixed(2)
    type(ois_floating_payment) :: floating(2)
    type(ois_discount_curve) :: disc,fwd
    type(seasoned_ois_result) :: base,excluded,shock
    d=iso_day(dates)
    fixed=[ois_fixed_payment(d(9),face,8._dp/360),ois_fixed_payment(d(12),face,3._dp/360)]
    floating%payment=d([9,12])
    floating%notional=face
    floating%gearing=1
    floating%spread=0
    floating(1)%schedule=make_ois_observation_schedule(d(2),d(7),d,1,0,.true.)
    floating(2)%schedule=make_ois_observation_schedule(d(7),d(10),d,1,0,.true.)
    disc=make_ois_curve(d([8,9,12]),[1._dp,.9999_dp,.99925_dp])
    fwd=make_ois_curve(d(8:9),[1._dp,1/(1+.03_dp/360)])
    base=price_seasoned_ois(d(8),d(8),d(8),.false.,.true.,k,fixed,floating,d(:7),known,disc,fwd)
    excluded=price_seasoned_ois(d(8),d(9),d(8),.false.,.true.,k,fixed,floating,d(:7),known,disc,fwd)
    fwd=make_ois_curve(d(8:9),[1._dp,1/(1+.04_dp/360)])
    shock=price_seasoned_ois(d(8),d(8),d(8),.false.,.true.,k,fixed,floating,d(:7),known,disc,fwd)
    if (any([base%status,excluded%status,shock%status]/=qf_ok)) error stop 'swap pricing'
    print '(a)', '2019-07-10: $100m pay-fixed SOFR swap (historical fixings, synthetic curves)'
    print '(a)', 'Payment       Known rows    Projected rows      Payer PV (USD)'
    do j=1,2
        print '(a10,2i13,f23.2)',dates(pay_idx(j)),base%floating(j)%known_rows, &
            base%floating(j)%projected_rows,base%floating(j)%pv-base%fixed(j)%pv
    end do
    print '(a,f12.2)', 'Total PV: $',base%npv
    print '(a,f12.2)', 'PV excluding payments through July 11, same NPV date: $',excluded%npv
    print '(a,f12.2)', 'PV change with the projected overnight fixing 100 bp higher: $',shock%npv-base%npv
end program seasoned_ois_demo
