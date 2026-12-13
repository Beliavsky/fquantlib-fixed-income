program test_sofr_frn
    use qf_equity, only: dp,qf_ok,qf_outside_bounds
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve,make_ois_observation_schedule,observed_overnight_coupon, &
        ois_observed_coupon_result
    use qf_sofr_frn
    implicit none
    type(sofr_frn_result) :: r
    type(sofr_frn_coupon) :: leg(3),single(1)
    type(ois_discount_curve) :: disc,proj
    type(ois_observed_coupon_result) :: c
    integer,allocatable :: business(:),known(:)
    real(dp),allocatable :: rates(:)
    integer :: n,ncal,u,i,j,m,asof,settle,look,lock,shift,ref1,ref2,last,d1(3),d2(3),pay(3),dcc(11)
    real(dp) :: df1,df2,gear,cp_spread,expected(5),err(5),mx(5),g,accrual,dirty
    real(dp),parameter :: june(*)=[.0239_dp,.0241_dp,.0243_dp,.0242_dp,.025_dp]
    character(10),parameter :: cal(*)=[character(10)::"2019-06-24","2019-06-25","2019-06-26","2019-06-27", &
        "2019-06-28","2019-07-01","2019-07-02","2019-07-03","2019-07-05","2019-07-08","2019-07-09"]
    open(newunit=u,file="fixtures/sofr_frn.txt",status="old",action="read")
    read(u,*) n,ncal,ref1,ref2,last,df1,df2
    allocate(business(ncal))
    read(u,*) business
    read(u,*) d1,d2,pay
    disc=make_ois_curve([ref2,last],[1._dp,df2])
    proj=make_ois_curve([ref1,last],[1._dp,df1])
    mx=0
    do i=1,n
        read(u,*) asof,settle,look,lock,shift,gear,cp_spread,m,expected
        allocate(known(m),rates(m))
        do j=1,m
            read(u,*) known(j),rates(j)
        end do
        leg%payment=pay
        leg%gearing=gear
        leg%spread=cp_spread
        do j=1,size(leg)
            leg(j)%schedule=make_ois_observation_schedule(d1(j),d2(j),business,look,lock,shift/=0)
        end do
        r=price_sofr_frn(asof,settle,.false.,1.e6_dp,100._dp,leg,known,rates,disc,proj)
        if (r%status/=qf_ok.or..not.r%has_price) error stop 'fixture status'
        err=abs([r%npv,r%settlement_value,r%dirty,r%clean,r%accrued]-expected)
        mx=max(mx,err)
        if (any(err>[2.e-8_dp,2.e-8_dp,2.e-11_dp,2.e-11_dp,2.e-11_dp])) then
            print *,i,err
            print *,[r%npv,r%settlement_value,r%dirty,r%clean,r%accrued]
            print *,expected
            error stop 'QuantLib differences'
        end if
        deallocate(known,rates)
    end do
    close(u)
    print '(i0,a,5es12.3)',n,' QL cases; max NPV, settlement, dirty, clean, accrued errors: ',mx

    dcc=iso_day(cal)
    asof=iso_day('2019-07-04')
    settle=iso_day('2019-07-07')
    last=iso_day('2019-07-11')
    single(1)%payment=last
    single(1)%gearing=1
    single(1)%spread=.001_dp
    single(1)%schedule=make_ois_observation_schedule(dcc(6),dcc(11),dcc,5,0,.true.)
    disc=make_ois_curve([asof,settle,last],[1._dp,.9995_dp,.999_dp])
    r=price_sofr_frn(asof,settle,.false.,1.e8_dp,102._dp,single,dcc(:5),june,disc)
    if (r%status/=qf_ok.or..not.r%has_price) error stop 'historical status'
    g=product(1+june(:4)/360)-1
    accrual=100*(g*6/4+.001_dp*6/360)
    dirty=(102+100*(.0004764716854440755_dp*8/7+.001_dp*8/360))*.999_dp/.9995_dp
    if (max(abs(r%accrued-accrual),abs(r%dirty-dirty),abs(r%clean-dirty+accrual))>1.e-12_dp) error stop 'independent'
    if (abs(r%redemption_pv-101898000._dp)>1.e-7_dp) error stop 'redemption'
    c=observed_overnight_coupon(asof,single(1)%schedule,dcc(:4),june(:4),through_day=settle)
    if (c%status/=qf_ok.or.c%interest_days/=6.or.c%weight_days/=4) error stop 'partial fixing clocks'
    r=price_sofr_frn(asof,last,.false.,1.e8_dp,102._dp,single,dcc(:5),june,disc)
    if (r%status/=qf_ok.or.r%has_price.or.r%settlement_value/=0.or.r%npv<=1.e8_dp) error stop 'on-redemption settlement'
    disc=make_ois_curve([asof,settle],[1._dp,.9995_dp])
    r=price_sofr_frn(asof,settle,.false.,1.e8_dp,102._dp,single,dcc(:5),june,disc)
    if (r%status/=qf_outside_bounds.or.r%failed_coupon/=1) error stop 'curve coverage'
end program test_sofr_frn
