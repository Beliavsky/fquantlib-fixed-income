program test_seasoned_ois
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_dates, only: iso_day
    use qf_ois, only: make_ois_curve,make_ois_observation_schedule,ois_discount_curve
    use qf_seasoned_ois
    implicit none
    character(10),parameter :: date_text(*)=[character(10)::"2019-06-28","2019-07-01","2019-07-02", &
        "2019-07-03","2019-07-05","2019-07-08","2019-07-09","2019-07-10","2019-07-11","2019-07-12", &
        "2019-07-15","2019-07-16","2019-07-17"]
    real(dp),parameter :: fixings(*)=[.025_dp,.0242_dp,.0251_dp,.0256_dp,.0259_dp,.0248_dp,.0245_dp]
    real(dp),parameter :: notional=1.e8_dp,struck=.0261_dp
    integer :: d(size(date_text)),j,cut,nday,f_lag,u,n,incs,pays
    real(dp) :: qnpv,qfix,qflt,qbp,proj,shock,err
    logical :: include,payer
    type(ois_fixed_payment) :: fixed(2)
    type(ois_floating_payment) :: floating(2)
    type(ois_discount_curve) :: disc,fwd,narrow
    type(seasoned_ois_result) :: r,s
    d=iso_day(date_text)
    fixed=[ois_fixed_payment(d(9),notional,8._dp/360),ois_fixed_payment(d(12),notional,3._dp/360)]
    floating%payment=d([9,12])
    floating%notional=notional
    floating%gearing=1
    floating%spread=0
    floating(1)%schedule=make_ois_observation_schedule(d(2),d(7),d,1,0,.true.)
    floating(2)%schedule=make_ois_observation_schedule(d(7),d(10),d,1,0,.true.)
    disc=make_ois_curve(d([8,9,12,13]),[1._dp,.9999_dp,.99925_dp,.99910_dp])
    fwd=forward_curve(.03_dp)
    r=price_seasoned_ois(d(8),d(8),d(8),.false.,.true.,struck,fixed,floating,d(:7),fixings,disc,fwd)
    if (r%status/=qf_ok.or..not.r%has_par_rate) error stop 'payer status'
    call check(r%npv,-1438.97796423998_dp)
    call check(r%floating(1)%amount,56281.6718961245_dp)
    call check(r%floating(2)%amount,22029.3878477109_dp)
    call check(r%fixed_rate_bp_pv,-305.470833333333_dp)
    if (abs(r%par_rate-.025628931142611_dp)>3.e-13_dp) error stop 'par rate'
    if (any(r%floating%known_rows/=[5,2]).or.any(r%floating%projected_rows/=[0,1])) error stop 'row attribution'
    fwd=forward_curve(.04_dp)
    s=price_seasoned_ois(d(8),d(8),d(8),.false.,.true.,struck,fixed,floating,d(:7),fixings,disc,fwd)
    if (s%status/=qf_ok) error stop 'shock status'
    call check(s%npv-r%npv,2776.07457339130_dp)
    if (s%floating(1)%pv/=r%floating(1)%pv) error stop 'historical coupon changed'
    fwd=forward_curve(.03_dp)
    s=price_seasoned_ois(d(8),d(9),d(8),.true.,.false.,struck,fixed,floating,d(:7),fixings,disc,fwd)
    if (s%status/=qf_ok) error stop 'receiver'
    call check(s%npv,-r%npv)
    call check(s%fixed_rate_bp_pv,-r%fixed_rate_bp_pv)
    s=price_seasoned_ois(d(8),d(9),d(8),.false.,.true.,struck,fixed,floating,d(6:7),fixings(6:7),disc,fwd)
    if (s%status/=qf_ok.or.s%floating(1)%included) error stop 'excluded fixing'
    call check(s%npv,279.178306825123_dp)
    s=price_seasoned_ois(d(8),d(9),d(9),.false.,.true.,struck,fixed,floating,d(6:7),fixings(6:7),disc,fwd)
    if (s%status/=qf_ok) error stop 'NPV date'
    call check(s%npv,279.178306825123_dp/.9999_dp)
    s=price_seasoned_ois(d(8),d(9),d(8),.false.,.true.,struck,fixed,floating,d(6:6),fixings(6:6),disc,fwd)
    if (s%status/=qf_invalid.or.s%failed_payment/=2) error stop 'missing live past fixing'
    narrow=make_ois_curve(d(8:9),[1._dp,.9999_dp])
    s=price_seasoned_ois(d(8),d(9),d(8),.false.,.true.,struck,fixed,floating,d(:7),fixings,narrow,fwd)
    if (s%status/=qf_outside_bounds.or.s%failed_payment/=-2) error stop 'discount coverage'
    s=price_seasoned_ois(d(8),d(12),d(8),.false.,.true.,struck,fixed,floating,d(:0),fixings(:0),disc)
    if (s%status/=qf_ok.or.s%has_par_rate.or.s%npv/=0) error stop 'matured swap'
    print '(a,2f14.2)', 'Historical/synthetic swap: payer PV and projection shock ',r%npv,2776.07457339130_dp

    open(newunit=u,file="fixtures/seasoned_ois.txt",action="read",status="old")
    read(u,*) n
    err=0
    do j=1,n
        read(u,*) cut,nday,incs,pays,f_lag,proj,qnpv,qfix,qflt,qbp
        include=incs/=0
        payer=pays/=0
        fixed(1)%payment=d(9+f_lag)
        fwd=forward_curve(proj)
        s=price_seasoned_ois(d(8),d(cut),d(nday),include,payer,struck,fixed,floating,d(:7),fixings,disc,fwd)
        if (s%status/=qf_ok) error stop 'comparison panel status'
        err=max(err,abs(s%npv-qnpv),abs(s%fixed_pv-qfix),abs(s%floating_pv-qflt),abs(s%fixed_rate_bp_pv-qbp))
    end do
    close(u)
    if (err>2.e-7_dp) then
        print *,err
        error stop 'comparison panel PV'
    end if
    print '(i0,a,es13.4)',n,' QuantLib engine comparisons, worst absolute USD gap ',err
contains
    pure function forward_curve(rate) result(curve)
        real(dp),intent(in) :: rate
        type(ois_discount_curve) :: curve
        curve=make_ois_curve(d(8:9),[1._dp,1/(1+rate/360)])
    end function forward_curve

    subroutine check(value,target)
        real(dp),intent(in) :: value,target
        if (abs(value-target)>2.e-7_dp) then
            print *,value,target
            error stop 'cash mismatch'
        end if
    end subroutine check
end program test_seasoned_ois
