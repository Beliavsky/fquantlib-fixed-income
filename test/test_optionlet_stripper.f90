program test_optionlet_stripper
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_is_nan
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds,qf_at_lower
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_market_capfloor, only: capfloor_normal,optionlet_terms
    use qf_optionlet_stripper
    implicit none
    type(ois_discount_curve) :: curve
    type(optionlet_strip_result) :: r
    type(optionlet_terms) :: terms(7)
    character(10) :: asof,finish,fix,pay
    real(dp) :: cut,shift,df,strikes(5),term(7,5),pv(7,5),popt(7,5),vols(7,5),err(4),bad(3,2)
    integer :: u,n,m,np,p,i,j,mode,has_cut,a

    open(newunit=u,file="fixtures/optionlet_stripper.txt",status="old",action="read")
    read(u,*) np,n,m,asof,finish
    if (np/=8.or.n/=7.or.m/=5) error stop "fixture dimensions"
    a=iso_day(asof)
    err=0
    do p=1,np
        read(u,*) mode,has_cut,shift,df,cut
        read(u,*) strikes
        curve=make_ois_curve([a,iso_day(finish)],[1._dp,df])
        do i=1,n
            read(u,*) fix,pay,terms(i)%accrual,terms(i)%index_rate,terms(i)%expiry_time
            terms(i)%fixing_day=iso_day(fix)
            terms(i)%payment_day=iso_day(pay)
            terms(i)%notional=1.0_dp
            do j=1,m
                read(u,*) term(i,j),pv(i,j),popt(i,j),vols(i,j)
            end do
        end do
        if (has_cut==1) then
            call strip_optionlet_vols(terms,curve,strikes,term,mode,r,shift,cut)
        else
            call strip_optionlet_vols(terms,curve,strikes,term,mode,r,shift)
        end if
        if (r%status/=qf_ok.or.any(r%cell_status/=qf_ok)) error stop "QuantLib panel failed"
        if (any(r%side/=merge(qf_put,qf_call,strikes<cut))) error stop "strike switch"
        if (abs(r%switch_strike-cut)>1.e-14_dp) error stop "switch strike"
        if (.not.all(ieee_is_finite(r%volatility))) error stop "invalid vol"
        err=max(err,[maxval(abs(r%volatility-vols)),maxval(abs(r%term_price-pv)), &
            maxval(abs(r%optionlet_price-popt)),maxval(abs(r%term_residual))])
    end do
    close(u)
    print '(a,4es12.4)',"280 QuantLib nodes; max volatility, term PV, optionlet PV, repricing error: ",err
    if (err(1)>5.e-10_dp.or.any(err(2:)>1.e-13_dp)) error stop "QuantLib parity"

    ! Equal forwards: a constant normal vol is exactly recovered at all terms,
    ! including when the requested cash scales differ substantially.
    terms%index_rate=.02_dp
    terms(1)%notional=1000
    terms(2)%notional=1.e6_dp
    terms(3)%notional=12
    bad=.008_dp
    call strip_optionlet_vols(terms(:3),curve,[.019_dp,.021_dp],bad,capfloor_normal,r)
    if (r%status/=qf_ok.or.maxval(abs(r%volatility-.008_dp))>1.e-10_dp) error stop "constant vol"
    bad(2,1)=0.0_dp
    call strip_optionlet_vols(terms(:3),curve,[.019_dp,.021_dp],bad,capfloor_normal,r)
    if (r%status/=qf_outside_bounds.or.r%failed_expiry/=2.or.r%failed_strike/=1) error stop "bad term increment"
    if (r%optionlet_price(2,1)>=0.or.r%cell_status(3,1)/=strip_not_run) error stop "bad strike did not stop"
    if (.not.ieee_is_nan(r%volatility(2,1)).or.any(r%cell_status(:,2)/=qf_ok)) error stop "unrelated strike damaged"
    bad=0
    call strip_optionlet_vols(terms(:3),curve,[.019_dp,.021_dp],bad,capfloor_normal,r)
    if (r%status/=qf_ok.or.any(r%cell_status/=qf_at_lower).or.any(r%volatility/=0)) error stop "intrinsic boundary"
    call strip_optionlet_vols(terms(:3),curve,[.021_dp,.019_dp],bad,capfloor_normal,r)
    if (r%status/=qf_invalid.or.allocated(r%cell_status)) error stop "unsorted strikes"
end program test_optionlet_stripper
