program sofr_futures_demo
    use qf_equity, only: dp,qf_ok
    use qf_ois, only: ois_discount_curve,ois_df,ois_bootstrap_report
    use qf_sofr_futures
    implicit none
    integer :: u,n,i,kind,a,b,asof,m,k,j,panels
    real(dp) :: expected,rounded,conv
    integer, allocatable :: dates(:)
    real(dp), allocatable :: fix(:),prices(:)
    type(sofr_future), allocatable :: strip(:)
    type(sofr_future) :: future
    type(sofr_future_result) :: value
    type(ois_discount_curve) :: curve
    type(ois_bootstrap_report) :: report

    open(newunit=u,file="fixtures/sofr_futures.txt",status="old",action="read")
    read(u,*)
    read(u,*) n
    print '(a)',"Historical fixing reconstructions; last case not exchange-verified"
    print '(a)',"   Type   Unrounded IMM   Rounded fixing result"
    do i=1,n
        read(u,*) kind,a,b,asof,m,k,expected,rounded
        allocate(dates(m),fix(k))
        read(u,*) dates
        read(u,*) fix
        future=make_sofr_future(kind,a,b,dates,fix,0.0_dp)
        value=sofr_future_price(future,asof)
        if (value%status/=qf_ok) error stop "historical calculation failed"
        print '(a5,i1,2f19.8)',"SR",kind,value%imm_price,value%rounded_final
        deallocate(dates,fix)
    end do
    read(u,*) n
    do i=1,n
        read(u,*) kind,a,b,asof,m,k
        read(u,*)
        if (k>0) read(u,*)
        read(u,*)
        read(u,*)
    end do
    read(u,*) panels
    read(u,*) asof,n
    allocate(strip(n),prices(n))
    do j=1,n
        read(u,*) kind,a,b,m,k,prices(j),conv
        allocate(dates(m),fix(k))
        read(u,*) dates
        if (k>0) read(u,*) fix
        strip(j)=make_sofr_future(kind,a,b,dates,fix,conv)
        deallocate(dates,fix)
    end do
    close(u)
    call bootstrap_sofr_futures(asof,strip,prices,curve,report)
    if (report%status/=qf_ok) error stop "futures bootstrap failed"
    print '(/a,es11.3)',"Synthetic SR1/SR3 curve, max IMM residual ",report%max_abs_repricing_error
    print '(a)',"  pillar ordinal       model IMM       discount"
    do j=n,1,-1
        value=sofr_future_price(strip(j),asof,curve)
        if (value%status/=qf_ok) error stop "futures repricing failed"
        print '(i16,2f17.10)',sofr_future_pillar(strip(j)),value%imm_price,ois_df(curve,sofr_future_pillar(strip(j)))
    end do
end program sofr_futures_demo
