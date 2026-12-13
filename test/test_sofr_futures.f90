program test_sofr_futures
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve,ois_df,ois_bootstrap_report
    use qf_sofr_futures
    implicit none
    type(sofr_future) :: future
    type(sofr_future), allocatable :: strip(:)
    type(sofr_future_result) :: val
    type(ois_discount_curve) :: curve
    type(ois_bootstrap_report) :: report
    integer, allocatable :: dates(:),pillars(:)
    real(dp), allocatable :: fix(:),quotes(:),dfs(:)
    integer :: u,n,s,i,kind,a,b,asof,m,k,nq,d,j
    integer :: nodes(4)
    real(dp) :: rounded,expected,conv,df,node_df(4),err,df_err,reprice_err
    real(dp), parameter :: empty(0)=[real(dp)::]
    open(newunit=u,file="fixtures/sofr_futures.txt",action="read",status="old")
    read(u,*)
    read(u,*) n
    err=0.0_dp
    do i=1,n
        read(u,*) kind,a,b,asof,m,k,expected,rounded
        allocate(dates(m),fix(k))
        read(u,*) dates
        read(u,*) fix
        future=make_sofr_future(kind,a,b,dates,fix,.001_dp)
        val=sofr_future_price(future,asof)
        if (val%status/=qf_ok.or..not.val%fully_fixed) error stop "historical future"
        call check(val%imm_price,expected-.1_dp,5.e-13_dp,err)
        call check(val%rounded_final,rounded,5.e-13_dp,err)
        print '(a,i0,a,f9.4)',"Historical case ",i,": rounded settlement ",val%rounded_final
        deallocate(dates,fix)
    end do
    read(u,*) n
    err=0.0_dp
    do i=1,n
        read(u,*) kind,a,b,asof,m,k,conv,expected
        allocate(dates(m),fix(k))
        read(u,*) dates
        if (k>0) read(u,*) fix
        read(u,*) nodes
        read(u,*) node_df
        future=make_sofr_future(kind,a,b,dates,fix,conv)
        curve=make_ois_curve(nodes,node_df)
        val=sofr_future_price(future,asof,curve)
        if (val%status/=qf_ok) then
            print *,i,val%status,a,b,asof,k
            error stop "QuantLib market future status"
        end if
        call check(val%imm_price,expected,5.e-11_dp,err)
        if (k<m-1) then
            if (val%fully_fixed.or.ieee_is_finite(val%rounded_final)) error stop "forecast is not a final"
        end if
        deallocate(dates,fix)
    end do
    print '(i0,a,es12.4)',n," QuantLib futures prices, maximum IMM difference ",err

    read(u,*) s
    df_err=0.0_dp
    reprice_err=0.0_dp
    nq=0
    do i=1,s
        read(u,*) asof,n
        allocate(strip(n),quotes(n),dfs(n),pillars(n))
        do j=1,n
            read(u,*) kind,a,b,m,k,quotes(j),conv,dfs(j)
            allocate(dates(m),fix(k))
            read(u,*) dates
            if (k>0) read(u,*) fix
            strip(j)=make_sofr_future(kind,a,b,dates,fix,conv)
            pillars(j)=sofr_future_pillar(strip(j))
            deallocate(dates,fix)
        end do
        call bootstrap_sofr_futures(asof,strip,quotes,curve,report)
        if (report%status/=qf_ok) then
            print *,i,report
            error stop "bootstrap status"
        end if
        do j=1,n
            call check(ois_df(curve,pillars(j)),dfs(j),2.e-11_dp,df_err)
            val=sofr_future_price(strip(j),asof,curve)
            if (val%status/=qf_ok) error stop "repricing status"
            call check(val%imm_price,quotes(j),1.e-10_dp,reprice_err)
        end do
        read(u,*) m
        do j=1,m
            read(u,*) d,df
            call check(ois_df(curve,d),df,2.e-11_dp,df_err)
        end do
        nq=nq+n+m
        deallocate(strip,quotes,dfs,pillars)
    end do
    close(u)
    print '(i0,a,i0,a,es12.4,a,es12.4)',s," QuantLib curve panels, ",nq," discounts checked; max DF error ", &
        df_err,"; max repricing error in IMM points ",reprice_err

    ! Short synthetic holiday-end SR1: the forecast needs the full next fixing date.
    a=iso_day("2024-08-30")
    future=make_sofr_future(sofr_sr1,a,a+2,[a,a+4],empty,0.0_dp)
    if (sofr_future_pillar(future)/=a+4) error stop "forecast beyond contract end"
    call bootstrap_sofr_futures(a,[future],[95.0_dp],curve,report)
    if (report%status/=qf_ok) error stop "holiday end bootstrap"
    call check(ois_df(curve,a+4),1.0_dp/(1.0_dp+.05_dp*4/360),2.e-14_dp,df_err)
    val=sofr_future_price(future,a+1,curve)
    if (val%status/=qf_invalid) error stop "missing historical fixing accepted"

    call bootstrap_sofr_futures(a,[future,future],[95.0_dp,95.0_dp],curve,report)
    if (report%status/=qf_invalid.or.report%failed_input/=2) error stop "duplicate pillars"
    if (ieee_is_finite(ois_df(curve,a))) error stop "partial curve returned"

    ! CME example: rate 3.14155% rounds up to 3.1416% for SR3. A single
    ! accrual factor can introduce an ulp around an exact half tick.
    future=make_sofr_future(sofr_sr3,a,a+1,[a,a+1],[.0314155_dp],0.0_dp)
    val=sofr_future_price(future,a)
    if (val%status/=qf_ok) error stop "SR3 tie status"
    call check(val%rounded_final,96.8584_dp,5.e-13_dp,err)
contains
    subroutine check(value,target,tol,max_error)
        real(dp), intent(in) :: value,target,tol
        real(dp), intent(inout) :: max_error
        if (.not.ieee_is_finite(value)) error stop "nonfinite result"
        if (abs(value-target)>tol) then
            print *,i,j,value,target,tol
            error stop "reference mismatch"
        end if
        max_error=max(max_error,abs(value-target))
    end subroutine check
end program test_sofr_futures
