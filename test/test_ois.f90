program test_ois
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp, qf_ok, qf_invalid, qf_outside_bounds
    use qf_ois
    implicit none
    type(ois_discount_curve) :: forecast,discount
    type(ois_coupon_result) :: coupon
    type(ois_bootstrap_report) :: report
    type(ois_swap_result) :: swap
    type(ois_schedule), allocatable :: schedules(:)
    integer, allocatable :: dates(:),pay(:),pillars(:),nodes(:)
    real(dp), allocatable :: known(:),quotes(:),dfs(:),par(:),tau(:),ref(:),disc(:)
    integer :: u,n,asof,last,i,j,m,k,np,nmid,d,nchecks
    real(dp) :: df,amount,rate,error,markets,swap_error,npv,annuity,fixed,pv
    integer, parameter :: base=738886
    real(dp), parameter :: empty(0)=[real(dp)::]

    open(newunit=u,file="fixtures/ois.txt",status="old",action="read")
    read(u,*)
    read(u,*) n
    nchecks=n
    error=0.0_dp
    do i=1,n
        read(u,*) asof,last,df,m,k,amount,rate
        allocate(dates(m),known(k))
        read(u,*) dates
        if (k>0) read(u,*) known
        forecast=make_ois_curve([asof,last],[1.0_dp,df])
        coupon=overnight_coupon(asof,dates,known,forecast)
        if (coupon%status/=qf_ok) error stop "coupon status"
        call compare(coupon%growth,amount,8e-15_dp,error)
        call compare(coupon%rate,rate,3e-13_dp,error)
        deallocate(dates,known)
    end do
    print '(a,i0,a,es12.4)', "QuantLib SOFR coupons: ",n,", maximum absolute difference ",error

    read(u,*) n
    error=0.0_dp
    markets=0.0_dp
    m=0
    do i=1,n
        read(u,*) asof,np
        allocate(schedules(np),quotes(np),dfs(np),par(np),pillars(np))
        do j=1,np
            read(u,*) k,quotes(j),dfs(j),par(j)
            allocate(dates(k+1),pay(k),tau(k))
            read(u,*) dates
            read(u,*) pay
            read(u,*) tau
            schedules(j)=make_ois_schedule(dates,pay,tau)
            pillars(j)=pay(k)
            deallocate(dates,pay,tau)
        end do
        call bootstrap_ois(asof,schedules,quotes,forecast,report)
        if (report%status/=qf_ok.or.report%failed_input/=0) then
            print *,i,report
            error stop "bootstrap status"
        end if
        call compare(report%max_abs_repricing_error,0.0_dp,2e-13_dp,markets)
        do j=1,np
            call compare(ois_df(forecast,pillars(j)),dfs(j),5e-11_dp,error)
            swap=ois_swap(schedules(j),forecast,quotes(j))
            if (swap%status/=qf_ok) error stop "bootstrap swap status"
            call compare(swap%par_rate,par(j),5e-12_dp,markets)
            call compare(swap%payer_npv,0.0_dp,2e-13_dp,markets)
        end do
        deallocate(schedules,quotes,dfs,par,pillars)
        read(u,*) nmid
        do j=1,nmid
            read(u,*) d,df
            call compare(ois_df(forecast,d),df,5e-11_dp,error)
        end do
        m=m+np+nmid
    end do
    print '(a,i0,a,i0,a,es12.4,a,es12.4)', "QuantLib OIS curves: ",n,", discounts checked ",m, &
        ", maximum DF difference ",error,", maximum repricing difference ",markets

    read(u,*) n
    swap_error=0.0_dp
    do i=1,n
        read(u,*) k,m,fixed,npv,rate,pv,annuity
        allocate(nodes(k),ref(k),disc(k),schedules(1),dates(m+1),pay(m),tau(m))
        read(u,*) nodes
        read(u,*) ref
        read(u,*) disc
        read(u,*) dates
        read(u,*) pay
        read(u,*) tau
        forecast=make_ois_curve(nodes,ref)
        discount=make_ois_curve(nodes,disc)
        schedules(1)=make_ois_schedule(dates,pay,tau)
        swap=ois_swap(schedules(1),forecast,fixed,discount)
        if (swap%status/=qf_ok) error stop "dual curve swap status"
        call compare(swap%payer_npv,npv,2e-13_dp,swap_error)
        call compare(swap%par_rate,rate,2e-13_dp,swap_error)
        call compare(swap%floating_pv,pv,2e-13_dp,swap_error)
        call compare(swap%fixed_annuity,annuity,2e-13_dp,swap_error)
        deallocate(nodes,ref,disc,schedules,dates,pay,tau)
    end do
    close(u)
    print '(a,i0,a,es12.4)', "QuantLib dual-curve OIS swaps: ",n,", maximum absolute difference ",swap_error

    forecast=make_ois_curve([base,base+364],[1.0_dp,1.0_dp])
    coupon=overnight_coupon(base,[base,base+3],empty,forecast)
    if (coupon%status/=qf_ok.or.abs(coupon%rate)>tiny(1.0_dp)) error stop "zero rate"
    coupon=overnight_coupon(base+3,[base,base+3],[0.05_dp])
    if (coupon%status/=qf_ok) error stop "realized only needs no curve"
    call compare(coupon%growth,0.05_dp/120.0_dp,1e-15_dp,error)
    coupon=overnight_coupon(base+1,[base,base+3],empty,forecast)
    if (coupon%status/=qf_invalid) error stop "missing historical"
    coupon=overnight_coupon(base,[base+1,base+3],[0.03_dp],forecast)
    if (coupon%status/=qf_invalid) error stop "future fixing"
    coupon=overnight_coupon(base,[base,base+365],empty,forecast)
    if (coupon%status/=qf_outside_bounds) error stop "no extrapolation"

    allocate(schedules(2))
    schedules=make_ois_schedule([base,base+30],[base+30],[1.0_dp/12])
    call bootstrap_ois(base,schedules,[.01_dp,.02_dp],forecast,report)
    if (report%status/=qf_invalid.or.report%failed_input/=2) error stop "duplicate pillar"
    if (ieee_is_finite(ois_df(forecast,base))) error stop "partial curve returned"
    call bootstrap_ois(base,schedules(:1),[0.0_dp],forecast,report)
    if (report%status/=qf_ok) error stop "zero quote"
    call compare(ois_df(forecast,base+30),1.0_dp,1e-15_dp,error)

contains
    subroutine compare(actual,expected,tolerance,max_error)
        real(dp), intent(in) :: actual,expected,tolerance
        real(dp), intent(inout) :: max_error
        if (.not.ieee_is_finite(actual)) error stop "nonfinite result"
        if (abs(actual-expected)>tolerance) then
            print *,actual,expected,tolerance
            error stop "fixture mismatch"
        end if
        max_error=max(max_error,abs(actual-expected))
    end subroutine compare
end program test_ois
