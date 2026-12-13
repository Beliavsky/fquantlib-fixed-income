program test_combined_sofr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_dates, only: iso_day
    use qf_ois
    use qf_sofr_futures
    use qf_sofr_curve
    implicit none
    type(ois_discount_curve) :: curve
    type(sofr_curve_report) :: report
    type(sofr_future), allocatable :: futures(:)
    type(ois_schedule), allocatable :: swaps(:)
    type(sofr_future) :: f(2)
    type(ois_schedule) :: s(3)
    real(dp), allocatable :: future_quotes(:),rates(:),tau(:),future_df(:),swap_df(:),fair(:)
    integer, allocatable :: dates(:),pay(:),selection(:),pillars(:),pay_end(:)
    integer :: u,panels,case_id,asof,nf,no,buffer,i,kind,a,b,m,k,j,d
    real(dp) :: conv,df,df_error,fit_error,held_error,err
    real(dp), allocatable :: fix(:)
    real(dp), parameter :: none(0)=[real(dp)::]
    real(dp), parameter :: fprice(2)=[96.520852244075_dp,95.236122448980_dp], &
                           rlong=.043091923232778336_dp,r180=.04081632653061229_dp
    open(newunit=u,file="fixtures/combined_sofr.txt",status="old",action="read")
    read(u,*)
    read(u,*) panels
    df_error=0.0_dp
    fit_error=0.0_dp
    held_error=0.0_dp
    do case_id=1,panels
        read(u,*) asof,nf,no,buffer
        allocate(futures(nf),swaps(no),future_quotes(nf),rates(no),future_df(nf),swap_df(no),fair(no))
        allocate(selection(no),pillars(nf),pay_end(no))
        do i=1,nf
            read(u,*) kind,a,b,m,k,future_quotes(i),conv,future_df(i)
            allocate(dates(m),fix(k))
            read(u,*) dates
            if (k>0) read(u,*) fix
            futures(i)=make_sofr_future(kind,a,b,dates,fix,conv)
            pillars(i)=sofr_future_pillar(futures(i))
            deallocate(dates,fix)
        end do
        do i=1,no
            read(u,*) m,selection(i),rates(i),fair(i),swap_df(i)
            allocate(dates(m+1),pay(m),tau(m))
            read(u,*) dates
            read(u,*) pay
            read(u,*) tau
            swaps(i)=make_ois_schedule(dates,pay,tau)
            pay_end(i)=pay(m)
            deallocate(dates,pay,tau)
        end do
        call bootstrap_sofr_curve(asof,futures,future_quotes,swaps,rates,curve,report,buffer)
        if (report%status/=qf_ok) then
            print *,case_id,report%status,report%failed_leg,report%failed_input
            error stop "mixed bootstrap"
        end if
        if (any(report%ois_selection/=selection)) error stop "cutoff selection"
        if (report%retained_ois/=count(selection==sofr_ois_fit)) error stop "retained count"
        do i=1,nf
            call check(ois_df(curve,pillars(i)),future_df(i),5.e-11_dp,df_error)
        end do
        do i=1,no
            call check(ois_df(curve,pay_end(i)),swap_df(i),5.e-11_dp,df_error)
            if (selection(i)==sofr_ois_fit) then
                call check(report%ois_residual_bp(i),0.0_dp,2.e-9_dp,fit_error)
            else
                call check(report%ois_residual_bp(i),1.e4_dp*(fair(i)-rates(i)),5.e-7_dp,held_error)
            end if
        end do
        read(u,*) m
        do j=1,m
            read(u,*) d,df
            call check(ois_df(curve,d),df,5.e-11_dp,df_error)
        end do
        deallocate(futures,swaps,future_quotes,rates,future_df,swap_df,fair,selection,pillars,pay_end)
    end do
    close(u)
    print '(i0,3(a,es12.4))',panels," QuantLib panels; max DF difference ",df_error, &
        "; active OIS repricing error in bp ",fit_error,"; held-out OIS residual difference in bp ",held_error

    ! Algebraic futures and lagged-OIS benchmark on an abstract fixing calendar.
    asof=iso_day("2024-01-02")
    f(1)=make_sofr_future(sofr_sr3,asof,asof+90,[asof,asof+90],none,.0005_dp)
    f(2)=make_sofr_future(sofr_sr3,asof+90,asof+180,[asof+90,asof+180],none,.0007_dp)
    s(1)=make_ois_schedule([asof,asof+180,asof+360],[asof+184,asof+362],[.5_dp,.5_dp])
    s(2)=make_ois_schedule([asof,asof+180],[asof+182],[.5_dp])
    s(3)=make_ois_schedule([asof,asof+181],[asof+181],[181.0_dp/360])
    call bootstrap_sofr_curve(asof,f,fprice,s(:2),[rlong,r180+.0005_dp],curve,report)
    if (report%status/=qf_ok.or.report%retained_ois/=1) error stop "duplicate economic info selected"
    if (size(report%pillar_dates)/=4) error stop "lagged redundant quote invented a pillar"
    if (report%ois_selection(2)/=sofr_ois_overlap) error stop "accrual date vs payment date"
    err=0.0_dp
    call check(ois_df(curve,asof+362),.958_dp,2.e-13_dp,err)
    call check(report%ois_residual_bp(2),-5.0_dp,5.e-10_dp,err)

    ! The held-out single payment can have a par diagnostic even beyond curve coverage.
    call bootstrap_sofr_curve(asof,f,fprice,s(2:2),[r180+.0005_dp],curve,report)
    if (report%status/=qf_ok.or.report%retained_ois/=0) error stop "futures-only fallback"
    if (ieee_is_finite(ois_df(curve,asof+182))) error stop "unexpected extrapolation"
    call check(report%ois_residual_bp(1),-5.0_dp,5.e-10_dp,err)

    call bootstrap_sofr_curve(asof,f,fprice,s,[rlong,r180,r180+.0005_dp],curve,report)
    if (report%status/=qf_ok.or.report%retained_ois/=2) error stop "near-collision valid bootstrap"
    call check(report%segment_forward(3),.13045404565131_dp,2.e-11_dp,err)
    if (.not.report%large_forward(3)) error stop "one-day forward not flagged"
    print '(a,f10.6,a)',"Near-collision forward ",100*report%segment_forward(3),"% (flagged, not clipped)"

    call bootstrap_sofr_curve(asof,f,fprice,s,[rlong,r180,r180+.0005_dp],curve,report,buffer_days=2)
    if (report%status/=qf_ok.or.report%retained_ois/=1) error stop "buffer selection"
    if (report%ois_selection(3)/=sofr_ois_buffer.or.any(report%large_forward)) error stop "buffer did not remove spike"

    call bootstrap_sofr_curve(asof,f,fprice,[s(1),s(2),s(1)],[rlong,r180,rlong+.001_dp],curve,report)
    if (report%status/=qf_invalid.or.report%failed_leg/=sofr_leg_ois.or.report%failed_input/=3) &
        error stop "duplicate active OIS pillar or incorrect input row"
    if (ieee_is_finite(ois_df(curve,asof))) error stop "partial curve returned"
contains
    subroutine check(value,target,tol,max_error)
        real(dp), intent(in) :: value,target,tol
        real(dp), intent(inout) :: max_error
        if (.not.ieee_is_finite(value)) error stop "nonfinite comparison"
        if (abs(value-target)>tol) then
            print *,case_id,value,target,tol
            error stop "reference mismatch"
        end if
        max_error=max(max_error,abs(value-target))
    end subroutine check
end program test_combined_sofr
