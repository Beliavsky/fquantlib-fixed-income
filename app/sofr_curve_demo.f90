program sofr_curve_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,ois_schedule,make_ois_schedule,ois_df
    use qf_sofr_futures, only: sofr_future,sofr_sr3,make_sofr_future
    use qf_sofr_curve
    implicit none
    integer :: asof,buf,i
    type(sofr_future) :: f(2)
    type(ois_schedule) :: s(3)
    type(ois_discount_curve) :: curve
    type(sofr_curve_report) :: report
    real(dp), parameter :: no_fix(0)=[real(dp)::],qx(2)=[96.520852244075_dp,95.236122448980_dp], &
        r180=.04081632653061229_dp, rates(3)=[.043091923232778336_dp,r180+.0005_dp,r180+.0005_dp]
    character(8), parameter :: select(3)=["fit     ","buffer  ","overlap "]

    asof=iso_day("2024-01-02")
    f(1)=make_sofr_future(sofr_sr3,asof,asof+90,[asof,asof+90],no_fix,.0005_dp)
    f(2)=make_sofr_future(sofr_sr3,asof+90,asof+180,[asof+90,asof+180],no_fix,.0007_dp)
    s(1)=make_ois_schedule([asof,asof+180,asof+360],[asof+184,asof+362],[.5_dp,.5_dp])
    s(2)=make_ois_schedule([asof,asof+180],[asof+182],[.5_dp])
    s(3)=make_ois_schedule([asof,asof+181],[asof+181],[181.0_dp/360])
    do buf=0,2,2
        call bootstrap_sofr_curve(asof,f,qx,s,rates,curve,report,buffer_days=buf)
        if (report%status/=qf_ok) error stop "combined SOFR curve failed"
        print '(/a,i0,a,es12.4)',"OIS buffer days: ",buf, &
            "; max futures residual (IMM points): ",report%max_futures_error_imm
        print '(a)',"OIS row   Selection   Quote (%)   Model minus quote (bp)"
        do i=1,size(s)
            print '(i7,4x,a8,2f17.7)',i,select(report%ois_selection(i)),100*rates(i),report%ois_residual_bp(i)
        end do
        print '(a)',"Pillar day  Discount factor  Segment forward (%)"
        do i=2,size(report%pillar_dates)
            print '(i10,2f17.8,1x,a)',report%pillar_dates(i)-asof,ois_df(curve,report%pillar_dates(i)), &
                100*report%segment_forward(i-1),merge("FLAG","    ",report%large_forward(i-1))
        end do
    end do
end program sofr_curve_demo
