program ois_demo
    use qf_equity, only: dp, qf_ok
    use qf_dates, only: iso_day
    use qf_ois
    implicit none
    type(ois_schedule) :: schedules(3)
    type(ois_discount_curve) :: curve
    type(ois_bootstrap_report) :: report
    type(ois_swap_result) :: swap
    real(dp), parameter :: quote(3)=[.050_dp,.046_dp,.041_dp]
    integer :: ref,t(4),lag,i
    real(dp) :: tau(3)

    ref=iso_day("2024-01-02")
    t=iso_day(["2024-01-04","2024-07-05","2025-01-06","2026-01-05"])
    tau=real(t(2:)-t(:3),dp)/360
    do lag=0,2,2
        schedules(1)=make_ois_schedule(t(:2),t(2:2)+lag,tau(:1))
        schedules(2)=make_ois_schedule([t(1),t(3)],[t(3)+lag],[sum(tau(:2))])
        schedules(3)=make_ois_schedule([t(1),t(3),t(4)],t(3:4)+lag,[sum(tau(:2)),tau(3)])
        call bootstrap_ois(ref,schedules,quote,curve,report)
        if (report%status/=qf_ok) error stop "OIS bootstrap failed"
        print '(a,i0,a,es12.4)', "Payment lag in calendar days: ",lag, &
            "; max par-rate residual: ",report%max_abs_repricing_error
        print '(a)', " payment ordinal        par rate         discount"
        do i=1,size(schedules)
            swap=ois_swap(schedules(i),curve,quote(i))
            if (swap%status/=qf_ok) error stop "OIS swap failed"
            print '(i16,2f17.10)',t(i+1)+lag,swap%par_rate,ois_df(curve,t(i+1)+lag)
        end do
    end do
end program ois_demo
