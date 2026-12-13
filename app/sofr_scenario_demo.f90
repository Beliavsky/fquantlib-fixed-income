program sofr_scenario_demo
    use qf_equity, only: dp, qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_schedule, make_ois_schedule
    use qf_sofr_futures, only: sofr_future, sofr_sr3, make_sofr_future
    use qf_sofr_scenarios, only: sofr_scenario_result, reprice_sofr_portfolio
    implicit none
    integer :: dates(9), i, j, lo, hi
    type(sofr_future) :: futures(8)
    type(ois_schedule) :: swaps(1), helpers(0)
    type(sofr_scenario_result) :: baseline
    type(sofr_scenario_result), allocatable :: results(:)
    real(dp), allocatable :: pv(:)
    real(dp) :: shock(8,5), helper_shock(0,5)
    real(dp), parameter :: imm(8)=[95.895_dp,96.290_dp,96.605_dp,96.815_dp,96.940_dp,96.985_dp,96.965_dp,96.910_dp], &
        lots(8)=[-100.0_dp,-99.0_dp,-99.0_dp,-98.0_dp,-97.0_dp,-96.0_dp,-95.0_dp,-95.0_dp], &
        tau(8)=91.0_dp/360, multipliers(8)=2500.0_dp, empty(0)=[real(dp)::], coupon(1)=[.033303772940857033_dp]
    character(22), parameter :: labels(*)=[character(22)::"Rates -1 bp","Rates -100 bp","Rates +100 bp", &
        "Front -25, back +25","Front +25, back -25"]

    dates(1)=iso_day("2025-06-18")
    do i=1,8
        lo=dates(i)
        hi=lo+91
        dates(i+1)=hi
        ! Daily synthetic grid. With no realized fixings the compound forecasts telescope.
        futures(i)=make_sofr_future(sofr_sr3,lo,hi,[(j,j=lo,hi)],empty,0.0_dp)
    end do
    swaps(1)=make_ois_schedule(dates,dates(2:),tau)
    shock(:,1)=-1
    shock(:,2)=-100
    shock(:,3)=100
    shock(:4,4)=-25
    shock(5:,4)=25
    shock(:,5)=-shock(:,4)
    call reprice_sofr_portfolio(dates(1),futures,imm,helpers,empty,swaps,coupon,[-1.e8_dp],lots,multipliers, &
                                shock,helper_shock,pv,baseline,results)
    if (baseline%status/=qf_ok) error stop "scenario demo baseline"
    print '(a,f12.2)',"Base receive-fixed PV, USD: ",pv(1)
    print '(a)',"Scenario                     Swap P&L     Futures P&L        Net P&L (USD)"
    do j=1,size(results)
        if (results(j)%status/=qf_ok) error stop "scenario demo shock"
        print '(a22,3f16.2)',labels(j),results(j)%swap_pnl,results(j)%futures_pnl,results(j)%total_pnl
    end do
end program sofr_scenario_demo
