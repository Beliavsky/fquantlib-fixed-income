program test_sofr_scenarios
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_is_nan
    use qf_equity, only: dp, qf_ok, qf_outside_bounds
    use qf_dates, only: iso_day
    use qf_ois, only: ois_schedule, make_ois_schedule
    use qf_sofr_futures, only: sofr_future, sofr_sr3, make_sofr_future
    use qf_sofr_scenarios
    implicit none
    integer, parameter :: n=8, ns=16
    real(dp), parameter :: tau=91.0_dp/360, nominal=1.e8_dp, none(0)=[real(dp)::], &
        quotes(n)=[95.895_dp,96.290_dp,96.605_dp,96.815_dp,96.940_dp,96.985_dp,96.965_dp,96.910_dp], &
        contracts(n)=[-100._dp,-99._dp,-99._dp,-98._dp,-97._dp,-96._dp,-95._dp,-95._dp], &
        mult(n)=2500._dp
    real(dp) :: rates(n), dt(n), dfs(0:n), coupon, shock(n,ns), hs(0,ns), expected, fut_expected
    real(dp) :: sm(n,3), hm(2,3), helper_rate(2), long_df, long_df_new, frac, long_coupon
    real(dp), allocatable :: pv(:)
    type(sofr_future) :: futures(n)
    type(ois_schedule) :: swaps(2), no_helpers(0), helpers(2)
    type(sofr_scenario_result) :: base
    type(sofr_scenario_result), allocatable :: out(:)
    integer :: dates(0:n), asof, i, j, k

    asof=iso_day("2025-06-18")
    dt=tau
    dates=[(asof+91*i,i=0,n)]
    do i=1,n
        futures(i)=make_sofr_future(sofr_sr3,dates(i-1),dates(i),[(k,k=dates(i-1),dates(i))],none,0.0_dp)
    end do
    swaps(1)=make_ois_schedule(dates,dates(1:),dt)
    rates=(100-quotes)*.01_dp
    dfs=discounts(rates)
    coupon=(1-dfs(n))/(tau*sum(dfs(1:)))
    call near(coupon,.033303772940857033_dp,1.e-15_dp,"reference coupon")
    shock=0
    shock(:,2)=-1
    shock(:,3)=-100
    shock(:,4)=100
    shock(:4,5)=-25
    shock(5:,5)=25
    shock(:,6)=-shock(:,5)
    do i=1,n
        shock(i,6+i)=-1
    end do
    shock(2,15)=ieee_value(0.0_dp,ieee_quiet_nan)
    shock(:,16)=2.e4_dp ! finite shock produces out-of-range futures quotes
    call reprice_sofr_portfolio(asof,futures,quotes,no_helpers,none,swaps(:1),[coupon],[-nominal],contracts,mult, &
                                shock,hs,pv,base,out)
    if (base%status/=qf_ok) error stop "baseline"
    call near(pv(1),0._dp,1.e-4_dp,"base PV")
    if (abs(out(1)%total_pnl)>tiny(1._dp)) error stop "zero shock"
    do j=1,14
        if (out(j)%status/=qf_ok) error stop "valid scenario"
        dfs=discounts(rates+.0001_dp*shock(:,j))
        expected=nominal*(coupon*tau*sum(dfs(1:))-(1-dfs(n)))
        fut_expected=sum(-25*contracts*shock(:,j))
        call near(out(j)%swap_pnl,expected,1.e-4_dp,"swap P&L")
        call near(out(j)%futures_pnl,fut_expected,1.e-9_dp,"futures P&L")
        call near(out(j)%total_pnl,expected+fut_expected,1.e-4_dp,"net P&L")
        do i=1,n
            call near(out(j)%futures_pnl_by_contract(i),-25*contracts(i)*shock(i,j),1.e-9_dp,"contract P&L")
        end do
    end do
    call near(out(2)%total_pnl,5.6937207_dp,1.e-4_dp,"parallel reference")
    call near(out(5)%total_pnl,-157.4902146_dp,1.e-4_dp,"twist reference")
    if (out(15)%status==qf_ok.or.out(15)%failed_leg/=scenario_futures_quote.or.out(15)%failed_input/=2) &
        error stop "NaN diagnostic"
    if (.not.ieee_is_nan(out(15)%total_pnl).or.allocated(out(15)%swap_pnl_by_trade)) error stop "failed P&L"
    if (out(16)%status==qf_ok.or.out(16)%failed_leg/=scenario_futures_quote) error stop "invalid bootstrap diagnostic"

    ! One forward-start OIS extends the curve; another helper overlaps the futures and is held out.
    frac=180._dp/360
    helpers(1)=make_ois_schedule([dates(n),dates(n)+180],[dates(n)+180],[frac])
    helpers(2)=make_ois_schedule([asof,dates(1)],[dates(1)],[tau])
    swaps(2)=helpers(1)
    long_coupon=.04_dp
    helper_rate=[long_coupon,rates(1)]
    sm=0
    hm=0
    hm(1,1)=25
    hm(2,2)=50
    sm(:,3)=10
    hm(1,3)=-20
    call reprice_sofr_portfolio(asof,futures,quotes,helpers,helper_rate,swaps,[coupon,long_coupon], &
        [-nominal,2*nominal],contracts,mult,sm,hm,pv,base,out)
    if (base%status/=qf_ok.or.any(out%status/=qf_ok)) error stop "mixed scenario"
    call near(sum(abs(pv)),0._dp,1.e-4_dp,"mixed base PV")
    do j=1,3
        dfs=discounts(rates+.0001_dp*sm(:,j))
        long_df=dfs(n)
        long_df_new=long_df/(1+frac*(long_coupon+.0001_dp*hm(1,j)))
        expected=2*nominal*(long_df-long_df_new*(1+long_coupon*frac))
        call near(out(j)%swap_pnl_by_trade(2),expected,1.e-4_dp,"OIS pillar shock")
        call near(out(j)%swap_pnl,out(j)%swap_pnl_by_trade(1)+expected,1.e-4_dp,"signed two swaps")
    end do
    call near(out(2)%total_pnl,0._dp,1.e-9_dp,"held-out OIS shock")
    call reprice_sofr_portfolio(asof,futures,quotes,no_helpers,none,swaps,[coupon,long_coupon], &
        [-nominal,2*nominal],contracts,mult,shock,hs,pv,base,out)
    if (base%status/=qf_outside_bounds.or.base%failed_leg/=scenario_swap.or.base%failed_input/=2) &
        error stop "uncovered trade"
    if (allocated(pv).or.any(out%status==qf_ok)) error stop "invalid baseline output"
    print '(a)',"SOFR scenario tests passed"
contains
    pure function discounts(r) result(d)
        real(dp), intent(in) :: r(n)
        real(dp) :: d(0:n)
        integer :: l
        d(0)=1
        do l=1,n
            d(l)=d(l-1)/(1+tau*r(l))
        end do
    end function discounts
    subroutine near(x,y,tol,label)
        real(dp), intent(in) :: x,y,tol
        character(*), intent(in) :: label
        if (ieee_is_nan(x)) error stop label
        if (abs(x-y)>tol) then
            print *,label,x,y,abs(x-y)
            error stop "mismatch"
        end if
    end subroutine near
end program test_sofr_scenarios
