program test_ois_observations
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_dates, only: iso_day
    use qf_ois
    implicit none
    type(ois_observation_schedule) :: schedule
    type(ois_observation_row), allocatable :: rows(:)
    type(ois_observed_coupon_result) :: c
    type(ois_coupon_result) :: baseline
    type(ois_discount_curve) :: curve
    integer, allocatable :: calendar(:),known_dates(:),expected(:)
    real(dp), allocatable :: known(:)
    integer :: u,count,n,i,j,asof,first,last,look,lock,sh,m,er
    integer :: days(11), empty(0)
    real(dp) :: df,rate,amount,max_rate,max_amount,dfs(6), none(0)
    real(dp), parameter :: june(*)=[.0239_dp,.0241_dp,.0243_dp,.0242_dp,.0250_dp]
    real(dp), parameter :: july(*)=[.0242_dp,.0251_dp,.0256_dp,.0259_dp,.0248_dp]
    character(10), parameter :: holiday_panel(*)=[character(10)::"2019-06-24","2019-06-25","2019-06-26", &
         "2019-06-27","2019-06-28","2019-07-01","2019-07-02","2019-07-03","2019-07-05","2019-07-08","2019-07-09"]

    open(newunit=u,file="fixtures/ois_observations.txt",action="read",status="old")
    read(u,*) count,n,df
    allocate(calendar(n))
    read(u,*) calendar
    curve=make_ois_curve(calendar([1,n]),[1.0_dp,df])
    max_rate=0
    max_amount=0
    do i=1,count
        read(u,*) asof,first,last,look,lock,sh,m,rate,amount
        allocate(known_dates(m),known(m))
        do j=1,m
            read(u,*) known_dates(j),known(j)
        end do
        schedule=make_ois_observation_schedule(first,last,calendar,look,lock,sh==1)
        rows=ois_observation_rows(schedule)
        allocate(expected(size(rows)))
        read(u,*) er,expected
        if (er/=size(rows).or.any(expected/=rows%fixing)) error stop "fixing date mismatch"
        c=observed_overnight_coupon(asof,schedule,known_dates,known,curve)
        if (c%status/=qf_ok) error stop "QuantLib fixture status"
        max_rate=max(max_rate,abs(c%rate-rate))
        max_amount=max(max_amount,abs(c%cash_per_notional-amount))
        deallocate(expected,known_dates,known)
    end do
    close(u)
    if (max_rate>3.e-13_dp.or.max_amount>1.e-14_dp) then
        print *,max_rate,max_amount
        error stop "QuantLib coupon mismatch"
    end if
    print '(i0,a,2es13.4)',count," direct QuantLib coupon cases, max rate and amount errors ",max_rate,max_amount

    ! Historical inputs for July 4 week, with the index and cash accrual clocks checked separately.
    days=iso_day(holiday_panel)
    schedule=make_ois_observation_schedule(days(6),days(11),days,0,0,.false.)
    c=observed_overnight_coupon(days(11),schedule,days(6:10),july)
    baseline=overnight_coupon(days(11),days(6:11),july)
    if (c%status/=qf_ok.or.abs(c%growth-baseline%growth)>1.e-16_dp) error stop "default parity"
    call cash(56400.7417484824_dp,8)
    schedule=make_ois_observation_schedule(days(6),days(11),days,5,0,.false.)
    c=observed_overnight_coupon(days(11),schedule,days(:5),june)
    call cash(53955.3652032799_dp,8)
    schedule=make_ois_observation_schedule(days(6),days(11),days,5,0,.true.)
    c=observed_overnight_coupon(days(11),schedule,days(:5),june)
    call cash(54453.9069078943_dp,7)
    dfs(1)=1
    do j=1,5
        dfs(j+1)=dfs(j)/(1+june(j)*real(days(j+1)-days(j),dp)/360)
    end do
    curve=make_ois_curve(days(:6),dfs)
    c=observed_overnight_coupon(days(1),schedule,empty,none,curve)
    call cash(54453.9069078943_dp,7)
    if (abs(c%growth-(1/dfs(6)-1))>3.e-16_dp) error stop "forecast endpoint identity"
    c=observed_overnight_coupon(days(3),schedule,days(:2),june(:2),curve)
    call cash(54453.9069078943_dp,7)
    c=observed_overnight_coupon(days(3),schedule,days(:1),june(:1),curve)
    if (c%status/=qf_invalid) error stop "missing historical fixing"
    c=observed_overnight_coupon(days(1),schedule,days(:2),june(:2),curve)
    if (c%status/=qf_invalid) error stop "future fixing input"
    schedule=make_ois_observation_schedule(days(6),days(11),days,5,2,.false.)
    c=observed_overnight_coupon(days(11),schedule,days(:3),june(:3))
    call cash(53844.1906778836_dp,8)
    schedule=make_ois_observation_schedule(days(6),days(11),days,5,2,.true.)
    c=observed_overnight_coupon(days(3),schedule,days(:3),june(:3),curve)
    call cash(53818.8203572568_dp,7)
    rows=ois_observation_rows(schedule)
    if (any(rows%fixing/=days([1,2,3,3,3])).or.any(rows%weight_days/=[1,1,1,1,3])) error stop "lockout rows"
    c=observed_overnight_coupon(days(1),schedule,empty,none,curve)
    call cash(53818.8203572568_dp,7)
    schedule=make_ois_observation_schedule(days(6),days(11),days,5,5,.true.)
    c=observed_overnight_coupon(days(11),schedule,days(:5),june)
    if (c%status/=qf_invalid) error stop "lockout too long"
    schedule=make_ois_observation_schedule(days(6),days(11),days,6,2,.true.)
    c=observed_overnight_coupon(days(11),schedule,days(:5),june)
    if (c%status/=qf_invalid) error stop "lookback coverage"
contains
    subroutine cash(expected_cash,weight)
        real(dp),intent(in) :: expected_cash
        integer,intent(in) :: weight
        if (c%status/=qf_ok.or.c%interest_days/=8.or.c%weight_days/=weight) error stop "coupon clocks"
        if (abs(c%cash_per_notional*1.e8_dp-expected_cash)>2.e-7_dp) then
            print *,c%cash_per_notional*1.e8_dp,expected_cash
            error stop "holiday panel cash"
        end if
    end subroutine cash
end program test_ois_observations
