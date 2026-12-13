! Targeted QuantLib 1.44 overnight compounding, OIS valuation and log-linear bootstrap.
! See licenses/quantlib-ois.txt for attribution and license terms.
module qf_ois
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp, qf_ok, qf_invalid, qf_outside_bounds, qf_no_convergence
    use qf_dates, only: valid_day
    implicit none
    private
    real(dp), parameter :: max_logdf=40.0_dp, rate_tolerance=2.0e-13_dp
    integer, parameter :: max_helpers=2048

    type, public :: ois_discount_curve
        private
        integer, allocatable :: dates(:)
        real(dp), allocatable :: logs(:)
    end type ois_discount_curve

    ! Same accrual/reset dates for the fixed and overnight legs. Cash is paid on payment(:).
    type, public :: ois_schedule
        private
        integer, allocatable :: boundaries(:), payment(:)
        real(dp), allocatable :: fixed_tau(:)
    end type ois_schedule

    type, public :: ois_coupon_result
        real(dp) :: growth, rate
        integer :: status
    end type ois_coupon_result

    type, public :: ois_observation_row
        integer :: interest_start, interest_end, fixing, deposit_end, weight_days
    end type ois_observation_row

    type, public :: ois_observation_schedule
        private
        integer :: interest_days=0, weight_days=0
        logical :: shifted=.false.
        type(ois_observation_row), allocatable :: rows(:)
    end type ois_observation_schedule

    type, public :: ois_observed_coupon_result
        real(dp) :: growth, rate, cash_per_notional
        integer :: interest_days, weight_days, status
    end type ois_observed_coupon_result

    type, public :: ois_swap_result
        real(dp) :: floating_pv, fixed_annuity, par_rate, payer_npv
        integer :: status
    end type ois_swap_result

    type, public :: ois_bootstrap_report
        real(dp) :: max_abs_repricing_error
        integer :: status, failed_input
    end type ois_bootstrap_report

    public :: make_ois_curve, ois_df, make_ois_schedule, overnight_coupon, ois_swap, bootstrap_ois
    public :: make_ois_observation_schedule, ois_observation_rows, observed_overnight_coupon
    public :: ois_curve_nodes, ois_schedule_dates, ois_quote_rate, ois_curve_reference_day
contains
    pure elemental integer function ois_curve_reference_day(curve) result(day)
        type(ois_discount_curve), intent(in) :: curve
        day=0
        if (allocated(curve%dates)) day=curve%dates(1)
    end function ois_curve_reference_day

    pure subroutine ois_curve_nodes(curve, dates, discounts)
        type(ois_discount_curve), intent(in) :: curve
        integer, allocatable, intent(out) :: dates(:)
        real(dp), allocatable, intent(out) :: discounts(:)
        if (.not.allocated(curve%dates)) then
            allocate(dates(0),discounts(0))
            return
        end if
        dates=curve%dates
        discounts=exp(curve%logs)
    end subroutine ois_curve_nodes

    pure elemental subroutine ois_schedule_dates(schedule,start,finish,last_payment,periods)
        type(ois_schedule), intent(in) :: schedule
        integer, intent(out) :: start,finish,last_payment,periods
        start=0
        finish=0
        last_payment=0
        periods=0
        if (.not.allocated(schedule%payment)) return
        periods=size(schedule%payment)
        start=schedule%boundaries(1)
        finish=schedule%boundaries(periods+1)
        last_payment=schedule%payment(periods)
    end subroutine ois_schedule_dates

    ! Par quote only. For one payment the shared fixed/floating payment DF cancels,
    ! so even a later payment beyond the curve need not preclude a rate comparison.
    pure elemental function ois_quote_rate(schedule,curve) result(rate)
        type(ois_schedule), intent(in) :: schedule
        type(ois_discount_curve), intent(in) :: curve
        real(dp) :: rate,a,b
        type(ois_swap_result) :: swap
        rate=nan()
        if (.not.allocated(schedule%payment)) return
        if (size(schedule%payment)==1) then
            a=log_discount(curve,schedule%boundaries(1))
            b=log_discount(curve,schedule%boundaries(2))
            if (.not.ieee_is_finite(a).or..not.ieee_is_finite(b)) return
            if (schedule%fixed_tau(1)<1.e-200_dp) return
            rate=expm1(a-b)/schedule%fixed_tau(1)
        else
            swap=ois_swap(schedule,curve,0.0_dp)
            if (swap%status==qf_ok) rate=swap%par_rate
        end if
    end function ois_quote_rate

    pure elemental function nan() result(x)
        real(dp) :: x
        x=ieee_value(0.0_dp, ieee_quiet_nan)
    end function nan

    pure elemental function log1p(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        if (abs(x)<1.0e-4_dp) then
            y=x*(1.0_dp+x*(-0.5_dp+x*(1.0_dp/3.0_dp+x*(-0.25_dp+0.2_dp*x))))
        else
            y=log(1.0_dp+x)
        end if
    end function log1p

    pure elemental function expm1(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        if (abs(x)<1.0e-4_dp) then
            y=x*(1.0_dp+x*(0.5_dp+x*(1.0_dp/6.0_dp+x*(1.0_dp/24.0_dp+x/120.0_dp))))
        else
            y=exp(x)-1.0_dp
        end if
    end function expm1

    pure function make_ois_curve(dates, discounts) result(curve)
        integer, intent(in) :: dates(:)
        real(dp), intent(in) :: discounts(:)
        type(ois_discount_curve) :: curve
        real(dp), allocatable :: logs(:)
        integer :: n
        n=size(dates)
        if (n<1 .or. size(discounts)/=n) return
        if (.not.all(valid_day(dates)) .or. .not.all(ieee_is_finite(discounts))) return
        if (any(dates(2:)<=dates(:n-1)) .or. any(discounts<=0.0_dp)) return
        if (discounts(1)/=1.0_dp) return
        logs=log(discounts)
        if (any(abs(logs)>max_logdf)) return
        curve=ois_discount_curve(dates,logs)
    end function make_ois_curve

    pure elemental function log_discount(curve,day) result(value)
        type(ois_discount_curve), intent(in) :: curve
        integer, intent(in) :: day
        real(dp) :: value, weight
        integer :: lo,hi,mid
        value=nan()
        if (.not.allocated(curve%dates)) return
        lo=1
        hi=size(curve%dates)
        if (day<curve%dates(lo) .or. day>curve%dates(hi)) return
        do while (hi-lo>1)
            mid=lo+(hi-lo)/2
            if (day<curve%dates(mid)) then
                hi=mid
            else
                lo=mid
            end if
        end do
        value=curve%logs(lo)
        if (day==curve%dates(lo)) return
        weight=real(day-curve%dates(lo),dp)/real(curve%dates(hi)-curve%dates(lo),dp)
        value=value+weight*(curve%logs(hi)-value)
    end function log_discount

    pure elemental function ois_df(curve,day) result(df)
        type(ois_discount_curve), intent(in) :: curve
        integer, intent(in) :: day
        real(dp) :: df, value
        value=log_discount(curve,day)
        df=nan()
        if (ieee_is_finite(value)) df=exp(value)
    end function ois_df

    ! Unshifted ACT/360 coupon. known(:) is the realized prefix (optional same-day fixing).
    ! Each dates(i):dates(i+1) accrues at one rate, including weekends/holidays.
    pure function overnight_coupon(asof,dates,known,curve) result(coupon)
        integer, intent(in) :: asof, dates(:)
        real(dp), intent(in) :: known(:)
        type(ois_discount_curve), intent(in), optional :: curve
        type(ois_coupon_result) :: coupon
        integer :: n,m,i
        real(dp) :: growth_log, a,b, change
        coupon=ois_coupon_result(nan(),nan(),qf_invalid)
        n=size(dates)-1
        m=size(known)
        if (n<1 .or. m>n .or. .not.valid_day(asof)) return
        if (.not.all(valid_day(dates)) .or. any(dates(2:)<=dates(:n))) return
        if (.not.all(ieee_is_finite(known))) return
        if (any(abs(known)>100.0_dp)) return
        growth_log=0.0_dp
        do i=1,m
            if (dates(i)>asof) return
            change=known(i)*real(dates(i+1)-dates(i),dp)/360.0_dp
            if (change<=-1.0_dp) return
            growth_log=growth_log+log1p(change)
        end do
        if (m<n) then
            if (dates(m+1)<asof .or. .not.present(curve)) return
            a=log_discount(curve,dates(m+1))
            b=log_discount(curve,dates(n+1))
            if (.not.ieee_is_finite(a) .or. .not.ieee_is_finite(b)) then
                coupon%status=qf_outside_bounds
                return
            end if
            growth_log=growth_log+(a-b)
        end if
        if (abs(growth_log)>100.0_dp) then
            coupon%status=qf_outside_bounds
            return
        end if
        coupon%growth=expm1(growth_log)
        coupon%rate=coupon%growth*360.0_dp/real(dates(n+1)-dates(1),dp)
        coupon%status=qf_ok
    end function overnight_coupon

    ! business_days(:) contains every fixing business day (and no closures) in the covered window.
    ! Build the actual interest intervals and the shifted index deposit intervals separately.
    pure function make_ois_observation_schedule(start_day,end_day,business_days,lookback,lockout, &
                                               observation_shift) result(schedule)
        integer, intent(in) :: start_day,end_day,business_days(:),lookback,lockout
        logical, intent(in) :: observation_shift
        type(ois_observation_schedule) :: schedule
        integer :: n,first,last,i,j,k,fr,q
        if (.not.valid_day(start_day).or..not.valid_day(end_day).or.start_day>=end_day) return
        n=size(business_days)
        if (n<2.or.min(lookback,lockout)<0) return
        if (.not.all(valid_day(business_days))) return
        if (any(business_days(2:)<=business_days(:n-1))) return
        if (start_day<business_days(1).or.end_day>business_days(n)) return
        first=on_lower_bound(business_days,start_day)
        if (business_days(first)>start_day) first=first-1
        last=on_lower_bound(business_days,end_day)
        if (lookback>=first.or.lockout>=last-first) return
        allocate(schedule%rows(last-first))
        fr=last-1-lockout
        do i=first,last-1
            j=i-first+1
            k=i-lookback
            q=min(i,fr)-lookback
            associate(row=>schedule%rows(j))
                row%interest_start=max(start_day,business_days(i))
                row%interest_end=min(end_day,business_days(i+1))
                row%fixing=business_days(q)
                row%deposit_end=business_days(q+1)
                row%weight_days=row%interest_end-row%interest_start
                if (observation_shift.and.lookback>0) row%weight_days=business_days(k+1)-business_days(k)
            end associate
        end do
        schedule%shifted=observation_shift.and.lookback>0
        schedule%interest_days=end_day-start_day
        schedule%weight_days=sum(schedule%rows%weight_days)
    end function make_ois_observation_schedule

    pure function ois_observation_rows(schedule) result(rows)
        type(ois_observation_schedule), intent(in) :: schedule
        type(ois_observation_row), allocatable :: rows(:)
        if (allocated(schedule%rows)) then
            rows=schedule%rows
        else
            allocate(rows(0))
        end if
    end function ois_observation_rows

    pure integer function on_lower_bound(days,day) result(lo)
        integer, intent(in) :: days(:),day
        integer :: hi,mid
        lo=1
        hi=size(days)+1
        do while (lo<hi)
            mid=lo+(hi-lo)/2
            if (days(mid)<day) then
                lo=mid+1
            else
                hi=mid
            end if
        end do
    end function on_lower_bound

    ! Rates must be dated, strictly ordered, and actually known at the pricing cutoff.
    ! Lockout repeats the rate, not the day weight; project from the original deposit dates.
    pure function observed_overnight_coupon(asof,schedule,fixing_dates,fixings,curve,through_day) result(coupon)
        integer, intent(in) :: asof,fixing_dates(:)
        type(ois_observation_schedule), intent(in) :: schedule
        real(dp), intent(in) :: fixings(:)
        type(ois_discount_curve), intent(in), optional :: curve
        type(ois_observed_coupon_result) :: coupon
        integer, intent(in), optional :: through_day
        integer :: i,j,m,last_fixing,stop_day,first,weight,last
        real(dp) :: growth,rate,x,a,b
        logical :: known
        coupon=ois_observed_coupon_result(nan(),nan(),nan(),schedule%interest_days,schedule%weight_days,qf_invalid)
        m=size(fixings)
        if (.not.allocated(schedule%rows).or..not.valid_day(asof).or.size(fixing_dates)/=m) return
        if (.not.all(valid_day(fixing_dates)).or.any(fixing_dates>asof)) return
        if (m>1) then
            if (any(fixing_dates(2:)<=fixing_dates(:m-1))) return
        end if
        if (.not.all(ieee_is_finite(fixings))) return
        if (any(abs(fixings)>100)) return
        last=size(schedule%rows)
        first=schedule%rows(1)%interest_start
        stop_day=schedule%rows(last)%interest_end
        if (present(through_day)) then
            if (through_day<first.or.through_day>stop_day) return
            stop_day=through_day
        end if
        coupon%interest_days=stop_day-first
        coupon%weight_days=0
        if (stop_day==first) then
            coupon=ois_observed_coupon_result(0._dp,0._dp,0._dp,0,0,qf_ok)
            return
        end if
        last_fixing=0
        rate=0
        growth=0
        do i=1,last
            associate(row=>schedule%rows(i))
                if (row%interest_start>=stop_day) exit
                weight=row%weight_days
                if (.not.schedule%shifted) weight=min(row%interest_end,stop_day)-row%interest_start
                coupon%weight_days=coupon%weight_days+weight
                if (row%fixing/=last_fixing) then
                    j=on_lower_bound(fixing_dates,row%fixing)
                    known=.false.
                    if (j<=m) known=fixing_dates(j)==row%fixing
                    if (known) then
                        rate=fixings(j)
                    else
                        if (row%fixing<asof.or..not.present(curve)) return
                        a=log_discount(curve,row%fixing)
                        b=log_discount(curve,row%deposit_end)
                        if (.not.ieee_is_finite(a).or..not.ieee_is_finite(b)) then
                            coupon%status=qf_outside_bounds
                            return
                        end if
                        rate=expm1(a-b)*360.0_dp/real(row%deposit_end-row%fixing,dp)
                    end if
                    last_fixing=row%fixing
                end if
                x=rate*real(weight,dp)/360.0_dp
                if (x<=-1.0_dp) return
                growth=growth+log1p(x)
            end associate
        end do
        if (abs(growth)>100.0_dp) then
            coupon%status=qf_outside_bounds
            return
        end if
        coupon%growth=expm1(growth)
        coupon%rate=coupon%growth*360.0_dp/real(coupon%weight_days,dp)
        coupon%cash_per_notional=coupon%rate*real(coupon%interest_days,dp)/360.0_dp
        coupon%status=qf_ok
    end function observed_overnight_coupon

    pure function make_ois_schedule(boundaries,payment,fixed_tau) result(schedule)
        integer, intent(in) :: boundaries(:),payment(:)
        real(dp), intent(in) :: fixed_tau(:)
        type(ois_schedule) :: schedule
        integer :: n
        n=size(payment)
        if (n<1 .or. size(boundaries)/=n+1 .or. size(fixed_tau)/=n) return
        if (.not.all(valid_day(boundaries)) .or. .not.all(valid_day(payment))) return
        if (any(boundaries(2:)<=boundaries(:n)) .or. any(payment(2:)<=payment(:n-1))) return
        if (any(payment<boundaries(2:)) .or. .not.all(ieee_is_finite(fixed_tau))) return
        if (any(fixed_tau<=0.0_dp) .or. any(fixed_tau>100.0_dp)) return
        schedule=ois_schedule(boundaries,payment,fixed_tau)
    end function make_ois_schedule

    ! Fully forecast, unit notional. Optional distinct discount curve must share reference date.
    pure elemental function ois_swap(schedule,forecast,fixed_rate,discount) result(swap)
        type(ois_schedule), intent(in) :: schedule
        type(ois_discount_curve), intent(in) :: forecast
        real(dp), intent(in) :: fixed_rate
        type(ois_discount_curve), intent(in), optional :: discount
        type(ois_swap_result) :: swap
        real(dp) :: a,b,d,float_pv,annuity
        integer :: i
        swap=ois_swap_result(nan(),nan(),nan(),nan(),qf_invalid)
        if (.not.allocated(schedule%payment) .or. .not.allocated(forecast%dates)) return
        if (.not.ieee_is_finite(fixed_rate)) return
        if (abs(fixed_rate)>100.0_dp) return
        if (present(discount)) then
            if (.not.allocated(discount%dates)) return
            if (discount%dates(1)/=forecast%dates(1)) return
        end if
        a=log_discount(forecast,schedule%boundaries(1))
        swap%status=qf_outside_bounds
        if (.not.ieee_is_finite(a)) return
        float_pv=0.0_dp
        annuity=0.0_dp
        do i=1,size(schedule%payment)
            b=log_discount(forecast,schedule%boundaries(i+1))
            if (present(discount)) then
                d=log_discount(discount,schedule%payment(i))
            else
                d=log_discount(forecast,schedule%payment(i))
            end if
            if (.not.ieee_is_finite(b) .or. .not.ieee_is_finite(d)) return
            float_pv=float_pv+exp(d)*expm1(a-b)
            annuity=annuity+exp(d)*schedule%fixed_tau(i)
            a=b
        end do
        if (annuity<tiny(annuity)*1.0e100_dp) return
        if (abs(float_pv)>annuity*1.0e100_dp) return
        swap=ois_swap_result(float_pv,annuity,float_pv/annuity,float_pv-fixed_rate*annuity,qf_ok)
    end function ois_swap

    ! Single-curve calibration; latest payment is the QuantLib LastRelevantDate pillar.
    ! Reprice each helper before accepting the entire curve; no partial curve escapes on failure.
    pure subroutine bootstrap_ois(asof,schedules,quotes,curve,report,initial_curve)
        integer, intent(in) :: asof
        type(ois_schedule), intent(in) :: schedules(:)
        real(dp), intent(in) :: quotes(:)
        type(ois_discount_curve), intent(out) :: curve
        type(ois_bootstrap_report), intent(out) :: report
        type(ois_discount_curve), intent(in), optional :: initial_curve
        type(ois_discount_curve) :: trial
        type(ois_swap_result) :: swap
        integer :: n,i,j,k,q,key,steps,bracket,pillars(size(schedules)),order(size(schedules))
        real(dp) :: lo,hi,mid,fl,fh,f,error,center,width
        report=ois_bootstrap_report(nan(),qf_invalid,0)
        n=size(schedules)
        if (.not.valid_day(asof) .or. n<1 .or. n>max_helpers .or. size(quotes)/=n) return
        do i=1,n
            report%failed_input=i
            if (.not.allocated(schedules(i)%payment) .or. .not.ieee_is_finite(quotes(i))) return
            if (schedules(i)%boundaries(1)<asof .or. abs(quotes(i))>1.0_dp) return
            pillars(i)=maxval(schedules(i)%payment)
            order(i)=i
        end do
        do i=2,n
            key=order(i)
            j=i-1
            do while (j>=1)
                if (pillars(order(j))<=pillars(key)) exit
                order(j+1)=order(j)
                j=j-1
            end do
            order(j+1)=key
        end do
        trial=ois_discount_curve([asof],[0.0_dp])
        if (present(initial_curve)) then
            if (.not.allocated(initial_curve%dates)) return
            if (initial_curve%dates(1)/=asof) return
            trial=initial_curve
        end if
        do k=1,n
            i=order(k)
            report%failed_input=i
            report%status=qf_invalid
            q=size(trial%dates)
            if (size(schedules(i)%payment)==1) then
                if (schedules(i)%boundaries(2)<=trial%dates(q)) return
            end if
            if (pillars(i)<=trial%dates(q)) return
            trial%dates=[trial%dates,pillars(i)]
            center=trial%logs(q)
            trial%logs=[trial%logs,center]
            q=q+1
            report%status=qf_no_convergence
            width=.02_dp
            do bracket=1,14
                lo=max(-max_logdf,center-width)
                hi=min(max_logdf,center+width)
                trial%logs(q)=lo
                swap=ois_swap(schedules(i),trial,quotes(i))
                if (swap%status/=qf_ok) return
                fl=swap%par_rate-quotes(i)
                trial%logs(q)=hi
                swap=ois_swap(schedules(i),trial,quotes(i))
                if (swap%status/=qf_ok) return
                fh=swap%par_rate-quotes(i)
                if (min(abs(fl),abs(fh))<=0.05_dp*rate_tolerance) exit
                if (sign(1.0_dp,fl)/=sign(1.0_dp,fh)) exit
                width=2*width
            end do
            if (abs(fl)<=0.05_dp*rate_tolerance) then
                trial%logs(q)=lo
                cycle
            end if
            if (abs(fh)<=0.05_dp*rate_tolerance) cycle
            if (sign(1.0_dp,fl)==sign(1.0_dp,fh)) return
            do steps=1,90
                mid=lo+0.5_dp*(hi-lo)
                trial%logs(q)=mid
                swap=ois_swap(schedules(i),trial,quotes(i))
                if (swap%status/=qf_ok) return
                f=swap%par_rate-quotes(i)
                if (abs(f)<=0.05_dp*rate_tolerance) exit
                if (sign(1.0_dp,f)==sign(1.0_dp,fl)) then
                    lo=mid
                    fl=f
                else
                    hi=mid
                end if
            end do
            if (abs(f)>rate_tolerance) return
        end do
        error=0.0_dp
        do i=1,n
            report%failed_input=i
            swap=ois_swap(schedules(i),trial,quotes(i))
            if (swap%status/=qf_ok) return
            error=max(error,abs(swap%par_rate-quotes(i)))
        end do
        if (error>rate_tolerance) return
        curve=trial
        report=ois_bootstrap_report(error,qf_ok,0)
    end subroutine bootstrap_ois
end module qf_ois
