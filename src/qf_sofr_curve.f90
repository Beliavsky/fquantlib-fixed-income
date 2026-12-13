! Native futures-first integration of the QuantLib-derived SOFR pricers.
module qf_sofr_curve
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_no_convergence
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_schedule,ois_bootstrap_report,ois_curve_nodes,ois_schedule_dates, &
                      ois_quote_rate,bootstrap_ois
    use qf_sofr_futures, only: sofr_future,sofr_future_result,bootstrap_sofr_futures,sofr_future_price
    implicit none
    private
    integer, parameter, public :: sofr_ois_fit=1,sofr_ois_buffer=2,sofr_ois_overlap=3
    integer, parameter, public :: sofr_leg_futures=1,sofr_leg_ois=2
    type, public :: sofr_curve_report
        integer :: status,failed_leg,failed_input,last_futures_pillar,ois_cutoff,retained_ois
        integer, allocatable :: ois_selection(:),pillar_dates(:)
        real(dp), allocatable :: futures_residual_imm(:),ois_residual_bp(:),segment_forward(:)
        logical, allocatable :: large_forward(:)
        real(dp) :: max_futures_error_imm,max_retained_ois_error_bp
    end type sofr_curve_report
    public :: bootstrap_sofr_curve
contains
    pure subroutine bootstrap_sofr_curve(asof,futures,prices,schedules,rates,curve,report,buffer_days,forward_warning)
        integer, intent(in) :: asof
        type(sofr_future), intent(in) :: futures(:)
        real(dp), intent(in) :: prices(:),rates(:)
        type(ois_schedule), intent(in) :: schedules(:)
        type(ois_discount_curve), intent(out) :: curve
        type(sofr_curve_report), intent(out) :: report
        integer, optional, intent(in) :: buffer_days
        real(dp), optional, intent(in) :: forward_warning
        type(ois_discount_curve) :: short_end,trial
        type(ois_bootstrap_report) :: stage
        type(sofr_future_result) :: future
        integer :: nf,no,i,m,buff,start,finish,payment,periods
        integer, allocatable :: which(:),dates(:)
        real(dp), allocatable :: dfs(:)
        real(dp) :: na,limit,model_rate
        logical, allocatable :: use_it(:)

        na=ieee_value(0.0_dp,ieee_quiet_nan)
        report%status=qf_invalid
        report%failed_leg=0
        report%failed_input=0
        report%last_futures_pillar=0
        report%ois_cutoff=0
        report%retained_ois=0
        report%max_futures_error_imm=na
        report%max_retained_ois_error_bp=na
        nf=size(futures)
        no=size(schedules)
        if (.not.valid_day(asof).or.nf<1.or.nf>2048.or.no>2048) return
        if (size(prices)/=nf.or.size(rates)/=no) return
        buff=0
        if (present(buffer_days)) buff=buffer_days
        if (buff<0.or.buff>3660) return
        limit=.10_dp
        if (present(forward_warning)) limit=forward_warning
        if (.not.ieee_is_finite(limit)) return
        if (limit<=0.0_dp) return
        allocate(report%ois_selection(no),source=0)
        allocate(report%futures_residual_imm(nf),report%ois_residual_bp(no),source=na)
        allocate(use_it(no),source=.false.)

        call bootstrap_sofr_futures(asof,futures,prices,short_end,stage)
        if (stage%status/=qf_ok) then
            report%status=stage%status
            report%failed_leg=sofr_leg_futures
            report%failed_input=stage%failed_input
            return
        end if
        call ois_curve_nodes(short_end,dates,dfs)
        report%last_futures_pillar=dates(size(dates))
        report%ois_cutoff=report%last_futures_pillar+buff
        if (.not.valid_day(report%ois_cutoff)) return

        report%failed_leg=sofr_leg_ois
        do i=1,no
            report%failed_input=i
            call ois_schedule_dates(schedules(i),start,finish,payment,periods)
            if (periods==0.or.start<asof.or..not.ieee_is_finite(rates(i))) return
            if (abs(rates(i))>1.0_dp) return
            if (finish<=report%last_futures_pillar) then
                report%ois_selection(i)=sofr_ois_overlap
            else if (finish<=report%ois_cutoff) then
                report%ois_selection(i)=sofr_ois_buffer
            else
                report%ois_selection(i)=sofr_ois_fit
                use_it(i)=.true.
            end if
        end do
        report%retained_ois=count(use_it)
        if (report%retained_ois>0) then
            which=pack([(i,i=1,no)],use_it)
            call bootstrap_ois(asof,pack(schedules,use_it),pack(rates,use_it),trial,stage,short_end)
            if (stage%status/=qf_ok) then
                report%status=stage%status
                report%failed_input=0
                if (stage%failed_input>0) report%failed_input=which(stage%failed_input)
                return
            end if
        else
            trial=short_end
        end if

        report%status=qf_no_convergence
        report%failed_leg=sofr_leg_futures
        do i=1,nf
            report%failed_input=i
            future=sofr_future_price(futures(i),asof,trial)
            if (future%status/=qf_ok) return
            report%futures_residual_imm(i)=future%imm_price-prices(i)
            if (abs(report%futures_residual_imm(i))>2.e-10_dp) return
        end do
        report%max_futures_error_imm=maxval(abs(report%futures_residual_imm))
        report%failed_leg=sofr_leg_ois
        report%max_retained_ois_error_bp=0.0_dp
        do i=1,no
            report%failed_input=i
            model_rate=ois_quote_rate(schedules(i),trial)
            if (.not.ieee_is_finite(model_rate)) then
                if (use_it(i)) return
                cycle
            end if
            report%ois_residual_bp(i)=(model_rate-rates(i))*1.e4_dp
            if (use_it(i)) then
                if (abs(report%ois_residual_bp(i))>2.e-9_dp) return
                report%max_retained_ois_error_bp=max(report%max_retained_ois_error_bp,abs(report%ois_residual_bp(i)))
            end if
        end do
        call ois_curve_nodes(trial,dates,dfs)
        m=size(dates)
        report%pillar_dates=dates
        report%segment_forward=-365.0_dp*(log(dfs(2:))-log(dfs(:m-1)))/real(dates(2:)-dates(:m-1),dp)
        report%large_forward=abs(report%segment_forward)>limit
        report%failed_leg=0
        report%failed_input=0
        report%status=qf_ok
        curve=trial
    end subroutine bootstrap_sofr_curve
end module qf_sofr_curve
