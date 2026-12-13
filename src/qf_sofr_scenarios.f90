! Native scenario extension; the underlying SOFR futures and OIS helpers are QuantLib adaptations.
module qf_sofr_scenarios
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp, qf_ok, qf_invalid
    use qf_ois, only: ois_schedule, ois_discount_curve, ois_swap, ois_swap_result
    use qf_sofr_futures, only: sofr_future
    use qf_sofr_curve, only: bootstrap_sofr_curve, sofr_curve_report
    implicit none
    private

    integer, parameter, public :: scenario_futures_quote=1, scenario_ois_quote=2, scenario_swap=3
    real(dp), parameter :: max_position=1.0e20_dp
    type, public :: sofr_scenario_result
        integer :: status, failed_leg, failed_input
        logical :: large_forward
        real(dp) :: swap_pnl, futures_pnl, total_pnl
        real(dp), allocatable :: swap_pnl_by_trade(:), futures_pnl_by_contract(:)
    end type sofr_scenario_result
    public :: reprice_sofr_portfolio
contains
    ! Rows are quotes (input order), columns are scenarios. A positive rate shock
    ! increases implied rates: subtract it from IMM (0.01 points per bp).
    ! Positive swap notional pays fixed. Positive futures position is long.
    ! Status covers the common inputs and baseline; individual failures appear in results.
    pure subroutine reprice_sofr_portfolio(asof, futures, imm, helpers, rates, swaps, fixed_rate, notional, &
                                           contracts, dollars_per_point, futures_bp, ois_bp, &
                                           base_swap_pv, baseline, results, buffer_days, forward_warning)
        integer, intent(in) :: asof
        type(sofr_future), intent(in) :: futures(:)
        type(ois_schedule), intent(in) :: helpers(:), swaps(:)
        real(dp), intent(in) :: imm(:), rates(:), fixed_rate(:), notional(:), contracts(:), dollars_per_point(:)
        real(dp), intent(in) :: futures_bp(:,:), ois_bp(:,:)
        real(dp), allocatable, intent(out) :: base_swap_pv(:)
        type(sofr_scenario_result), intent(out) :: baseline
        type(sofr_scenario_result), allocatable, intent(out) :: results(:)
        integer, optional, intent(in) :: buffer_days
        real(dp), optional, intent(in) :: forward_warning
        real(dp), allocatable :: base_unit(:), unit(:), price_moves(:)
        real(dp) :: na
        integer :: nf, nh, ns, nc, j, idx
        type(ois_discount_curve) :: curve
        type(sofr_curve_report) :: report

        na=ieee_value(0.0_dp,ieee_quiet_nan)
        baseline=empty_result()
        nf=size(futures)
        nh=size(helpers)
        ns=size(swaps)
        nc=size(futures_bp,2)
        allocate(results(nc))
        results=empty_result()
        if (nf<1.or.size(imm)/=nf.or.size(contracts)/=nf.or.size(dollars_per_point)/=nf) return
        if (size(rates)/=nh.or.size(fixed_rate)/=ns.or.size(notional)/=ns) return
        if (size(futures_bp,1)/=nf.or.size(ois_bp,1)/=nh.or.size(ois_bp,2)/=nc) return
        if (.not.all(ieee_is_finite(contracts)).or..not.all(ieee_is_finite(dollars_per_point))) return
        if (.not.all(ieee_is_finite(notional)).or..not.all(ieee_is_finite(fixed_rate))) return
        if (any(abs(contracts)>max_position).or.any(abs(notional)>max_position)) return
        if (any(dollars_per_point<=0.0_dp).or.any(dollars_per_point>max_position)) return

        allocate(base_unit(ns),unit(ns),price_moves(nf))
        call bootstrap_sofr_curve(asof,futures,imm,helpers,rates,curve,report,buffer_days,forward_warning)
        call mark_swaps(report,curve,baseline,base_unit)
        if (baseline%status/=qf_ok) return
        base_swap_pv=base_unit*notional
        baseline%swap_pnl=0
        baseline%futures_pnl=0
        baseline%total_pnl=0
        allocate(baseline%swap_pnl_by_trade(ns),baseline%futures_pnl_by_contract(nf),source=0.0_dp)
        do j=1,nc
            idx=bad_shock(futures_bp(:,j))
            if (idx/=0) then
                results(j)%failed_leg=scenario_futures_quote
                results(j)%failed_input=idx
                cycle
            end if
            idx=bad_shock(ois_bp(:,j))
            if (idx/=0) then
                results(j)%failed_leg=scenario_ois_quote
                results(j)%failed_input=idx
                cycle
            end if
            price_moves=-0.01_dp*futures_bp(:,j)
            call bootstrap_sofr_curve(asof,futures,imm+price_moves,helpers,rates+0.0001_dp*ois_bp(:,j), &
                                      curve,report,buffer_days,forward_warning)
            call mark_swaps(report,curve,results(j),unit)
            if (results(j)%status/=qf_ok) cycle
            results(j)%swap_pnl_by_trade=(unit-base_unit)*notional
            results(j)%futures_pnl_by_contract=contracts*dollars_per_point*price_moves
            results(j)%swap_pnl=sum(results(j)%swap_pnl_by_trade)
            results(j)%futures_pnl=sum(results(j)%futures_pnl_by_contract)
            results(j)%total_pnl=results(j)%swap_pnl+results(j)%futures_pnl
        end do
    contains
        pure function empty_result() result(r)
            type(sofr_scenario_result) :: r
            r%status=qf_invalid
            r%failed_leg=0
            r%failed_input=0
            r%large_forward=.false.
            r%swap_pnl=na
            r%futures_pnl=na
            r%total_pnl=na
        end function empty_result

        pure integer function bad_shock(shock) result(idx)
            real(dp), intent(in) :: shock(:)
            integer :: k
            do k=1,size(shock)
                idx=k
                if (.not.ieee_is_finite(shock(k))) return
                if (abs(shock(k))>1.0e6_dp) return
            end do
            idx=0
        end function bad_shock

        pure subroutine mark_swaps(curve_report, cv, r, pv)
            type(sofr_curve_report), intent(in) :: curve_report
            type(ois_discount_curve), intent(in) :: cv
            type(sofr_scenario_result), intent(inout) :: r
            real(dp), intent(out) :: pv(:)
            type(ois_swap_result) :: value
            integer :: k
            r%status=curve_report%status
            r%failed_leg=curve_report%failed_leg
            r%failed_input=curve_report%failed_input
            if (r%status/=qf_ok) return
            r%large_forward=any(curve_report%large_forward)
            do k=1,size(pv)
                value=ois_swap(swaps(k),cv,fixed_rate(k))
                if (value%status/=qf_ok) then
                    r%status=value%status
                    r%failed_leg=scenario_swap
                    r%failed_input=k
                    return
                end if
                pv(k)=value%payer_npv
            end do
        end subroutine mark_swaps
    end subroutine reprice_sofr_portfolio
end module qf_sofr_scenarios
