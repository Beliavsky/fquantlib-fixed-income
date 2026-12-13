! Adapted from QuantLib 1.44 CreditDefaultSwap's flat-hazard quote methods.
module qf_cds_conversion
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds,qf_ill_conditioned,qf_no_convergence
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_curve_reference_day
    use qf_risky_bond, only: bond_survival_curve,make_bond_survival_curve
    use qf_isda_cds, only: price_isda_cds,isda_cds_result,cds_cash_settlement,cds_buyer
    implicit none
    private
    integer, parameter, public :: cds_from_spread=1,cds_from_upfront=2
    real(dp), parameter :: pv_tolerance=8.e-15_dp, max_log_loss=39._dp
    type, public :: cds_conversion_result
        real(dp) :: flat_hazard,conventional_spread,clean_upfront,clean_price
        real(dp) :: accrued_premium,clean_amount,settlement_cash,fitted_residual
        integer :: status
    end type cds_conversion_result
    public :: convert_isda_cds_quote
contains
    pure function convert_isda_cds_quote(quote_kind,quote,protection_start,accrual,payment,settlement_day, &
                                         notional,coupon,recovery,accrued_years,discount,day_basis, &
                                         last_day_inclusive,include_cutoff_flows) result(out)
        integer, intent(in) :: quote_kind,protection_start,accrual(:),payment(:),settlement_day
        real(dp), intent(in) :: quote,notional,coupon,recovery,accrued_years
        type(ois_discount_curve), intent(in) :: discount
        integer, optional, intent(in) :: day_basis
        logical, optional, intent(in) :: last_day_inclusive,include_cutoff_flows
        type(cds_conversion_result) :: out
        type(cds_cash_settlement) :: cash
        type(isda_cds_result) :: p,trial
        integer :: ref,stop_day,j,basis
        real(dp) :: nan,lo,hi,mid,vlo,vhi,v,trial_coupon,h,z
        logical :: from_spread,include_day,inclusive,solved

        nan=ieee_value(0._dp,ieee_quiet_nan)
        out=cds_conversion_result(nan,nan,nan,nan,nan,nan,nan,nan,qf_invalid)
        if (quote_kind/=cds_from_spread.and.quote_kind/=cds_from_upfront) return
        from_spread=quote_kind==cds_from_spread
        if (.not.all(ieee_is_finite([quote,notional,coupon,recovery,accrued_years]))) return
        if (notional<1.e-20_dp.or.notional>1.e20_dp.or.coupon<0.or.coupon>10) return
        if (recovery<0.or.recovery>=1.or.accrued_years<0.or.accrued_years>100) return
        if (abs(quote)>10.or.(from_spread.and.quote<0)) return
        ref=ois_curve_reference_day(discount)
        if (ref==0.or..not.valid_day(settlement_day).or.settlement_day<ref) return
        if (size(payment)<1.or.size(accrual)/=size(payment)+1) return
        stop_day=max(maxval(accrual),maxval(payment))
        if (stop_day<=ref.or..not.valid_day(stop_day)) return
        if (.not.valid_day(protection_start)) return
        if (accrual(size(accrual))<=max(ref,protection_start).or.maxval(payment)<=ref) return
        basis=360
        inclusive=.false.
        include_day=settlement_day==ref
        if (present(day_basis)) basis=day_basis
        if (present(last_day_inclusive)) inclusive=last_day_inclusive
        if (present(include_cutoff_flows)) include_day=include_cutoff_flows
        if (settlement_day==ref.and..not.include_day) return

        ! A normalized price target avoids any tolerance dependence on notional.
        cash=cds_cash_settlement(settlement_day,settlement_day,merge(0._dp,quote,from_spread),accrued_years)
        trial_coupon=merge(quote,coupon,from_spread)
        lo=0
        hi=max_log_loss
        trial=priced(lo,trial_coupon,cash,ref,stop_day,protection_start,accrual,payment,recovery,discount, &
                     basis,inclusive,include_day)
        out%status=trial%status
        if (out%status/=qf_ok) return
        if (.not.from_spread) call cash_values(out,quote,notional,coupon,accrued_years)
        vlo=trial%npv
        if (trial%net_running_bps>=0) then
            out%status=qf_ill_conditioned
            return
        end if
        mid=lo
        p=trial
        solved=abs(vlo)<=pv_tolerance
        if (.not.solved) then
            trial=priced(hi,trial_coupon,cash,ref,stop_day,protection_start,accrual,payment,recovery,discount, &
                         basis,inclusive,include_day)
            out%status=trial%status
            if (out%status/=qf_ok) return
            vhi=trial%npv
            if (abs(vlo-vhi)<=pv_tolerance) then
                out%status=qf_ill_conditioned
                return
            end if
            if (abs(vhi)<=pv_tolerance) then
                p=trial
                mid=hi
                solved=.true.
            else if ((vlo>0).eqv.(vhi>0)) then
                out%status=qf_outside_bounds
                return
            else
                do j=1,120
                    mid=lo+(hi-lo)/2
                    p=priced(mid,trial_coupon,cash,ref,stop_day,protection_start,accrual,payment,recovery,discount, &
                             basis,inclusive,include_day)
                    out%status=p%status
                    if (out%status/=qf_ok) return
                    v=p%npv
                    solved=abs(v)<=pv_tolerance
                    if (solved.or.mid==lo.or.mid==hi) exit
                    if ((v>0).eqv.(vlo>0)) then
                        lo=mid
                        vlo=v
                    else
                        hi=mid
                    end if
                end do
            end if
        end if
        if (.not.solved) then
            out%status=qf_no_convergence
            return
        end if
        if (.not.ieee_is_finite(p%fair_spread)) then
            out%status=qf_ill_conditioned
            return
        end if
        z=p%npv
        h=mid*365/(stop_day-ref)
        if (from_spread) then
            cash%upfront_fraction=0
            p=priced(mid,coupon,cash,ref,stop_day,protection_start,accrual,payment,recovery,discount, &
                     basis,inclusive,include_day)
            out%status=p%status
            if (out%status/=qf_ok) return
            if (.not.ieee_is_finite(p%fair_upfront)) then
                out%status=qf_ill_conditioned
                return
            end if
            call cash_values(out,p%fair_upfront,notional,coupon,accrued_years)
        end if
        out%flat_hazard=h
        out%conventional_spread=p%fair_spread
        out%fitted_residual=z*notional
    end function convert_isda_cds_quote

    pure function priced(loss,coupon,cash,ref,last,protection_start,accrual,payment,recovery,discount, &
                         day_basis,inclusive,include_day) result(p)
        real(dp), intent(in) :: loss,coupon,recovery
        type(cds_cash_settlement), intent(in) :: cash
        integer, intent(in) :: ref,last,protection_start,accrual(:),payment(:),day_basis
        type(ois_discount_curve), intent(in) :: discount
        logical, intent(in) :: inclusive,include_day
        type(isda_cds_result) :: p
        type(bond_survival_curve) :: credit
        credit=make_bond_survival_curve([ref,last],[1._dp,exp(-loss)])
        p=price_isda_cds(protection_start,accrual,payment,1._dp,coupon,recovery,discount,credit,cds_buyer, &
                         day_basis,inclusive,include_day,cash)
    end function priced

    pure elemental subroutine cash_values(out,upfront,notional,coupon,years)
        type(cds_conversion_result), intent(inout) :: out
        real(dp), intent(in) :: upfront,notional,coupon,years
        out%clean_upfront=upfront
        out%clean_price=100*(1-upfront)
        out%accrued_premium=notional*coupon*years
        out%clean_amount=upfront*notional
        out%settlement_cash=out%clean_amount-out%accrued_premium
    end subroutine cash_values
end module qf_cds_conversion
