! Targeted adaptation of QuantLib 1.44 MidPointCdsEngine. See licenses/quantlib-midpoint-cds.txt.
module qf_midpoint_cds
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_curve_reference_day,ois_df
    use qf_risky_bond, only: bond_survival_curve,bond_survival_probability,bond_survival_reference_day
    implicit none
    private
    integer, parameter, public :: cds_buyer=1,cds_seller=-1
    type, public :: cds_cash_settlement
        integer :: upfront_day=0,rebate_day=0
        real(dp) :: upfront_fraction=0,rebate_years=0
    end type cds_cash_settlement

    type, public :: midpoint_cds_result
        real(dp) :: npv,protection_pv,premium_pv,scheduled_premium_pv,default_accrual_pv
        real(dp) :: upfront_pv,rebate_pv,premium_leg_bps,net_running_bps,fair_spread,fair_upfront
        integer :: status
    end type midpoint_cds_result

    public :: price_midpoint_cds
contains
    pure elemental logical function live(day,ref,include_ref)
        integer, intent(in) :: day,ref
        logical, intent(in) :: include_ref
        live=day>ref.or.(include_ref.and.day==ref)
    end function live

    pure function price_midpoint_cds(asof,protection_start,accrual,payment,notional,spread,recovery, &
                                     discount,survival,side,settles_accrual,pays_at_default, &
                                     day_basis,last_day_inclusive,include_reference_flows,cash) result(out)
        integer, intent(in) :: asof,protection_start,accrual(:),payment(:),side
        real(dp), intent(in) :: notional,spread,recovery
        type(ois_discount_curve), intent(in) :: discount
        type(bond_survival_curve), intent(in) :: survival
        logical, intent(in) :: settles_accrual,pays_at_default
        integer, optional, intent(in) :: day_basis
        logical, optional, intent(in) :: last_day_inclusive,include_reference_flows
        type(cds_cash_settlement), optional, intent(in) :: cash
        type(midpoint_cds_result) :: out
        type(cds_cash_settlement) :: terms
        integer :: ref,n,i,left,right,mid,denom,extra
        real(dp) :: nan,sd,p,s0,s1,d,dd,lost,scheduled,accrued,protection,rebate,upfront,updf,yf,net,fs,fu
        logical :: include_ref,inclusive

        nan=ieee_value(0._dp,ieee_quiet_nan)
        out=midpoint_cds_result(nan,nan,nan,nan,nan,nan,nan,nan,nan,nan,nan,qf_invalid)
        ref=ois_curve_reference_day(discount)
        n=size(payment)
        if (ref==0.or.n<1.or.size(accrual)/=n+1) return
        if (.not.all(valid_day([asof,protection_start])).or..not.all(valid_day(accrual))) return
        if (.not.all(valid_day(payment))) return
        if (any(accrual(2:)<=accrual(:n)).or.any(payment<=accrual(:n))) return
        if (any(payment(2:)<=payment(:n-1)).or.protection_start>=accrual(2)) return
        if (side/=cds_buyer.and.side/=cds_seller) return
        if (.not.all(ieee_is_finite([notional,spread,recovery]))) return
        if (notional<1.e-20_dp.or.notional>1.e20_dp.or.spread<0.or.spread>10.or.recovery<0.or.recovery>1) return
        denom=360
        if (present(day_basis)) denom=day_basis
        if (denom/=360.and.denom/=365) return
        inclusive=.false.
        include_ref=.false.
        if (present(last_day_inclusive)) inclusive=last_day_inclusive
        if (present(include_reference_flows)) include_ref=include_reference_flows
        if (present(cash)) terms=cash
        if (.not.all(ieee_is_finite([terms%upfront_fraction,terms%rebate_years]))) return
        if (abs(terms%upfront_fraction)>10.or.terms%rebate_years<0.or.terms%rebate_years>100) return
        if (terms%upfront_day/=0.and..not.valid_day(terms%upfront_day)) return
        if (terms%rebate_day/=0.and..not.valid_day(terms%rebate_day)) return
        if (terms%upfront_day==0.and.terms%upfront_fraction/=0) return
        if (terms%rebate_day==0.and.terms%rebate_years/=0) return
        if (bond_survival_reference_day(survival)/=ref) return

        out%status=qf_outside_bounds
        scheduled=0
        accrued=0
        lost=0
        rebate=0
        upfront=0
        updf=0
        do i=1,n
            if (.not.live(payment(i),ref,include_ref)) cycle
            left=accrual(i)
            right=accrual(i+1)
            if (i==1) left=protection_start
            if (asof>=left.and.asof<=right) left=asof
            mid=left+(right-left)/2
            s0=bond_survival_probability(survival,left)
            s1=bond_survival_probability(survival,right)
            p=bond_survival_probability(survival,payment(i))
            d=ois_df(discount,payment(i))
            if (.not.all(ieee_is_finite([s0,s1,p,d]))) return
            extra=merge(1,0,i==n.and.inclusive)
            yf=real(right-accrual(i)+extra,dp)/denom
            scheduled=scheduled+p*d*yf
            sd=max(0._dp,s0-s1)
            if (pays_at_default) then
                dd=ois_df(discount,mid)
                if (.not.ieee_is_finite(dd)) return
                yf=0
                if (mid>accrual(i)) yf=real(min(mid,right)-accrual(i)+extra,dp)/denom
            else
                dd=d
            end if
            if (settles_accrual) accrued=accrued+sd*dd*yf
            lost=lost+sd*dd
        end do
        if (live(terms%upfront_day,ref,include_ref)) then
            updf=ois_df(discount,terms%upfront_day)
            if (.not.ieee_is_finite(updf)) return
            upfront=updf*terms%upfront_fraction
        end if
        if (live(terms%rebate_day,ref,include_ref)) then
            d=ois_df(discount,terms%rebate_day)
            if (.not.ieee_is_finite(d)) return
            rebate=d*terms%rebate_years
        end if
        net=scheduled+accrued-rebate
        protection=lost*(1-recovery)
        fs=nan
        fu=nan
        if (net>0) fs=protection/net
        if (updf>0) fu=(protection-spread*net)/updf
        sd=side*notional
        out=midpoint_cds_result(sd*(protection-spread*net-upfront),sd*protection,-sd*spread*(scheduled+accrued), &
                               -sd*spread*scheduled,-sd*spread*accrued,-sd*upfront,sd*spread*rebate, &
                               -sd*1.e-4_dp*(scheduled+accrued),-sd*1.e-4_dp*net,fs,fu,qf_ok)
    end function price_midpoint_cds
end module qf_midpoint_cds
