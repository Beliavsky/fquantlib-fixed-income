! Targeted adaptation of QuantLib 1.44 DiscountingSwapEngine; see licenses/quantlib-seasoned-ois.txt.
module qf_seasoned_ois
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_df,ois_curve_reference_day,ois_observation_schedule, &
        ois_observation_row,ois_observation_rows,ois_observed_coupon_result,observed_overnight_coupon
    implicit none
    private
    type, public :: ois_fixed_payment
        integer :: payment
        real(dp) :: notional,accrual
    end type ois_fixed_payment

    type, public :: ois_floating_payment
        integer :: payment
        real(dp) :: notional,gearing,spread
        type(ois_observation_schedule) :: schedule
    end type ois_floating_payment

    type, public :: ois_payment_value
        logical :: included
        real(dp) :: rate,amount,discount,pv
        integer :: known_rows,projected_rows
    end type ois_payment_value

    type, public :: seasoned_ois_result
        real(dp) :: floating_pv,fixed_pv,npv,fixed_annuity,par_rate,fixed_rate_bp_pv
        logical :: has_par_rate
        integer :: status,failed_payment
        type(ois_payment_value), allocatable :: fixed(:),floating(:)
    end type seasoned_ois_result

    public :: price_seasoned_ois
contains
    ! The three dates are independent. Use settlement only to determine cash-flow inclusion.
    ! Gross leg PVs are unsigned by direction, signed NPV is payer = floating minus fixed.
    pure function price_seasoned_ois(asof,settlement,npv_day,include_settlement,pay_fixed,fixed_rate, &
        fixed,floating,fixing_dates,fixings,discount,projection) result(out)
        integer, intent(in) :: asof,settlement,npv_day,fixing_dates(:)
        logical, intent(in) :: include_settlement,pay_fixed
        real(dp), intent(in) :: fixed_rate,fixings(:)
        type(ois_fixed_payment), intent(in) :: fixed(:)
        type(ois_floating_payment), intent(in) :: floating(:)
        type(ois_discount_curve), intent(in) :: discount
        type(ois_discount_curve), intent(in), optional :: projection
        type(seasoned_ois_result) :: out
        type(ois_observation_row), allocatable :: rows(:)
        type(ois_observed_coupon_result) :: c
        type(ois_payment_value) :: row
        integer :: i,j,k,ref,dir,m
        real(dp) :: p0,df,var_pv,fx_pv,annuity,nan,a,rate

        nan=ieee_value(0._dp,ieee_quiet_nan)
        out%floating_pv=nan
        out%fixed_pv=nan
        out%npv=nan
        out%fixed_annuity=nan
        out%par_rate=nan
        out%fixed_rate_bp_pv=nan
        out%has_par_rate=.false.
        out%status=qf_invalid
        out%failed_payment=0
        if (.not.all(valid_day([asof,settlement,npv_day]))) return
        if (.not.ieee_is_finite(fixed_rate)) return
        if (abs(fixed_rate)>100.or.size(fixed)<1.or.size(floating)<1) return
        ref=ois_curve_reference_day(discount)
        if (ref==0.or.min(npv_day,settlement)<ref) return
        p0=ois_df(discount,npv_day)
        if (.not.ieee_is_finite(p0)) then
            out%status=qf_outside_bounds
            return
        end if
        if (.not.all(valid_day(fixed%payment)).or..not.all(valid_day(floating%payment))) return

        allocate(out%fixed(size(fixed)),out%floating(size(floating)))
        row=ois_payment_value(.false.,0._dp,0._dp,0._dp,0._dp,0,0)
        out%fixed=row
        out%floating=row
        annuity=0
        fx_pv=0
        var_pv=0
        do i=1,size(fixed)
            if (.not.selected(fixed(i)%payment)) cycle
            out%failed_payment=-i
            if (.not.all(ieee_is_finite([fixed(i)%notional,fixed(i)%accrual]))) return
            if (fixed(i)%notional<1.e-20_dp.or.fixed(i)%notional>1.e20_dp) return
            if (fixed(i)%accrual<1.e-12_dp.or.fixed(i)%accrual>100) return
            df=ois_df(discount,fixed(i)%payment)
            if (.not.ieee_is_finite(df)) then
                out%status=qf_outside_bounds
                return
            end if
            df=df/p0
            a=fixed(i)%notional*fixed(i)%accrual
            annuity=annuity+a*df
            a=a*fixed_rate
            fx_pv=fx_pv+a*df
            out%fixed(i)=ois_payment_value(.true.,fixed_rate,a,df,a*df,0,0)
        end do
        do i=1,size(floating)
            if (.not.selected(floating(i)%payment)) cycle
            out%failed_payment=i
            if (.not.all(ieee_is_finite([floating(i)%notional,floating(i)%gearing,floating(i)%spread]))) return
            if (floating(i)%notional<1.e-20_dp.or.floating(i)%notional>1.e20_dp) return
            if (abs(floating(i)%gearing)>100.or.abs(floating(i)%spread)>100) return
            rows=ois_observation_rows(floating(i)%schedule)
            m=size(rows)
            if (m<1) return
            if (floating(i)%payment<rows(m)%interest_end) return
            c=observed_overnight_coupon(asof,floating(i)%schedule,fixing_dates,fixings,projection)
            if (c%status/=qf_ok) then
                out%status=c%status
                return
            end if
            df=ois_df(discount,floating(i)%payment)
            if (.not.ieee_is_finite(df)) then
                out%status=qf_outside_bounds
                return
            end if
            df=df/p0
            rate=floating(i)%gearing*c%rate+floating(i)%spread
            a=floating(i)%notional*(floating(i)%gearing*c%cash_per_notional+ &
                floating(i)%spread*(real(c%interest_days,dp)/360._dp))
            var_pv=var_pv+a*df
            j=0
            do k=1,m
                if (has_fixing(fixing_dates,rows(k)%fixing)) j=j+1
            end do
            out%floating(i)=ois_payment_value(.true.,rate,a,df,a*df,j,m-j)
        end do
        dir=merge(1,-1,pay_fixed)
        out%floating_pv=var_pv
        out%fixed_pv=fx_pv
        out%npv=dir*(var_pv-fx_pv)
        out%fixed_annuity=annuity
        out%fixed_rate_bp_pv=-dir*annuity*1.e-4_dp
        out%has_par_rate=annuity>0
        if (out%has_par_rate) out%par_rate=var_pv/annuity
        out%failed_payment=0
        out%status=qf_ok
    contains
        pure logical function selected(payment)
            integer,intent(in) :: payment
            selected=payment>settlement.or.(include_settlement.and.payment==settlement)
        end function selected
    end function price_seasoned_ois

    pure logical function has_fixing(dates,day) result(found)
        integer, intent(in) :: dates(:),day
        integer :: lo,hi,mid
        lo=1
        hi=size(dates)
        found=.false.
        do while (lo<=hi)
            mid=lo+(hi-lo)/2
            if (dates(mid)==day) then
                found=.true.
                return
            else if (dates(mid)<day) then
                lo=mid+1
            else
                hi=mid-1
            end if
        end do
    end function has_fixing
end module qf_seasoned_ois
