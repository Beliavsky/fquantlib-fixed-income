! Targeted adaptation of QuantLib 1.44 DiscountingBondEngine. See licenses/quantlib-sofr-frn.txt.
module qf_sofr_frn
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds,qf_expired
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_observation_schedule,ois_observation_row, &
        ois_observed_coupon_result,ois_df,ois_curve_reference_day,ois_observation_rows,observed_overnight_coupon
    implicit none
    private

    type, public :: sofr_frn_coupon
        integer :: payment
        real(dp) :: gearing,spread
        type(ois_observation_schedule) :: schedule
    end type sofr_frn_coupon

    type, public :: sofr_frn_result
        real(dp) :: npv,settlement_value,dirty,clean,accrued,redemption_pv
        logical :: has_price
        integer :: status,failed_coupon,accrual_coupon
        real(dp), allocatable :: settlement_payment_pv(:)
    end type sofr_frn_result

    type, public :: sofr_frn_zspread_result
        real(dp) :: zspread,clean,dirty,accrued,spread_duration,spread_dv01
        integer :: status,failed_coupon
    end type sofr_frn_zspread_result

    public :: price_sofr_frn, solve_sofr_frn_zspread
contains
    pure function price_sofr_frn(asof,settlement,include_reference,face,redemption,coupons, &
                                fixing_dates,fixings,discount,projection) result(out)
        integer, intent(in) :: asof,settlement,fixing_dates(:)
        logical, intent(in) :: include_reference
        real(dp), intent(in) :: face,redemption,fixings(:)
        type(sofr_frn_coupon), intent(in) :: coupons(:)
        type(ois_discount_curve), intent(in) :: discount
        type(ois_discount_curve), optional, intent(in) :: projection
        type(sofr_frn_result) :: out
        out=value_sofr_frn(asof,settlement,include_reference,face,redemption,coupons, &
                           fixing_dates,fixings,discount,projection,.false.)
    end function price_sofr_frn

    ! Bullet note: redemption is per 100 face, payable on the final coupon date.
    ! NPV is at the discount curve reference; clean/dirty refer to the requested settlement.
    pure function value_sofr_frn(asof,settlement,include_reference,face,redemption,coupons, &
                                fixing_dates,fixings,discount,projection,settlement_only) result(out)
        integer, intent(in) :: asof,settlement,fixing_dates(:)
        logical, intent(in) :: include_reference,settlement_only
        real(dp), intent(in) :: face,redemption,fixings(:)
        type(sofr_frn_coupon), intent(in) :: coupons(:)
        type(ois_discount_curve), intent(in) :: discount
        type(ois_discount_curve), optional, intent(in) :: projection
        type(sofr_frn_result) :: out
        type(ois_observation_row), allocatable :: rows(:)
        type(ois_observed_coupon_result) :: c
        integer :: i,n,ref,pay,last_pay,last_end,first,final,ir
        integer :: starts(size(coupons)),ends(size(coupons))
        real(dp), allocatable :: payment_pvs(:)
        real(dp) :: nan,npv,sv,pv_red,df,dset,accrued,amt
        logical :: value_ref,value_set
        nan=ieee_value(0._dp,ieee_quiet_nan)
        out=sofr_frn_result(nan,nan,nan,nan,nan,nan,.false.,qf_invalid,0,0)
        n=size(coupons)
        if (n<1.or..not.valid_day(asof).or..not.valid_day(settlement).or.settlement<asof) return
        if (.not.all(ieee_is_finite([face,redemption]))) return
        if (face<1.e-20_dp.or.face>1.e20_dp.or.redemption<=0.or.redemption>10000) return
        ref=ois_curve_reference_day(discount)
        if (ref==0.or.settlement<ref) return
        last_pay=0
        last_end=0
        do i=1,n
            out%failed_coupon=i
            rows=ois_observation_rows(coupons(i)%schedule)
            if (size(rows)==0) return
            starts(i)=rows(1)%interest_start
            ends(i)=rows(size(rows))%interest_end
            pay=coupons(i)%payment
            if (.not.valid_day(pay).or.pay<ends(i).or.pay<=last_pay) return
            if (i>1.and.starts(i)/=last_end) return
            if (.not.all(ieee_is_finite([coupons(i)%gearing,coupons(i)%spread]))) return
            if (abs(coupons(i)%gearing)>100.or.abs(coupons(i)%spread)>100) return
            last_pay=pay
            last_end=ends(i)
        end do
        allocate(payment_pvs(n),source=0._dp)
        npv=0
        sv=0
        accrued=0
        pv_red=0
        ir=0
        out%failed_coupon=0
        if (settlement<last_pay) then
            dset=ois_df(discount,settlement)
            if (.not.ieee_is_finite(dset)) then
                out%status=qf_outside_bounds
                return
            end if
        else
            dset=1
        end if
        do i=1,n
            pay=coupons(i)%payment
            value_ref=.not.settlement_only.and.(pay>ref.or.(pay==ref.and.include_reference))
            value_set=pay>settlement
            if (.not.(value_ref.or.value_set)) cycle
            out%failed_coupon=i
            df=ois_df(discount,pay)
            if (.not.ieee_is_finite(df)) then
                out%status=qf_outside_bounds
                return
            end if
            c=observed_overnight_coupon(asof,coupons(i)%schedule,fixing_dates,fixings,projection)
            if (c%status/=qf_ok) then
                out%status=c%status
                return
            end if
            amt=cash(i,c)
            if (i==n) then
                amt=amt+face*redemption/100._dp
                if (value_ref) pv_red=face*redemption*df/100._dp
            end if
            if (value_ref) npv=npv+amt*df
            if (.not.value_set) cycle
            payment_pvs(i)=amt*df/dset
            sv=sv+payment_pvs(i)
            if (ir/=0) cycle
            ! Quote accrued interest uses the next unpaid coupon, not every overlapping lagged coupon.
            ir=i
            first=starts(i)
            final=ends(i)
            if (settlement<=first) cycle
            if (settlement<final) then
                c=observed_overnight_coupon(asof,coupons(i)%schedule,fixing_dates,fixings,projection,settlement)
                if (c%status/=qf_ok) then
                    out%status=c%status
                    return
                end if
            end if
            accrued=cash(i,c)*100._dp/face
        end do
        out=sofr_frn_result(npv,sv,100*sv/face,100*sv/face-accrued,accrued,pv_red,ir/=0,qf_ok,0,ir)
        call move_alloc(payment_pvs,out%settlement_payment_pv)
    contains
        pure function cash(i,c) result(value)
            integer, intent(in) :: i
            type(ois_observed_coupon_result), intent(in) :: c
            real(dp) :: value
            value=face*(coupons(i)%gearing*c%cash_per_notional+coupons(i)%spread*real(c%interest_days,dp)/360._dp)
        end function cash
    end function value_sofr_frn
    ! Continuous ACT/365F z-spread. Freeze all inputs to cash-flow generation once.
    pure function solve_sofr_frn_zspread(asof,settlement,face,redemption,coupons,fixing_dates,fixings, &
                                       discount,clean_quote,projection,bracket) result(out)
        integer, intent(in) :: asof,settlement,fixing_dates(:)
        real(dp), intent(in) :: face,redemption,fixings(:),clean_quote
        type(sofr_frn_coupon), intent(in) :: coupons(:)
        type(ois_discount_curve), intent(in) :: discount
        type(ois_discount_curve), optional, intent(in) :: projection
        real(dp), optional, intent(in) :: bracket(2)
        type(sofr_frn_zspread_result) :: out
        type(sofr_frn_result) :: base
        real(dp), allocatable :: weight_log(:),time(:),terms(:)
        real(dp) :: nan,lo,hi,mid,target,log_target,ll,lh,log_dirty,largest,total,dirty,duration
        integer :: i,j,n
        nan=ieee_value(0._dp,ieee_quiet_nan)
        out=sofr_frn_zspread_result(nan,nan,nan,nan,nan,nan,qf_invalid,0)
        if (.not.ieee_is_finite(clean_quote)) return
        if (abs(clean_quote)>1.e10_dp) return
        lo=-.50_dp
        hi=.50_dp
        if (present(bracket)) then
            if (.not.all(ieee_is_finite(bracket))) return
            if (bracket(1)>=bracket(2).or.any(abs(bracket)>5)) return
            lo=bracket(1)
            hi=bracket(2)
        end if
        base=value_sofr_frn(asof,settlement,.false.,face,redemption,coupons, &
                            fixing_dates,fixings,discount,projection,.true.)
        if (base%status/=qf_ok) then
            out%status=base%status
            out%failed_coupon=base%failed_coupon
            return
        end if
        if (.not.base%has_price) then
            out%status=qf_expired
            return
        end if
        target=clean_quote+base%accrued
        if (target<=0.or.any(base%settlement_payment_pv<0).or.all(base%settlement_payment_pv==0)) return
        n=count(base%settlement_payment_pv>0)
        allocate(weight_log(n),time(n))
        j=0
        do i=1,size(coupons)
            if (base%settlement_payment_pv(i)<=0) cycle
            j=j+1
            weight_log(j)=log(100*base%settlement_payment_pv(i)/face)
            time(j)=real(coupons(i)%payment-settlement,dp)/365._dp
        end do
        log_target=log(target)
        ll=log_value(lo)
        lh=log_value(hi)
        if (log_target>ll+2.e-14_dp.or.log_target<lh-2.e-14_dp) then
            out%status=qf_outside_bounds
            return
        end if
        do i=1,64
            mid=lo+(hi-lo)/2
            if (mid==lo.or.mid==hi) exit
            if (log_value(mid)>log_target) then
                lo=mid
            else
                hi=mid
            end if
        end do
        mid=lo+(hi-lo)/2
        terms=weight_log-mid*time
        largest=maxval(terms)
        terms=exp(terms-largest)
        total=sum(terms)
        log_dirty=largest+log(total)
        dirty=exp(log_dirty)
        duration=dot_product(time,terms)/total
        out=sofr_frn_zspread_result(mid,dirty-base%accrued,dirty,base%accrued,duration, &
                                    (dirty/100)*face*duration*1.e-4_dp,qf_ok,0)
    contains
        pure function log_value(spread) result(value)
            real(dp), intent(in) :: spread
            real(dp) :: value,a(size(time)),high
            a=weight_log-spread*time
            high=maxval(a)
            value=high+log(sum(exp(a-high)))
        end function log_value
    end function solve_sofr_frn_zspread
end module qf_sofr_frn
