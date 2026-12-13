! Targeted adaptation of QuantLib 1.44 RiskyBondEngine; see licenses/quantlib-risky-bond.txt.
module qf_risky_bond
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,make_ois_curve,ois_curve_reference_day,ois_df,ois_curve_nodes
    implicit none
    private
    type, public :: bond_survival_curve
        private
        type(ois_discount_curve) :: curve
    end type bond_survival_curve

    type, public :: risky_bond_result
        real(dp) :: npv, coupon_pv, principal_pv, recovery_pv
        real(dp) :: settlement_value, settlement_recovery, dirty, clean, accrued
        logical :: has_price
        integer :: status
    end type risky_bond_result

    public :: make_bond_survival_curve, bond_survival_probability, bond_survival_reference_day, price_risky_bond
    public :: bond_survival_nodes
contains
    pure subroutine bond_survival_nodes(survival,dates,probabilities)
        type(bond_survival_curve), intent(in) :: survival
        integer, allocatable, intent(out) :: dates(:)
        real(dp), allocatable, intent(out) :: probabilities(:)
        call ois_curve_nodes(survival%curve,dates,probabilities)
    end subroutine bond_survival_nodes

    pure function make_bond_survival_curve(dates,survival) result(out)
        integer, intent(in) :: dates(:)
        real(dp), intent(in) :: survival(:)
        type(bond_survival_curve) :: out
        integer :: n
        n=size(dates)
        if (n<1.or.n/=size(survival)) return
        if (.not.all(ieee_is_finite(survival))) return
        if (any(survival<=0).or.any(survival>1)) return
        if (any(survival(2:)>survival(:n-1))) return
        out%curve=make_ois_curve(dates,survival)
    end function make_bond_survival_curve

    pure elemental integer function bond_survival_reference_day(survival) result(day)
        type(bond_survival_curve), intent(in) :: survival
        day=ois_curve_reference_day(survival%curve)
    end function bond_survival_reference_day

    pure elemental function bond_survival_probability(survival,day) result(p)
        type(bond_survival_curve), intent(in) :: survival
        integer, intent(in) :: day
        real(dp) :: p
        p=ois_df(survival%curve,day)
    end function bond_survival_probability

    ! A constant-face bullet with explicit coupon cash flows, including zero coupon amounts if desired.
    ! Accrued cash, if supplied, follows the caller's contractual day-count convention.
    pure function price_risky_bond(start_day,settle,payment,coupons,face,redemption,recovery, &
                                   discount,survival,accrued_cash) result(out)
        integer, intent(in) :: start_day,settle,payment(:)
        real(dp), intent(in) :: coupons(:),face,redemption,recovery
        type(ois_discount_curve), intent(in) :: discount
        type(bond_survival_curve), intent(in) :: survival
        real(dp), optional, intent(in) :: accrued_cash
        type(risky_bond_result) :: out
        real(dp) :: nan,before,after,d,dmid,ds,coupon,pc,pp,pr,rv,sc,sr,ar,dirty
        integer :: n,ref,left,right,mid,i
        nan=ieee_value(0._dp,ieee_quiet_nan)
        out=risky_bond_result(nan,nan,nan,nan,nan,nan,nan,nan,nan,.false.,qf_invalid)
        n=size(payment)
        ref=ois_curve_reference_day(discount)
        if (ref==0.or.ois_curve_reference_day(survival%curve)/=ref) return
        if (n<1.or.size(coupons)/=n) return
        if (.not.all(valid_day([start_day,settle])).or..not.all(valid_day(payment))) return
        if (settle<ref.or.payment(1)<=start_day.or.any(payment(2:)<=payment(:n-1))) return
        if (.not.all(ieee_is_finite([face,redemption,recovery])).or..not.all(ieee_is_finite(coupons))) return
        if (face<1.e-20_dp.or.face>1.e20_dp.or.redemption<=0.or.redemption>10000) return
        if (recovery<0.or.recovery>1.or.any(abs(coupons)>1.e25_dp)) return
        ar=0
        if (present(accrued_cash)) then
            if (.not.ieee_is_finite(accrued_cash)) return
            if (abs(accrued_cash)>1.e25_dp) return
            if (settle<payment(n)) ar=100*accrued_cash/face
        end if
        out%status=qf_outside_bounds
        ds=1
        if (settle<payment(n)) then
            ds=ois_df(discount,settle)
            if (.not.ieee_is_finite(ds)) return
        end if
        pc=0
        pp=0
        pr=0
        sc=0
        sr=0
        left=max(ref,start_day)
        if (payment(n)>ref) then
            before=bond_survival_probability(survival,left)
            if (.not.ieee_is_finite(before)) return
        else
            before=1
        end if
        do i=1,n
            right=payment(i)
            if (right<=ref) cycle
            after=bond_survival_probability(survival,right)
            d=ois_df(discount,right)
            mid=left+(right-left)/2
            dmid=ois_df(discount,mid)
            if (.not.all(ieee_is_finite([after,d,dmid]))) return
            coupon=coupons(i)*after*d
            pc=pc+coupon
            rv=face*recovery*max(0._dp,before-after)*dmid
            pr=pr+rv
            if (i==n) pp=face*(redemption/100)*after*d
            if (right>settle) then
                sc=sc+coupon
                if (i==n) sc=sc+pp
                sr=sr+rv
            end if
            left=right
            before=after
        end do
        dirty=(sc+sr)/ds*100/face
        out=risky_bond_result(pc+pp+pr,pc,pp,pr,(sc+sr)/ds,sr/ds,dirty,dirty-ar,ar,settle<payment(n),qf_ok)
    end function price_risky_bond
end module qf_risky_bond
