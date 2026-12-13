! Targeted adaptation of QuantLib 1.44 BondForward and Forward.
! See licenses/quantlib-bond-forward.txt for attribution.
module qf_bond_forward
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp, qf_ok, qf_invalid, qf_outside_bounds
    use qf_ois, only: ois_discount_curve, ois_curve_reference_day, ois_df
    use qf_treasury_bond, only: treasury_bond, treasury_cashflows, treasury_accrual
    implicit none
    private
    type, public :: bond_forward_result
        real(dp) :: dirty, clean, delivery_accrued, coupon_pv, npv_per_100, npv
        integer :: status
    end type bond_forward_result
    public :: price_bond_forward
contains
    ! Both spot and strike are dirty prices per 100 face; signed_face > 0 is long.
    ! Funding and income discount factors must share a valuation date.
    ! Coupons after spot settlement and through delivery belong to the seller.
    pure elemental function price_bond_forward(bond,settlement,delivery,spot_dirty,strike_dirty, &
                                                signed_face,funding,income) result(out)
        type(treasury_bond), intent(in) :: bond
        integer, intent(in) :: settlement,delivery
        real(dp), intent(in) :: spot_dirty,strike_dirty,signed_face
        type(ois_discount_curve), intent(in) :: funding
        type(ois_discount_curve), intent(in), optional :: income
        type(bond_forward_result) :: out
        integer, allocatable :: dates(:)
        real(dp), allocatable :: flows(:)
        integer :: asof, i, status
        real(dp) :: na, ds, dt, df, coupons, accrued, spot_accrued, net_spot, dirty, pv

        na=ieee_value(0.0_dp,ieee_quiet_nan)
        out=bond_forward_result(na,na,na,na,na,na,qf_invalid)
        if (.not.all(ieee_is_finite([spot_dirty,strike_dirty,signed_face]))) return
        if (spot_dirty<=0.0_dp.or.strike_dirty<0.0_dp) return
        if (max(abs(spot_dirty),abs(strike_dirty),abs(signed_face))>1.0e100_dp) return
        asof=ois_curve_reference_day(funding)
        if (asof==0.or.settlement<asof.or.delivery<=settlement) return
        if (present(income)) then
            if (ois_curve_reference_day(income)/=asof) return
        end if
        call treasury_accrual(bond,settlement,spot_accrued,status)
        if (status/=qf_ok) then
            out%status=status
            return
        end if
        call treasury_accrual(bond,delivery,accrued,status)
        if (status/=qf_ok) then
            out%status=status
            return
        end if
        out%status=qf_outside_bounds
        ds=ois_df(funding,settlement)
        dt=ois_df(funding,delivery)
        if (.not.all(ieee_is_finite([ds,dt]))) return
        call treasury_cashflows(bond,dates,flows)
        coupons=0.0_dp
        do i=1,size(dates)
            if (dates(i)<=settlement) cycle
            if (dates(i)>delivery) exit
            if (flows(i)==0.0_dp) cycle
            if (present(income)) then
                df=ois_df(income,dates(i))
            else
                df=ois_df(funding,dates(i))
            end if
            if (.not.ieee_is_finite(df)) return
            coupons=coupons+flows(i)*df
        end do
        net_spot=spot_dirty*ds-coupons
        if (net_spot<=0.0_dp) return
        dirty=net_spot/dt
        pv=net_spot-strike_dirty*dt
        out=bond_forward_result(dirty,dirty-accrued,accrued,coupons,pv,pv*(signed_face/100),qf_ok)
    end function price_bond_forward
end module qf_bond_forward
