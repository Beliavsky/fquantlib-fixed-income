! QuantLib 1.44 AssetSwap adaptation for ordinary full-term fixed-rate bullet bonds.
module qf_asset_swap
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds,qf_ill_conditioned
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_schedule,ois_swap_result,ois_curve_reference_day,ois_df, &
                      ois_schedule_dates,ois_swap
    use qf_treasury_bond, only: treasury_bond,treasury_cashflows,treasury_accrual
    implicit none
    private
    integer, parameter, public :: asset_swap_par=1,asset_swap_market=2
    integer, parameter, public :: asw_receive_float=1,asw_pay_float=-1
    integer, parameter :: max_flows=2048
    type, public :: asset_swap_bond_leg
        private
        integer :: start=0
        integer, allocatable :: payment(:)
        real(dp), allocatable :: amount(:)
        real(dp) :: accrued=0
    end type asset_swap_bond_leg
    type, public :: asset_swap_result
        real(dp) :: npv,bond_leg_pv,float_leg_pv,start_cash_pv,notional_exchange_pv
        real(dp) :: float_spread_pv01,fair_spread,fair_clean_price,dirty_price,float_notional
        integer :: status
    end type asset_swap_result
    public :: make_asset_swap_bond,treasury_asset_swap_bond,price_asset_swap,price_overnight_asset_swap,price_term_asset_swap
contains
    pure elemental real(dp) function nan()
        nan=ieee_value(0._dp,ieee_quiet_nan)
    end function nan

    pure elemental function invalid_result() result(out)
        type(asset_swap_result) :: out
        out=asset_swap_result(nan(),nan(),nan(),nan(),nan(),nan(),nan(),nan(),nan(),nan(),qf_invalid)
    end function invalid_result

    pure function make_asset_swap_bond(start,payment,amount,accrued) result(bond)
        integer, intent(in) :: start,payment(:)
        real(dp), intent(in) :: amount(:),accrued
        type(asset_swap_bond_leg) :: bond
        integer :: n
        n=size(payment)
        if (n<1.or.n>max_flows.or.size(amount)/=n) return
        if (.not.valid_day(start).or..not.all(valid_day(payment))) return
        if (payment(1)<=start.or.any(payment(2:)<=payment(:n-1))) return
        if (.not.all(ieee_is_finite(amount)).or..not.ieee_is_finite(accrued)) return
        if (accrued<0.or.accrued>100.or.any(amount<0).or.any(amount>1.e4_dp)) return
        if (amount(n)<100) return ! par redemption is included in final cashflow
        bond=asset_swap_bond_leg(start,payment,amount,accrued)
    end function make_asset_swap_bond

    pure elemental function treasury_asset_swap_bond(treasury,start) result(bond)
        type(treasury_bond), intent(in) :: treasury
        integer, intent(in) :: start
        type(asset_swap_bond_leg) :: bond
        integer, allocatable :: pay(:)
        real(dp), allocatable :: amt(:)
        real(dp) :: accrued
        integer :: status,k
        call treasury_accrual(treasury,start,accrued,status)
        if (status/=qf_ok) return
        call treasury_cashflows(treasury,pay,amt)
        k=1+count(pay<=start)
        bond=make_asset_swap_bond(start,pay(k:),amt(k:),accrued)
    end function treasury_asset_swap_bond

    ! Floating coupons supplied as already projected simple rates; no spread included.
    pure function price_asset_swap(bond,clean,face,float_payment,float_tau,float_rates,discount,spread,kind,side, &
                                   include_reference_flows,npv_day) result(out)
        type(asset_swap_bond_leg), intent(in) :: bond
        real(dp), intent(in) :: clean,face,float_tau(:),float_rates(:),spread
        integer, intent(in) :: float_payment(:),kind,side
        type(ois_discount_curve), intent(in) :: discount
        logical, optional, intent(in) :: include_reference_flows
        integer, optional, intent(in) :: npv_day
        type(asset_swap_result) :: out
        real(dp) :: d,pv,ann
        integer :: j,n
        out=invalid_result()
        if (.not.allocated(bond%payment)) return
        n=size(float_payment)
        if (n<1.or.n>max_flows.or.size(float_tau)/=n.or.size(float_rates)/=n) return
        if (.not.all(valid_day(float_payment)).or.float_payment(1)<=bond%start) return
        if (any(float_payment(2:)<=float_payment(:n-1)).or.float_payment(n)/=maxval(bond%payment)) return
        if (.not.all(ieee_is_finite(float_tau)).or..not.all(ieee_is_finite(float_rates))) return
        if (any(float_tau<=0).or.any(float_tau>100).or.any(abs(float_rates)>100)) return
        out%status=qf_outside_bounds
        pv=0
        ann=0
        do j=1,n
            d=ois_df(discount,float_payment(j))
            if (.not.ieee_is_finite(d)) return
            ann=ann+d*float_tau(j)
            pv=pv+d*float_tau(j)*float_rates(j)
        end do
        out=value_legs(bond,clean,face,pv,ann,discount,spread,kind,side,include_reference_flows,npv_day)
    end function price_asset_swap

    pure function price_term_asset_swap(bond,clean,face,payment,tau,value_start,value_end,index_tau,forecast,discount, &
                                        spread,kind,side,include_reference_flows,npv_day) result(out)
        type(asset_swap_bond_leg), intent(in) :: bond
        real(dp), intent(in) :: clean,face,tau(:),index_tau(:),spread
        integer, intent(in) :: payment(:),value_start(:),value_end(:),kind,side
        type(ois_discount_curve), intent(in) :: forecast,discount
        logical, optional, intent(in) :: include_reference_flows
        integer, optional, intent(in) :: npv_day
        type(asset_swap_result) :: out
        real(dp), allocatable :: rates(:)
        real(dp) :: a,b
        integer :: n,i,ref
        out=invalid_result()
        n=size(payment)
        if (n<1.or.n>max_flows.or.size(value_start)/=n.or.size(value_end)/=n.or.size(index_tau)/=n) return
        ref=ois_curve_reference_day(discount)
        if (ref==0.or.ois_curve_reference_day(forecast)/=ref) return
        if (.not.all(valid_day(value_start)).or..not.all(valid_day(value_end))) return
        if (any(value_start<ref).or.any(value_start>=value_end)) return
        if (.not.all(ieee_is_finite(index_tau))) return
        if (any(index_tau<1.e-8_dp).or.any(index_tau>100)) return
        allocate(rates(n))
        out%status=qf_outside_bounds
        do i=1,n
            a=ois_df(forecast,value_start(i))
            b=ois_df(forecast,value_end(i))
            if (.not.all(ieee_is_finite([a,b]))) return
            rates(i)=((a-b)/b)/index_tau(i)
        end do
        out=price_asset_swap(bond,clean,face,payment,tau,rates,discount,spread,kind,side,include_reference_flows,npv_day)
    end function price_term_asset_swap

    pure elemental function price_overnight_asset_swap(bond,clean,face,schedule,forecast,discount,spread,kind,side, &
                                                      include_reference_flows,npv_day) result(out)
        type(asset_swap_bond_leg), intent(in) :: bond
        type(ois_schedule), intent(in) :: schedule
        type(ois_discount_curve), intent(in) :: forecast,discount
        real(dp), intent(in) :: clean,face,spread
        integer, intent(in) :: kind,side
        logical, optional, intent(in) :: include_reference_flows
        integer, optional, intent(in) :: npv_day
        type(asset_swap_result) :: out
        type(ois_swap_result) :: fl
        integer :: start,finish,last_pay,n
        out=invalid_result()
        if (.not.allocated(bond%payment)) return
        call ois_schedule_dates(schedule,start,finish,last_pay,n)
        if (n<1.or.n>max_flows.or.start/=bond%start.or.last_pay/=maxval(bond%payment)) return
        fl=ois_swap(schedule,forecast,0._dp,discount)
        out%status=fl%status
        if (out%status/=qf_ok) return
        out=value_legs(bond,clean,face,fl%floating_pv,fl%fixed_annuity,discount,spread,kind,side, &
                       include_reference_flows,npv_day)
    end function price_overnight_asset_swap

    pure elemental function value_legs(bond,clean,face,pv_float,ann,discount,spread,kind,side, &
                                       include_reference_flows,npv_day) result(out)
        type(asset_swap_bond_leg), intent(in) :: bond
        real(dp), intent(in) :: clean,face,pv_float,ann,spread
        type(ois_discount_curve), intent(in) :: discount
        integer, intent(in) :: kind,side
        logical, optional, intent(in) :: include_reference_flows
        integer, optional, intent(in) :: npv_day
        type(asset_swap_result) :: out
        real(dp) :: d_start,d_end,d_npv,model,scale,adjusted,disc_bond,base,q,unit_float,sensitivity,dirty
        integer :: ref,day,j
        logical :: par,include_day
        out=invalid_result()
        if (.not.all(ieee_is_finite([clean,face,spread]))) return
        if (clean<1.e-7_dp.or.clean>1.e4_dp.or.face<1.e-12_dp.or.face>1.e20_dp.or.abs(spread)>10) return
        if (kind/=asset_swap_par.and.kind/=asset_swap_market) return
        if (side/=asw_receive_float.and.side/=asw_pay_float) return
        ref=ois_curve_reference_day(discount)
        if (ref==0.or.bond%start<ref) return
        day=ref
        if (present(npv_day)) day=npv_day
        if (.not.valid_day(day).or.day<ref) return
        include_day=.true.
        if (present(include_reference_flows)) include_day=include_reference_flows
        dirty=clean+bond%accrued
        q=dirty/100
        par=kind==asset_swap_par
        out%status=qf_outside_bounds
        d_start=ois_df(discount,bond%start)
        d_end=ois_df(discount,maxval(bond%payment))
        d_npv=ois_df(discount,day)
        if (.not.all(ieee_is_finite([d_start,d_end,d_npv]))) return
        if (bond%start==ref.and..not.include_day) d_start=0
        disc_bond=0
        do j=1,size(bond%payment)
            model=ois_df(discount,bond%payment(j))
            if (.not.ieee_is_finite(model)) return
            disc_bond=disc_bond+model*bond%amount(j)/100
        end do
        if (ann<1.e-30_dp.or.disc_bond<=0) then
            out%status=qf_ill_conditioned
            return
        end if
        base=pv_float+d_end
        adjusted=0
        if (par) then
            scale=1
            adjusted=(q-1)*d_start
            if (d_start>0) out%fair_clean_price=100*(1+(disc_bond-base-spread*ann)/d_start)-bond%accrued
        else
            scale=q
            sensitivity=base+spread*ann
            if (sensitivity>1.e-30_dp) out%fair_clean_price=100*disc_bond/sensitivity-bond%accrued
        end if
        unit_float=scale*(base+spread*ann)+adjusted
        out%bond_leg_pv=-side*face*disc_bond/d_npv
        out%float_leg_pv=side*face*unit_float/d_npv
        out%npv=side*face*(unit_float-disc_bond)/d_npv
        out%start_cash_pv=side*face*adjusted/d_npv
        out%notional_exchange_pv=side*face*scale*d_end/d_npv
        out%float_spread_pv01=side*face*scale*ann*1.e-4_dp/d_npv
        out%fair_spread=(disc_bond-adjusted-scale*base)/(scale*ann)
        out%float_notional=face*scale
        out%dirty_price=dirty
        out%status=qf_ok
    end function value_legs
end module qf_asset_swap
