! Adapted from QuantLib 1.44 JamshidianSwaptionEngine.
! Copyright notices and license: licenses/quantlib-jamshidian.txt.
module qf_hw_swaption
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_quiet_nan,ieee_value
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds,qf_no_convergence
    use qf_hw_bond, only: hw_short_rate,hw_bond_option,hw_bond_option_result
    use qf_brent, only: brent
    implicit none
    private
    integer, parameter, public :: hw_payer=1,hw_receiver=-1
    type, public :: hw_swaption_result
        real(dp) :: price,payer_swap_pv,root_residual
        integer :: status
    end type hw_swaption_result
    public :: hw_jamshidian_swaption
contains
    pure function objective(y,ctx) result(f)
        real(dp), intent(in) :: y,ctx(:)
        real(dp) :: f,g(size(ctx)/2),mx
        integer :: n
        n=size(g)
        g=ctx(:n)+ctx(n+1:)*y
        mx=maxval(g)
        f=mx+log(sum(exp(g-mx)))
    end function objective

    ! Coupon amounts are cash (not rates); add principal only inside this routine.
    pure function hw_jamshidian_swaption(model,side,exercise,start,pay_times,df_start,df_pay,nominal,coupons) result(out)
        type(hw_short_rate), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: exercise,start,pay_times(:),df_start,df_pay(:),nominal,coupons(:)
        type(hw_swaption_result) :: out
        type(hw_bond_option_result) :: option
        real(dp), allocatable :: width(:),ratio(:),amount(:),ctx(:)
        integer :: n,i,cp
        real(dp) :: nan,forward,strike,scale,l,r,left,right,y,price,root_error
        logical :: ok

        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=hw_swaption_result(nan,nan,nan,qf_invalid)
        n=size(pay_times)
        if (n<1 .or. n>512 .or. n/=size(df_pay) .or. n/=size(coupons)) return
        if (side/=hw_payer .and. side/=hw_receiver) return
        if (.not. all(ieee_is_finite([exercise,start,pay_times,df_start,df_pay,nominal,coupons]))) return
        if (exercise<0 .or. start<exercise .or. pay_times(1)<=start) return
        if (any(pay_times(2:)<=pay_times(:n-1)) .or. pay_times(n)>1.e4_dp) return
        if (start==0.0_dp .and. df_start/=1.0_dp) return
        if (df_start<1.e-20_dp .or. df_start>1.e20_dp .or. minval(df_pay)<1.e-20_dp .or. maxval(df_pay)>1.e20_dp) return
        if (nominal<1.e-12_dp .or. nominal>1.e12_dp .or. minval(coupons)<0 .or. maxval(coupons)>1.e12_dp) return
        allocate(width(n),ratio(n),amount(n),ctx(2*n))
        amount=coupons
        amount(n)=amount(n)+nominal
        do i=1,n
            option=hw_bond_option(model,qf_call,0.0_dp,exercise,start,pay_times(i),df_start,df_pay(i))
            if (option%status/=qf_ok) return
            width(i)=option%total_stddev
        end do
        forward=nominal*df_start-dot_product(amount,df_pay)
        scale=maxval(width)
        if (scale==0.0_dp) then
            out=hw_swaption_result(max(0.0_dp,side*forward),forward,0.0_dp,qf_ok)
            return
        end if
        out%status=qf_outside_bounds
        if (scale>16.0_dp) return

        ! In the start-date forward measure all bond ratios are comonotone.
        ! Solve in scaled normal state y, avoiding a huge root as volatility tends to zero.
        ratio=log(df_pay)-log(df_start)-0.5_dp*width**2
        ctx(n+1:)=width/scale
        do i=1,n
            ctx(i)=-1.e100_dp
            if (amount(i)>0) ctx(i)=log(amount(i)/nominal)+ratio(i)
        end do
        l=-32
        r=32
        do i=1,8
            left=objective(l,ctx)
            right=objective(r,ctx)
            if (left<=0 .and. right>=0) exit
            l=2*l
            r=2*r
        end do
        if (left>0 .or. right<0) return
        call brent(objective,ctx,l,r,left,right,y,ok)
        out%status=qf_no_convergence
        if (.not. ok) return
        root_error=objective(y,ctx)
        if (abs(root_error)>1.e-11_dp) return
        cp=merge(qf_put,qf_call,side==hw_payer)
        price=0
        do i=1,n
            if (amount(i)==0) cycle
            if (ratio(i)+ctx(n+i)*y>log(1.e40_dp)) then
                out%status=qf_outside_bounds
                return
            end if
            strike=exp(ratio(i)+ctx(n+i)*y)
            option=hw_bond_option(model,cp,strike,exercise,start,pay_times(i),df_start,df_pay(i))
            if (option%status/=qf_ok) then
                out%status=option%status
                return
            end if
            price=price+amount(i)*option%price
        end do
        out=hw_swaption_result(price,forward,root_error,qf_ok)
    end function hw_jamshidian_swaption
end module qf_hw_swaption
