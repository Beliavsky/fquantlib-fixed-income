! Targeted finite-difference adaptation of QuantLib 1.44 FdHullWhiteSwaptionEngine.
! Native discretization in terminal bond units, with the OU state centered under that measure.
module qf_fd_hw_swaption
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption, only: hw_payer,hw_receiver
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    implicit none
    private
    type, public :: hw_fd_swaption_result
        real(dp) :: price
        integer :: status
    end type hw_fd_swaption_result
    public :: hw_fd_swaption
contains
    pure elemental real(dp) function phi(x) result(v)
        real(dp), intent(in) :: x
        if (x<1.e-4_dp) then
            v=1-x*(.5_dp-x*(1._dp/6-x/24))
        else
            v=(1-exp(-x))/x
        end if
    end function phi

    ! dates(1) may be zero or positive. Every selected swap starts on an
    ! exercise date and pays each remaining coupon through the last date.
    ! inputs discounts and cash accrual are per unit notional.
    pure function hw_fd_swaption(model,side,dates,discounts,accrual,exercise,strike,space_steps,time_steps) result(out)
        type(hw_short_rate), intent(in) :: model
        integer, intent(in) :: side,exercise(:)
        real(dp), intent(in) :: dates(:),discounts(:),accrual(:),strike
        integer, intent(in), optional :: space_steps,time_steps
        type(hw_fd_swaption_result) :: out
        real(dp), allocatable :: x(:),v(:),hold(:),l(:),r(:),pp(:),tmp(:),loading(:)
        real(dp) :: a,sigma,tmax,t,h,dx,sd,nu,drift,tenor,variance,dt,bh,s
        integer :: m,nt,n,ne,i,j,k,steps,prv,cur
        out=hw_fd_swaption_result(ieee_value(0._dp,ieee_quiet_nan),qf_invalid)
        a=model%mean_reversion
        sigma=model%volatility
        n=size(dates)
        ne=size(exercise)
        m=401
        nt=400
        if (present(space_steps)) m=space_steps
        if (present(time_steps)) nt=time_steps
        if (n<2.or.n>256.or.size(discounts)/=n.or.size(accrual)/=n-1) return
        if (ne<1.or.ne>=n.or.m<51.or.m>4001.or.mod(m,2)==0.or.nt<8.or.nt>10000) return
        if (any(exercise<1).or.any(exercise>=n).or.any(exercise(2:)<=exercise(:ne-1))) return
        if (side/=hw_payer.and.side/=hw_receiver) return
        if (.not.all(ieee_is_finite([a,sigma,dates,discounts,accrual,strike]))) return
        if (a<0.or.a>5.or.sigma<0.or.sigma>1.or.abs(strike)>10) return
        if (dates(1)<0.or.dates(n)>100.or.any(dates(2:)-dates(:n-1)<1.e-8_dp)) return
        if (any(discounts<1.e-10_dp).or.any(discounts>1.e10_dp).or.any(accrual<=0).or.any(accrual>100)) return
        if (dates(1)==0._dp.and.discounts(1)/=1._dp) return
        tmax=dates(exercise(ne))
        if (sigma<=1.e-12_dp.or.tmax==0._dp) then
            s=0
            do k=1,ne
                cur=exercise(k)
                s=max(s,side*(discounts(cur)-discounts(n)-strike*dot_product(accrual(cur:),discounts(cur+1:))))
            end do
            out=hw_fd_swaption_result(s,qf_ok)
            return
        end if
        h=8*sqrt(tmax*phi(2*a*tmax))
        dx=2*h/(m-1)
        ! Grid uses the centered factor divided by sigma, avoiding overflow
        ! and artificial drift when the model volatility is close to zero.
        sd=sigma*h
        out%status=qf_outside_bounds
        if (sd*dates(n)>300) return
        allocate(x(m),v(m),hold(m),l(m),r(m),pp(m),tmp(m),loading(n))
        x=[(dx*(i-(m+1)/2),i=1,m)]
        nu=.5_dp/dx**2
        do i=2,m-1
            drift=-a*x(i)
            l(i)=nu-.5_dp*drift/dx
            r(i)=nu+.5_dp*drift/dx
            if (min(l(i),r(i))<0) then
                l(i)=nu+max(0._dp,-drift)/dx
                r(i)=nu+max(0._dp,drift)/dx
            end if
        end do
        l(1)=0
        r(1)=2*nu
        l(m)=2*nu
        r(m)=0
        v=0
        do k=ne,1,-1
            cur=exercise(k)
            t=dates(cur)
            variance=t*phi(2*a*t)
            tenor=dates(n)-t
            bh=tenor*phi(a*tenor)
            do j=cur,n
                tenor=dates(j)-t
                loading(j)=sigma*(bh-tenor*phi(a*tenor))
            end do
            hold=discounts(cur)*exp(loading(cur)*x-.5_dp*variance*loading(cur)**2)-discounts(n)
            do j=cur+1,n
                hold=hold-strike*accrual(j-1)*discounts(j)*exp(loading(j)*x-.5_dp*variance*loading(j)**2)
            end do
            v=max(v,side*hold)
            prv=1
            if (k>1) prv=exercise(k-1)
            h=0
            if (k>1) h=dates(prv)
            if (t<=h) cycle
            steps=max(1,ceiling(nt*(t-h)/tmax))
            dt=(t-h)/steps
            ! Rannacher damping immediately after each exercise maximum.
            call fd_step(v,l,r,.5_dp*dt,1._dp,pp,tmp)
            call fd_step(v,l,r,.5_dp*dt,1._dp,pp,tmp)
            do j=2,steps
                call fd_step(v,l,r,dt,.5_dp,pp,tmp)
            end do
        end do
        out=hw_fd_swaption_result(max(0._dp,v((m+1)/2)),qf_ok)
    end function hw_fd_swaption

    pure subroutine fd_step(v,l,r,dt,theta,p,b)
        real(dp), intent(inout) :: v(:)
        real(dp), intent(in) :: l(:),r(:),dt,theta
        real(dp), intent(out) :: p(:),b(:)
        real(dp) :: alpha,omega,diag
        integer :: i,n
        n=size(v)
        alpha=theta*dt
        omega=(1-theta)*dt
        b(1)=v(1)+omega*r(1)*(v(2)-v(1))
        b(n)=v(n)+omega*l(n)*(v(n-1)-v(n))
        do i=2,n-1
            b(i)=v(i)+omega*(l(i)*(v(i-1)-v(i))+r(i)*(v(i+1)-v(i)))
        end do
        diag=1+alpha*r(1)
        p(1)=alpha*r(1)/diag
        b(1)=b(1)/diag
        do i=2,n
            diag=1+alpha*(l(i)*(1-p(i-1))+r(i))
            p(i)=alpha*r(i)/diag
            b(i)=(b(i)+alpha*l(i)*b(i-1))/diag
        end do
        v(n)=b(n)
        do i=n-1,1,-1
            v(i)=b(i)+p(i)*v(i+1)
        end do
    end subroutine fd_step
end module qf_fd_hw_swaption
