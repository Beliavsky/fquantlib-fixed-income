! Targeted adaptation of QuantLib 1.44 FdG2SwaptionEngine, using a
! centered terminal-forward measure and a Craig-Sneyd ADI stencil.
module qf_fd_g2_swaption
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_g2_rates, only: g2_short_rate
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption, only: hw_payer,hw_receiver
    use qf_fd_hw_swaption, only: hw_fd_swaption_result,hw_fd_swaption
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    implicit none
    private
    public :: g2_fd_swaption
contains
    pure elemental real(dp) function phi(x) result(v)
        real(dp), intent(in) :: x
        if (x<1.e-4_dp) then
            v=1-x*(.5_dp-x*(1._dp/6-x/24))
        else
            v=(1-exp(-x))/x
        end if
    end function phi

    pure function g2_fd_swaption(model,side,dates,discounts,accrual,exercise,strike,space_points,time_steps) result(out)
        type(g2_short_rate), intent(in) :: model
        integer, intent(in) :: side,exercise(:)
        real(dp), intent(in) :: dates(:),discounts(:),accrual(:),strike
        integer, intent(in), optional :: space_points,time_steps
        type(hw_fd_swaption_result) :: out
        real(dp), allocatable :: x(:),y(:),v(:,:),hold(:,:),lx(:),rx(:),ly(:),ry(:)
        real(dp) :: a,b,sigma,eta,rho,dx,dy,t,h,tmax,dt,vx,vy,vxy,bx,by,tx,ty,ex,pay,k0
        integer :: n,ne,m,nt,k,j,i,cur,steps,c
        out=hw_fd_swaption_result(ieee_value(0._dp,ieee_quiet_nan),qf_invalid)
        a=model%a
        b=model%b
        sigma=model%sigma
        eta=model%eta
        rho=model%rho
        n=size(dates)
        ne=size(exercise)
        m=121
        nt=200
        if (present(space_points)) m=space_points
        if (present(time_steps)) nt=time_steps
        if (n<2.or.n>256.or.size(discounts)/=n.or.size(accrual)/=n-1) return
        if (ne<1.or.ne>=n.or.m<51.or.m>501.or.mod(m,2)==0.or.nt<8.or.nt>2000) return
        if (any(exercise<1).or.any(exercise>=n).or.any(exercise(2:)<=exercise(:ne-1))) return
        if (side/=hw_payer.and.side/=hw_receiver) return
        if (.not.all(ieee_is_finite([a,b,sigma,eta,rho,dates,discounts,accrual,strike]))) return
        if (min(a,b,sigma,eta)<0.or.max(a,b)>5.or.max(sigma,eta)>1.or.abs(rho)>1.or.abs(strike)>10) return
        if (dates(1)<0.or.dates(n)>100.or.any(dates(2:)-dates(:n-1)<1.e-8_dp)) return
        if (any(discounts<1.e-10_dp).or.any(discounts>1.e10_dp).or.any(accrual<=0).or.any(accrual>100)) return
        if (dates(1)==0._dp.and.discounts(1)/=1._dp) return
        tmax=dates(exercise(ne))
        ! Analytic factor collapse when the short rate itself is one OU factor.
        if (eta<=1.e-12_dp.or.tmax==0) then
            out=hw_fd_swaption(hw_short_rate(a,sigma),side,dates,discounts,accrual,exercise,strike,4*m+1,nt)
            return
        else if (sigma<=1.e-12_dp) then
            out=hw_fd_swaption(hw_short_rate(b,eta),side,dates,discounts,accrual,exercise,strike,4*m+1,nt)
            return
        else if (a==b) then
            k0=sqrt((sigma-eta)**2+2*(1+rho)*sigma*eta)
            if (k0<=1) out=hw_fd_swaption(hw_short_rate(a,k0),side,dates,discounts,accrual,exercise,strike,4*m+1,nt)
            return
        end if
        ! Exact ±1 driving correlation is left to one-factor limits or a
        ! specialized degenerate PDE; this scheme assumes strict ellipticity.
        if (abs(rho)>=1) return
        dx=16*sqrt(tmax*phi(2*a*tmax))/(m-1)
        dy=16*sqrt(tmax*phi(2*b*tmax))/(m-1)
        out%status=qf_outside_bounds
        if ((sigma*dx+eta*dy)*(m-1)*dates(n)/2>300) return
        allocate(x(m),y(m),v(m,m),hold(m,m),lx(m),rx(m),ly(m),ry(m))
        c=(m+1)/2
        x=[(dx*(i-c),i=1,m)]
        y=[(dy*(i-c),i=1,m)]
        call directions(x,dx,a,lx,rx)
        call directions(y,dy,b,ly,ry)
        v=0
        do k=ne,1,-1
            cur=exercise(k)
            t=dates(cur)
            vx=t*phi(2*a*t)
            vy=t*phi(2*b*t)
            vxy=rho*t*phi((a+b)*t)
            h=dates(n)-t
            bx=sigma*h*phi(a*h)
            by=eta*h*phi(b*h)
            hold=-discounts(n)
            do j=cur,n
                h=dates(j)-t
                tx=bx-sigma*h*phi(a*h)
                ty=by-eta*h*phi(b*h)
                pay=discounts(j)*exp(-.5_dp*(vx*tx**2+vy*ty**2+2*vxy*tx*ty))
                if (j>cur) pay=-pay*strike*accrual(j-1)
                do i=1,m
                    ex=exp(tx*x(i))
                    hold(i,:)=hold(i,:)+pay*ex*exp(ty*y)
                end do
            end do
            v=max(v,side*hold)
            h=0
            if (k>1) h=dates(exercise(k-1))
            if (t<=h) cycle
            steps=max(1,ceiling(nt*(t-h)/tmax))
            dt=(t-h)/steps
            call adi(v,lx,rx,ly,ry,rho/(4*dx*dy),dt/2,1._dp)
            call adi(v,lx,rx,ly,ry,rho/(4*dx*dy),dt/2,1._dp)
            do i=2,steps
                call adi(v,lx,rx,ly,ry,rho/(4*dx*dy),dt,.5_dp)
            end do
        end do
        if (.not.ieee_is_finite(v(c,c))) return
        out=hw_fd_swaption_result(max(0._dp,v(c,c)),qf_ok)
    end function g2_fd_swaption

    pure subroutine directions(x,dx,a,l,r)
        real(dp), intent(in) :: x(:),dx,a
        real(dp), intent(out) :: l(:),r(:)
        real(dp) :: nu,d
        integer :: i,m
        m=size(x)
        nu=.5_dp/dx**2
        l(1)=0; r(1)=2*nu; l(m)=2*nu; r(m)=0
        do i=2,m-1
            d=-a*x(i)/dx
            l(i)=nu-.5_dp*d
            r(i)=nu+.5_dp*d
            if (min(l(i),r(i))<0) then
                l(i)=nu+max(0._dp,-d)
                r(i)=nu+max(0._dp,d)
            end if
        end do
    end subroutine directions

    pure subroutine cross(v,q,mixed)
        real(dp), intent(in) :: v(:,:),q
        real(dp), intent(out) :: mixed(:,:)
        integer :: i,j,n
        n=size(v,1)
        mixed=0
        do j=2,n-1
            do i=2,n-1
                mixed(i,j)=q*(v(i+1,j+1)-v(i-1,j+1)-v(i+1,j-1)+v(i-1,j-1))
            end do
        end do
    end subroutine cross

    pure subroutine adi(v,lx,rx,ly,ry,q,dt,theta)
        real(dp), intent(inout) :: v(:,:)
        real(dp), intent(in) :: lx(:),rx(:),ly(:),ry(:),q,dt,theta
        real(dp), dimension(size(v,1),size(v,2)) :: ax,ay,mix,y0,z,w
        real(dp) :: td,line(size(v,1))
        integer :: n,i,j
        n=size(v,1)
        td=theta*dt
        do j=1,n
            do i=1,n
                ax(i,j)=lx(i)*(v(max(1,i-1),j)-v(i,j))+rx(i)*(v(min(n,i+1),j)-v(i,j))
                ay(i,j)=ly(j)*(v(i,max(1,j-1))-v(i,j))+ry(j)*(v(i,min(n,j+1))-v(i,j))
            end do
        end do
        call cross(v,q,mix)
        y0=v+dt*(ax+ay+mix)
        z=y0-td*ax
        do j=1,n
            call solve(z(:,j),lx,rx,td)
        end do
        z=z-td*ay
        do i=1,n
            line=z(i,:)
            call solve(line,ly,ry,td)
            z(i,:)=line
        end do
        if (theta==1._dp) then
            v=z
            return
        end if
        w=z-v
        call cross(w,q,mix)
        z=y0+.5_dp*dt*mix-td*ax
        do j=1,n
            call solve(z(:,j),lx,rx,td)
        end do
        z=z-td*ay
        do i=1,n
            line=z(i,:)
            call solve(line,ly,ry,td)
            z(i,:)=line
        end do
        v=z
    end subroutine adi

    pure subroutine solve(v,l,r,td)
        real(dp), intent(inout) :: v(:)
        real(dp), intent(in) :: l(:),r(:),td
        real(dp) :: p(size(v)),diag
        integer :: i,n
        n=size(v)
        diag=1+td*r(1)
        p(1)=td*r(1)/diag
        v(1)=v(1)/diag
        do i=2,n
            diag=1+td*(l(i)*(1-p(i-1))+r(i))
            p(i)=td*r(i)/diag
            v(i)=(v(i)+td*l(i)*v(i-1))/diag
        end do
        do i=n-1,1,-1
            v(i)=v(i)+p(i)*v(i+1)
        end do
    end subroutine solve
end module qf_fd_g2_swaption
