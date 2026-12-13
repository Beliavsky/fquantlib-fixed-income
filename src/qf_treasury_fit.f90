! Nelson-Siegel and Svensson clean-price curve fit, adapted from the QuantLib 1.44 workflow.
module qf_treasury_fit
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_no_convergence
    use qf_dates, only: valid_day
    use qf_treasury_bond, only: treasury_bond,treasury_cashflows,treasury_accrual
    use qf_fit_linalg, only: jacobian_rank
    implicit none
    private
    integer, parameter, public :: fit_nelson_siegel=1,fit_svensson=2,fit_exponential_splines=3
    integer, parameter :: max_spline=9
    integer, parameter :: max_bonds=2048,max_flows=2048
    real(dp), parameter :: max_years=200._dp,tau_min=.03_dp,tau_max=100._dp,beta_max=8._dp
    type, public :: fitted_treasury_curve
        integer :: family=0,reference_day=0
        real(dp) :: beta(4)=0,tau(2)=1
        integer :: spline_count=0
        real(dp) :: kappa=0,spline_horizon=0,coefficient(max_spline)=0
    end type fitted_treasury_curve
    type, public :: treasury_fit_quote
        private
        integer :: settle=0
        integer, allocatable :: dates(:)
        real(dp), allocatable :: flows(:)
        real(dp) :: accrued=0,clean=0,weight=1
    end type treasury_fit_quote
    type, public :: treasury_fit_result
        type(fitted_treasury_curve) :: curve
        integer :: status=qf_invalid,rank=0,near_optimal_starts=0
        logical :: weak_identification=.true.,at_bound=.false.
        real(dp) :: singular_values(6)=0,weighted_rmse=0,max_abs_price_error=0
        real(dp), allocatable :: price_residual(:)
    end type treasury_fit_result
    type, public :: treasury_spline_result
        type(fitted_treasury_curve) :: curve
        integer :: status=qf_invalid,rank=0
        logical :: weak_identification=.true.,at_bound=.false.
        real(dp) :: weighted_rmse=0,max_abs_price_error=0
        real(dp), allocatable :: price_residual(:)
    end type treasury_spline_result
    public :: fit_treasury_exponential_splines
    public :: make_treasury_fit_quote,treasury_fit_bond_quote,fit_treasury_curve,treasury_fit_identification
    public :: fitted_zero,fitted_forward,fitted_discount,fitted_discount_day,fitted_par,fitted_clean_price
contains
    pure elemental real(dp) function nan()
        nan=ieee_value(0._dp,ieee_quiet_nan)
    end function nan

    pure elemental subroutine loadings(x,a,b,e)
        real(dp), intent(in) :: x
        real(dp), intent(out) :: a,b,e
        e=exp(-x)
        if (x<1.e-3_dp) then
            b=x*(.5_dp+x*(-1._dp/3+x*(.125_dp+x*(-1._dp/30+x/144))))
            a=e+b
        else
            a=(1-e)/x
            b=a-e
        end if
    end subroutine loadings

    pure elemental integer function nbeta(family) result(n)
        integer, intent(in) :: family
        n=0
        if (family==fit_nelson_siegel) n=3
        if (family==fit_svensson) n=4
    end function nbeta

    pure elemental logical function good(curve) result(ok)
        type(fitted_treasury_curve), intent(in) :: curve
        integer :: b,k
        b=nbeta(curve%family)
        ok=.false.
        if (curve%family==fit_exponential_splines) then
            b=curve%spline_count
            if (b<2.or.b>max_spline) return
            if (.not.all(ieee_is_finite([curve%kappa,curve%spline_horizon,curve%coefficient(:b)]))) return
            if (curve%kappa<1.e-4_dp.or.curve%kappa>2.or.curve%spline_horizon<=0.or.curve%spline_horizon>max_years) return
            if (sum(abs(curve%coefficient(:b)))>1.e6_dp) return
            ok=abs(sum(curve%coefficient(:b))-1)<1.e-9_dp
            return
        end if
        if (b==0) return
        k=b-2
        if (.not.all(ieee_is_finite(curve%beta(:b))).or..not.all(ieee_is_finite(curve%tau(:k)))) return
        if (any(abs(curve%beta(:b))>32._dp).or.any(curve%tau(:k)<1.e-5_dp).or.any(curve%tau(:k)>1.e5_dp)) return
        ok=.true.
    end function good

    pure elemental logical function valid_time(t)
        real(dp), intent(in) :: t
        valid_time=.false.
        if (.not.ieee_is_finite(t)) return
        valid_time=t>=0.and.t<=max_years
    end function valid_time

    pure elemental real(dp) function fitted_zero(curve,t) result(z)
        type(fitted_treasury_curve), intent(in) :: curve
        real(dp), intent(in) :: t
        real(dp) :: a,b,e
        z=nan()
        if (.not.good(curve).or..not.valid_time(t)) return
        if (curve%family==fit_exponential_splines) then
            if (t==0) then
                z=fitted_forward(curve,t)
            else
                a=fitted_discount(curve,t)
                if (ieee_is_finite(a)) z=-log(a)/t
            end if
            return
        end if
        call loadings(t/curve%tau(1),a,b,e)
        z=curve%beta(1)+curve%beta(2)*a+curve%beta(3)*b
        if (curve%family==fit_svensson) then
            call loadings(t/curve%tau(2),a,b,e)
            z=z+curve%beta(4)*b
        end if
    end function fitted_zero

    pure elemental real(dp) function fitted_forward(curve,t) result(f)
        type(fitted_treasury_curve), intent(in) :: curve
        real(dp), intent(in) :: t
        real(dp) :: x,y,e
        integer :: j
        f=nan()
        if (.not.good(curve).or..not.valid_time(t)) return
        if (curve%family==fit_exponential_splines) then
            y=fitted_discount(curve,t)
            if (.not.ieee_is_finite(y)) return
            x=curve%kappa*t
            f=curve%kappa*sum([(j*curve%coefficient(j)*exp(-j*x),j=1,curve%spline_count)])/y
            return
        end if
        x=t/curve%tau(1)
        e=exp(-x)
        f=curve%beta(1)+(curve%beta(2)+curve%beta(3)*x)*e
        if (curve%family==fit_svensson) then
            y=t/curve%tau(2)
            f=f+curve%beta(4)*y*exp(-y)
        end if
    end function fitted_forward

    pure elemental real(dp) function fitted_discount(curve,t) result(d)
        type(fitted_treasury_curve), intent(in) :: curve
        real(dp), intent(in) :: t
        real(dp) :: z
        integer :: j
        d=nan()
        if (curve%family==fit_exponential_splines) then
            if (.not.good(curve).or..not.valid_time(t)) return
            if (t>curve%spline_horizon) return
            z=exp(-curve%kappa*t)
            d=curve%coefficient(curve%spline_count)
            do j=curve%spline_count-1,1,-1
                d=d*z+curve%coefficient(j)
            end do
            d=d*z
            if (d<=0) d=nan()
            return
        end if
        z=fitted_zero(curve,t)
        if (.not.ieee_is_finite(z)) return
        if (abs(t*z)>100) return
        d=exp(-t*z)
    end function fitted_discount

    pure elemental real(dp) function fitted_discount_day(curve,day) result(d)
        type(fitted_treasury_curve), intent(in) :: curve
        integer, intent(in) :: day
        d=nan()
        if (.not.valid_day(day).or..not.valid_day(curve%reference_day)) return
        d=fitted_discount(curve,real(day-curve%reference_day,dp)/365)
    end function fitted_discount_day

    ! Regular par coupons on equally spaced year-fraction times, without date rolling or stubs.
    pure elemental real(dp) function fitted_par(curve,periods,frequency) result(p)
        type(fitted_treasury_curve), intent(in) :: curve
        integer, intent(in) :: periods,frequency
        real(dp) :: a,d
        integer :: j
        p=nan()
        if (periods<1.or.frequency<1.or.frequency>365) return
        if (.not.valid_time(real(periods,dp)/frequency)) return
        a=0
        do j=1,periods
            d=fitted_discount(curve,real(j,dp)/frequency)
            if (.not.ieee_is_finite(d)) return
            a=a+d
        end do
        p=frequency*(1-d)/a
    end function fitted_par

    pure function make_treasury_fit_quote(settle,dates,flows,clean,accrued,weight) result(q)
        integer, intent(in) :: settle,dates(:)
        real(dp), intent(in) :: flows(:),clean,accrued
        real(dp), optional, intent(in) :: weight
        type(treasury_fit_quote) :: q
        integer :: n
        real(dp) :: w
        n=size(dates)
        if (n<1.or.n>max_flows.or.size(flows)/=n) return
        if (.not.valid_day(settle).or..not.all(valid_day(dates))) return
        if (dates(1)<=settle.or.any(dates(2:)<=dates(:n-1))) return
        if (.not.all(ieee_is_finite([clean,accrued])).or..not.all(ieee_is_finite(flows))) return
        if (clean<=0.or.clean>1.e6_dp.or.accrued<0.or.accrued>1.e6_dp) return
        if (flows(n)<=0.or.any(flows<0).or.any(flows>1.e6_dp)) return
        w=1
        if (present(weight)) w=weight
        if (.not.ieee_is_finite(w)) return
        if (w<1.e-12_dp.or.w>1.e12_dp) return
        q=treasury_fit_quote(settle,dates,flows,accrued,clean,w)
    end function make_treasury_fit_quote

    pure elemental function treasury_fit_bond_quote(bond,settle,clean,weight) result(q)
        type(treasury_bond), intent(in) :: bond
        integer, intent(in) :: settle
        real(dp), intent(in) :: clean
        real(dp), optional, intent(in) :: weight
        type(treasury_fit_quote) :: q
        integer, allocatable :: dates(:)
        real(dp), allocatable :: flows(:)
        real(dp) :: accrued
        integer :: status,k
        call treasury_accrual(bond,settle,accrued,status)
        if (status/=qf_ok) return
        call treasury_cashflows(bond,dates,flows)
        k=1+count(dates<=settle)
        q=make_treasury_fit_quote(settle,dates(k:),flows(k:),clean,accrued,weight)
    end function treasury_fit_bond_quote

    pure elemental real(dp) function fitted_clean_price(curve,q) result(p)
        type(fitted_treasury_curve), intent(in) :: curve
        type(treasury_fit_quote), intent(in) :: q
        real(dp) :: ds,d
        integer :: j
        p=nan()
        if (.not.allocated(q%dates)) return
        ds=fitted_discount_day(curve,q%settle)
        if (.not.ieee_is_finite(ds)) return
        p=-q%accrued
        do j=1,size(q%dates)
            d=fitted_discount_day(curve,q%dates(j))
            if (.not.ieee_is_finite(d)) then
                p=nan()
                return
            end if
            p=p+q%flows(j)*(d/ds)
        end do
    end function fitted_clean_price

    ! Parameters for the optimizer: beta in percentage points, log(tau) in years.
    pure subroutine term(t,curve,l,d)
        real(dp), intent(in) :: t
        type(fitted_treasury_curve), intent(in) :: curve
        real(dp), intent(out) :: l,d(:)
        real(dp) :: x,y,a,b,e,b2,e2,d1
        integer :: k
        k=nbeta(curve%family)
        x=t/curve%tau(1)
        call loadings(x,a,b,e)
        l=curve%beta(1)+curve%beta(2)*a+curve%beta(3)*b
        d(:3)=.01_dp*[1._dp,a,b]
        d1=curve%beta(2)*b+curve%beta(3)*(b-x*e)
        d(k+1)=d1
        if (k==4) then
            y=t/curve%tau(2)
            call loadings(y,a,b2,e2)
            l=l+curve%beta(4)*b2
            d(4)=.01_dp*b2
            d(6)=curve%beta(4)*(b2-y*e2)
        end if
        l=-t*l
        d=-t*d
    end subroutine term

    pure logical function valid_quotes(ref,q) result(ok)
        integer, intent(in) :: ref
        type(treasury_fit_quote), intent(in) :: q(:)
        integer :: i
        ok=.false.
        if (.not.valid_day(ref).or.size(q)<1.or.size(q)>max_bonds) return
        do i=1,size(q)
            if (.not.allocated(q(i)%dates)) return
            if (q(i)%settle<ref.or.q(i)%dates(size(q(i)%dates))-ref>365*max_years) return
        end do
        ok=.true.
    end function valid_quotes

    pure subroutine evaluate(curve,q,w,r,j,ok)
        type(fitted_treasury_curve), intent(in) :: curve
        type(treasury_fit_quote), intent(in) :: q(:)
        real(dp), intent(in) :: w(:)
        real(dp), intent(out) :: r(:),j(:,:)
        logical, intent(out) :: ok
        real(dp) :: l,ls,b(size(j,2)),bs(size(j,2)),v
        integer :: i,k,ref
        ok=.false.
        ref=curve%reference_day
        do i=1,size(q)
            call term(real(q(i)%settle-ref,dp)/365,curve,ls,bs)
            if (abs(ls)>100) return
            r(i)=-q(i)%clean-q(i)%accrued
            j(i,:)=0
            do k=1,size(q(i)%dates)
                call term(real(q(i)%dates(k)-ref,dp)/365,curve,l,b)
                if (abs(l)>100) return
                v=q(i)%flows(k)*exp(l-ls)
                r(i)=r(i)+v
                j(i,:)=j(i,:)+v*(b-bs)
            end do
            r(i)=w(i)*r(i)
            j(i,:)=w(i)*j(i,:)
        end do
        ok=.true.
    end subroutine evaluate

    pure subroutine treasury_fit_identification(curve,quotes,singular,rank,weak,status)
        type(fitted_treasury_curve), intent(in) :: curve
        type(treasury_fit_quote), intent(in) :: quotes(:)
        real(dp), intent(out) :: singular(6)
        integer, intent(out) :: rank,status
        logical, intent(out) :: weak
        real(dp), allocatable :: r(:),j(:,:),w(:)
        integer :: c,b
        logical :: ok
        singular=nan()
        status=qf_invalid
        rank=0
        weak=.true.
        if (.not.good(curve).or..not.valid_quotes(curve%reference_day,quotes)) return
        b=nbeta(curve%family)
        c=2*b-2
        allocate(j(size(quotes),c),r(size(quotes)),w(size(quotes)))
        w=quotes%weight/norm2(quotes%weight)
        call evaluate(curve,quotes,w,r,j,ok)
        if (.not.ok) return
        singular=0
        call column_spectrum(j,singular(:c))
        rank=count(singular(:c)>max(1.e-12_dp,1.e-7_dp*singular(1)))
        weak=rank<c.or.singular(c)<1.e-3_dp*singular(1)
        status=qf_ok
    end subroutine treasury_fit_identification

    pure function model_at(family,ref,x) result(curve)
        integer, intent(in) :: family,ref
        real(dp), intent(in) :: x(:)
        type(fitted_treasury_curve) :: curve
        integer :: b
        b=nbeta(family)
        curve%family=family
        curve%reference_day=ref
        curve%beta(:b)=.01_dp*x(:b)
        curve%tau(:b-2)=exp(x(b+1:))
    end function model_at

    pure function fit_treasury_curve(family,ref,quotes,initial) result(out)
        integer, intent(in) :: family,ref
        type(treasury_fit_quote), intent(in) :: quotes(:)
        type(fitted_treasury_curve), optional, intent(in) :: initial
        type(treasury_fit_result) :: out
        integer, parameter :: starts=12
        real(dp), parameter :: first(starts)=[.55_dp,1.1_dp,2.1_dp,3.5_dp,6._dp,10._dp, &
                                               .65_dp,1.3_dp,3._dp,5._dp,9._dp,15._dp]
        real(dp), parameter :: second(starts)=[3._dp,4.2_dp,7._dp,10._dp,14._dp,2.5_dp, &
                                                9._dp,15._dp,1.1_dp,2._dp,4._dp,21._dp]
        real(dp) :: loss,trial,lambda,rate,t,pg
        real(dp), allocatable :: j(:,:),jnew(:,:),r(:),rnew(:),w(:),x(:),y(:),h(:,:),g(:),dx(:),lo(:),hi(:),scale(:),xs(:,:)
        real(dp) :: errors(starts+1)
        integer :: n,c,b,i,s,k,best,local_status,ns
        logical :: ok,done(starts+1)

        out%weighted_rmse=nan()
        out%max_abs_price_error=nan()
        out%singular_values=nan()
        b=nbeta(family)
        if (b==0.or..not.valid_quotes(ref,quotes)) return
        c=2*b-2
        n=size(quotes)
        if (n<c) return
        allocate(j(n,c),jnew(n,c),r(n),rnew(n),w(n),x(c),y(c),h(c,c),g(c),dx(c),lo(c),hi(c),scale(c),xs(c,starts+1))
        w=quotes%weight/norm2(quotes%weight)
        lo(:b)=-100*beta_max
        hi(:b)=100*beta_max
        lo(b+1:)=log(tau_min)
        hi(b+1:)=log(tau_max)
        rate=0
        do i=1,n
            t=real(quotes(i)%dates(size(quotes(i)%dates))-quotes(i)%settle,dp)/365
            rate=rate+max(-.2_dp,min(.3_dp,-log((quotes(i)%clean+quotes(i)%accrued)/sum(quotes(i)%flows))/t))/n
        end do
        ns=starts
        if (present(initial)) then
            if (.not.good(initial).or.initial%family/=family) return
            x=[100*initial%beta(:b),log(initial%tau(:b-2))]
            if (any(x<lo).or.any(x>hi)) return
            ns=ns+1
            xs(:,ns)=x
        end if
        errors=huge(1._dp)
        done=.false.
        do s=1,ns
            if (s<=starts) then
                x(:3)=[100*rate,-1.5_dp,1.5_dp]
                x(b+1)=log(first(s))
                if (b==4) then
                    x(4)=merge(.75_dp,-.75_dp,mod(s,2)==0)
                    x(6)=log(second(s))
                end if
            else
                x=xs(:,s)
            end if
            call evaluate(model_at(family,ref,x),quotes,w,r,j,ok)
            if (.not.ok) cycle
            loss=dot_product(r,r)
            lambda=1.e-3_dp
            do k=1,240
                if (loss<1.e-23_dp) then
                    done(s)=.true.
                    exit
                end if
                scale=max(norm2(j,dim=1),1.e-9_dp)
                h=matmul(transpose(j),j)
                g=matmul(r,j)
                do i=1,c
                    h(i,:)=h(i,:)/(scale(i)*scale)
                end do
                pg=maxval(abs(x-max(lo,min(hi,x-g/scale**2))))
                if (pg<1.e-10_dp) then
                    done(s)=.true.
                    exit
                end if
                call solve_damped(h,g/scale,lambda,dx)
                dx=dx/scale
                dx=dx/max(1._dp,maxval(abs(dx))/5)
                y=max(lo,min(hi,x+dx))
                call evaluate(model_at(family,ref,y),quotes,w,rnew,jnew,ok)
                if (ok) then
                    trial=dot_product(rnew,rnew)
                    if (trial<loss) then
                        x=y
                        r=rnew
                        j=jnew
                        loss=trial
                        lambda=max(1.e-13_dp,lambda/4)
                        cycle
                    end if
                end if
                lambda=lambda*8
                if (lambda>1.e8_dp) then
                    done(s)=pg<1.e-6_dp
                    exit
                end if
            end do
            errors(s)=sqrt(loss)
            xs(:,s)=x
        end do
        best=minloc(errors,dim=1)
        if (errors(best)==huge(1._dp)) return
        x=xs(:,best)
        out%curve=model_at(family,ref,x)
        out%weighted_rmse=errors(best)
        out%status=merge(qf_ok,qf_no_convergence,done(best))
        out%at_bound=any(x-lo<1.e-6_dp.or.hi-x<1.e-6_dp)
        out%near_optimal_starts=count(errors<=errors(best)+1.e-6_dp)
        out%price_residual=fitted_clean_price(out%curve,quotes)-quotes%clean
        out%max_abs_price_error=maxval(abs(out%price_residual))
        call treasury_fit_identification(out%curve,quotes,out%singular_values,out%rank,out%weak_identification,local_status)
        if (local_status/=qf_ok) out%status=local_status
    end function fit_treasury_curve
    ! One-sided Jacobi SVD on a small matrix; avoids squaring the conditioning.
    pure subroutine column_spectrum(j,s)
        real(dp), intent(in) :: j(:,:)
        real(dp), intent(out) :: s(size(j,2))
        real(dp) :: w(size(j,1),size(j,2)),u(size(j,1)),aa,bb,ab,z,t,c,sn,big,tmp
        integer :: i,k,sweep,l
        logical :: changed
        big=maxval(abs(j))
        s=0
        if (big==0) return
        w=j/big
        do sweep=1,35
            changed=.false.
            do i=1,size(j,2)-1
                do k=i+1,size(j,2)
                    aa=dot_product(w(:,i),w(:,i))
                    bb=dot_product(w(:,k),w(:,k))
                    ab=dot_product(w(:,i),w(:,k))
                    if (abs(ab)<=1.e-14_dp*sqrt(aa*bb).or.abs(ab)<1.e-28_dp) cycle
                    z=(bb-aa)/(2*ab)
                    t=sign(1.0_dp,z)/(abs(z)+hypot(1.0_dp,z))
                    c=1/sqrt(1+t*t)
                    sn=t*c
                    u=w(:,i)
                    w(:,i)=c*u-sn*w(:,k)
                    w(:,k)=sn*u+c*w(:,k)
                    changed=.true.
                end do
            end do
            if (.not.changed) exit
        end do
        s=big*norm2(w,dim=1)
        do i=1,size(j,2)-1
            l=i-1+maxloc(s(i:),dim=1)
            tmp=s(l)
            s(l)=s(i)
            s(i)=tmp
        end do
    end subroutine column_spectrum

    pure subroutine solve_damped(h,g,damping,step)
        real(dp), intent(in) :: h(:,:),g(:),damping
        real(dp), intent(out) :: step(size(g))
        real(dp) :: a(size(g),size(g)),b(size(g)),r
        integer :: i,k
        a=h
        b=-g
        do k=1,size(g)
            a(k,k)=a(k,k)+damping
        end do
        ! Gaussian elimination on the positive definite damped system.
        do k=1,size(g)
            if (a(k,k)<=0.0_dp) then
                step=0.0_dp
                return
            end if
            do i=k+1,size(g)
                r=a(i,k)/a(k,k)
                a(i,k+1:)=a(i,k+1:)-r*a(k,k+1:)
                b(i)=b(i)-r*b(k)
            end do
        end do
        do i=size(g),1,-1
            step(i)=(b(i)-dot_product(a(i,i+1:),step(i+1:)))/a(i,i)
        end do
    end subroutine solve_damped

    ! Common-settlement exponential spline fit with D(0)=1.
    ! For a fixed decay the bond-PV objective is linear in all free
    ! coefficients. Optionally profile the decay through the same linear fit.
    pure function fit_treasury_exponential_splines(ref,quotes,coefficient_count,kappa,decay_range,horizon) result(out)
        integer, intent(in) :: ref,coefficient_count
        type(treasury_fit_quote), intent(in) :: quotes(:)
        real(dp), intent(in), optional :: kappa,decay_range(2),horizon
        type(treasury_spline_result) :: out
        integer, parameter :: scans=81
        real(dp), parameter :: golden=.6180339887498948482_dp
        real(dp) :: weights(size(quotes)),z(scans),loss(scans),lo,hi,h,c(max_spline),bestc(max_spline)
        real(dp) :: xmin,best,p0,p1,fl,fr,xl,xr,max_h,t
        real(dp), allocatable :: jac(:,:),dr(:)
        integer :: nc,np,i,j,k,n
        logical :: profile
        out%weighted_rmse=nan()
        out%max_abs_price_error=nan()
        if (.not.valid_quotes(ref,quotes)) return
        if (any(quotes%settle/=ref)) return
        nc=coefficient_count
        if (nc<2.or.nc>max_spline) return
        profile=.not.present(kappa)
        if (present(kappa).and.present(decay_range)) return
        np=nc-1
        if (profile) np=nc
        n=size(quotes)
        if (n<np) return
        max_h=0
        do i=1,n
            j=size(quotes(i)%dates)
            max_h=max(max_h,real(quotes(i)%dates(j)-ref,dp)/365)
        end do
        h=max_h
        if (present(horizon)) h=horizon
        if (.not.ieee_is_finite(h)) return
        if (h<max_h.or.h>max_years) return
        weights=quotes%weight/norm2(quotes%weight)
        best=huge(1._dp)
        xmin=0
        bestc=0
        if (profile) then
            lo=log(.005_dp)
            hi=log(.5_dp)
            if (present(decay_range)) then
                if (.not.all(ieee_is_finite(decay_range))) return
                if (decay_range(1)<1.e-4_dp.or.decay_range(2)>2.or.decay_range(2)<=decay_range(1)) return
                lo=log(decay_range(1))
                hi=log(decay_range(2))
            end if
            p0=lo
            p1=hi
            do i=1,scans
                z(i)=lo+(hi-lo)*(i-1)/(scans-1)
                call spline_profile(exp(z(i)),quotes,weights,nc,h,c,loss(i))
                if (loss(i)<best) then
                    best=loss(i)
                    bestc=c
                    xmin=z(i)
                end if
            end do
            do i=2,scans-1
                if (loss(i)>min(loss(i-1),loss(i+1)).or.loss(i)==huge(1._dp)) cycle
                lo=z(i-1)
                hi=z(i+1)
                xl=hi-golden*(hi-lo)
                xr=lo+golden*(hi-lo)
                call spline_profile(exp(xl),quotes,weights,nc,h,c,fl)
                call spline_profile(exp(xr),quotes,weights,nc,h,c,fr)
                do j=1,70
                    if (fl<fr) then
                        hi=xr
                        xr=xl
                        fr=fl
                        xl=hi-golden*(hi-lo)
                        call spline_profile(exp(xl),quotes,weights,nc,h,c,fl)
                        t=xl
                        k=1
                    else
                        lo=xl
                        xl=xr
                        fl=fr
                        xr=lo+golden*(hi-lo)
                        call spline_profile(exp(xr),quotes,weights,nc,h,c,fr)
                        t=xr
                        k=2
                    end if
                    if (merge(fl,fr,k==1)<best) then
                        best=merge(fl,fr,k==1)
                        bestc=c
                        xmin=t
                    end if
                    if (hi-lo<2.e-11_dp) exit
                end do
            end do
            out%at_bound=min(abs(xmin-p0),abs(xmin-p1))<1.e-7_dp
        else
            if (.not.ieee_is_finite(kappa)) return
            if (kappa<1.e-4_dp.or.kappa>2) return
            xmin=log(kappa)
            call spline_profile(kappa,quotes,weights,nc,h,bestc,best)
        end if
        out%status=qf_no_convergence
        if (best==huge(1._dp)) return
        out%curve%family=fit_exponential_splines
        out%curve%reference_day=ref
        out%curve%spline_count=nc
        out%curve%kappa=exp(xmin)
        out%curve%spline_horizon=h
        out%curve%coefficient=bestc
        allocate(out%price_residual(n),jac(n,np),dr(n))
        call spline_design(out%curve%kappa,quotes,weights,nc,jac(:,:nc-1),dr)
        if (profile) then
            jac(:,np)=0
            do i=1,n
                do j=1,size(quotes(i)%dates)
                    t=out%curve%kappa*real(quotes(i)%dates(j)-ref,dp)/365
                    jac(i,np)=jac(i,np)-weights(i)*quotes(i)%flows(j)*t*sum( &
                        [(k*bestc(k)*exp(-k*t),k=1,nc)])
                end do
            end do
        end if
        do i=1,n
            out%price_residual(i)=fitted_clean_price(out%curve,quotes(i))-quotes(i)%clean
        end do
        out%status=qf_ok
        out%weighted_rmse=sqrt(best)
        out%max_abs_price_error=maxval(abs(out%price_residual))
        out%rank=jacobian_rank(jac)
        out%weak_identification=out%rank<np.or.out%at_bound
    end function fit_treasury_exponential_splines

    pure subroutine spline_design(kappa,quotes,weights,nc,a,y)
        real(dp), intent(in) :: kappa,weights(:)
        type(treasury_fit_quote), intent(in) :: quotes(:)
        integer, intent(in) :: nc
        real(dp), intent(out) :: a(:,:),y(:)
        integer :: i,j,k
        real(dp) :: t,x,v
        do i=1,size(quotes)
            y(i)=quotes(i)%clean+quotes(i)%accrued
            a(i,:)=0
            do j=1,size(quotes(i)%dates)
                t=real(quotes(i)%dates(j)-quotes(i)%settle,dp)/365
                x=exp(-kappa*t)
                v=quotes(i)%flows(j)*x
                y(i)=y(i)-v
                do k=1,nc-1
                    a(i,k)=a(i,k)+v*(x**k-1)
                end do
            end do
            y(i)=y(i)*weights(i)
            a(i,:)=a(i,:)*weights(i)
        end do
    end subroutine spline_design

    pure subroutine spline_profile(kappa,quotes,w,nc,h,c,loss)
        real(dp), intent(in) :: kappa,w(:),h
        type(treasury_fit_quote), intent(in) :: quotes(:)
        integer, intent(in) :: nc
        real(dp), intent(out) :: c(:),loss
        real(dp) :: q(size(quotes),nc-1),r(nc-1,nc-1),a(size(quotes),nc-1),y(size(quotes)),b(nc-1)
        real(dp) :: scale,v(size(quotes)),d
        integer :: i,j,p
        c=0
        loss=huge(1._dp)
        p=nc-1
        call spline_design(kappa,quotes,w,nc,a,y)
        scale=maxval(norm2(a,dim=1))
        r=0
        ! Twice-orthogonalized MGS avoids squaring the condition number.
        do j=1,p
            v=a(:,j)
            do i=1,j-1
                r(i,j)=dot_product(q(:,i),v)
                v=v-r(i,j)*q(:,i)
            end do
            do i=1,j-1
                d=dot_product(q(:,i),v)
                r(i,j)=r(i,j)+d
                v=v-d*q(:,i)
            end do
            r(j,j)=norm2(v)
            if (r(j,j)<=max(1.e-14_dp,1.e-11_dp*scale)) return
            q(:,j)=v/r(j,j)
            b(j)=dot_product(q(:,j),y)
        end do
        do i=p,1,-1
            b(i)=(b(i)-dot_product(r(i,i+1:),b(i+1:)))/r(i,i)
        end do
        c(2:nc)=b
        c(1)=1-sum(b)
        if (sum(abs(c))>1.e6_dp) return
        if (.not.spline_positive(c(:nc),exp(-kappa*h))) return
        loss=sum((matmul(a,b)-y)**2)
    end subroutine spline_profile

    ! Convert the power polynomial D(x)/x, x=exp(-kappa*t), to Bernstein
    ! coefficients on [xmin,1]. Subdivided Bernstein hulls certify positivity
    ! over the entire requested horizon, not just at observed payments.
    pure logical function spline_positive(c,xmin) result(ok)
        real(dp), intent(in) :: c(:),xmin
        real(dp) :: power(size(c)),bern(size(c)),choose(size(c),size(c)),h
        integer :: n,i,j
        n=size(c)
        choose=0
        choose(:,1)=1
        do i=2,n
            do j=2,i
                choose(i,j)=choose(i-1,j-1)+choose(i-1,j)
            end do
        end do
        h=1-xmin
        do j=1,n
            power(j)=h**(j-1)*sum([(c(i)*choose(i,j)*xmin**(i-j),i=j,n)])
        end do
        do j=1,n
            bern(j)=sum([(power(i)*choose(j,i)/choose(n,i),i=1,j)])
        end do
        ok=positive_hull(bern,0)
    end function spline_positive

    pure recursive logical function positive_hull(z,level) result(ok)
        real(dp), intent(in) :: z(:)
        integer, intent(in) :: level
        real(dp) :: l(size(z)),r(size(z)),q(size(z))
        integer :: i,n
        n=size(z)
        ok=.false.
        if (z(1)<=1.e-10_dp.or.z(n)<=1.e-10_dp) return
        if (all(z>1.e-10_dp)) then
            ok=.true.
            return
        end if
        if (level>=16) return
        l(1)=z(1)
        r(n)=z(n)
        q=z
        do i=1,n-1
            q(:n-i)=(q(:n-i)+q(2:n-i+1))/2
            l(i+1)=q(1)
            r(n-i)=q(n-i)
        end do
        if (.not.positive_hull(l,level+1)) return
        ok=positive_hull(r,level+1)
    end function positive_hull
end module qf_treasury_fit
