! QuantLib-style SwaptionHelper quote conversion and G2 model premium fitting.
! Native bounded optimizer and identification diagnostics, not a copy of QuantLib's optimizer.
module qf_g2_calibration
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_no_convergence
    use qf_hw_calibration, only: g2_swaption_quote=>hw_swaption_quote
    use qf_g2_rates, only: g2_short_rate,g2_swaption_result,g2_swaption
    use qf_market_swaption, only: swaption_terms,market_swaption_result,make_swaption_terms,market_swaption
    implicit none
    private
    integer, parameter :: nf=5,nstart=7
    real(dp), parameter :: lo(nf)=[log(.001_dp),log(.0001_dp),log(.001_dp),log(.0001_dp),-.995_dp], &
                           hi(nf)=[log(3.0_dp),log(.15_dp),log(3.0_dp),log(.15_dp),.995_dp]
    ! Parameter order: a, sigma, b, eta, rho. Sensitivities use logs of the first four.
    type, public :: g2_fit_result
        type(g2_short_rate) :: model
        real(dp) :: scaled_rms,max_scaled_error,singular_values(nf)
        integer :: local_rank,status,near_optimal_starts
        logical :: at_bound,weak_identification
        type(g2_short_rate), allocatable :: near_optimal_models(:)
    end type g2_fit_result

    public :: g2_swaption_quote,g2_quote_from_vol,g2_swaption_quote_price,g2_fit_swaptions,g2_identification
contains
    pure function g2_quote_from_vol(side,exercise,start,pay_times,df_start,df_pay,accrual, &
                                   nominal,strike,vol_time,vol,model,scale,shift) result(q)
        integer, intent(in) :: side,model
        real(dp), intent(in) :: exercise,start,pay_times(:),df_start,df_pay(:),accrual(:), &
                                nominal,strike,vol_time,vol,scale
        real(dp), optional, intent(in) :: shift
        type(g2_swaption_quote) :: q
        type(swaption_terms) :: terms
        type(market_swaption_result) :: market
        integer :: n
        real(dp) :: forward,pv
        q%premium=ieee_value(0.0_dp,ieee_quiet_nan)
        q%scale=scale
        n=size(df_pay)
        if (n<1.or.n>512.or.n/=size(accrual).or.n/=size(pay_times)) return
        if (.not.all(ieee_is_finite([exercise,start,pay_times,df_start,df_pay,accrual,nominal,strike,scale]))) return
        if (nominal<1.e-12_dp.or.nominal>1.e12_dp.or.strike<0.or.strike>100) return
        if (exercise<=0.or.start<exercise.or.pay_times(1)<=start.or.pay_times(n)>100.0_dp) return
        if (any(pay_times(2:)<=pay_times(:n-1))) return
        if (min(df_start,minval(df_pay))<1.e-10_dp.or.max(df_start,maxval(df_pay))>100) return
        if (any(accrual<1.e-8_dp).or.any(accrual>100)) return
        pv=dot_product(accrual,df_pay)
        ! Unspread, single-curve floating leg: PV of the start bond less the terminal bond.
        forward=(df_start-df_pay(n))/pv
        terms=make_swaption_terms(accrual,df_pay,accrual,df_pay,spread=0.0_dp, &
                                  float_forward=spread_rate(forward,n))
        market=market_swaption(terms,side,strike,vol_time,vol,model,shift)
        if (market%status/=qf_ok) return
        q=g2_swaption_quote(exercise,start,df_start,nominal,nominal*market%price,scale, &
                           side,pay_times,df_pay,nominal*strike*accrual)
    end function g2_quote_from_vol

    pure function spread_rate(forward,n) result(v)
        integer, intent(in) :: n
        real(dp), intent(in) :: forward
        real(dp) :: v(n)
        v=forward
    end function spread_rate

    pure elemental function g2_swaption_quote_price(model,quote) result(price)
        type(g2_short_rate), intent(in) :: model
        type(g2_swaption_quote), intent(in) :: quote
        real(dp) :: price
        type(g2_swaption_result) :: p
        price=ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not.allocated(quote%pay_times).or..not.allocated(quote%df_pay).or. &
            .not.allocated(quote%coupon_cash)) return
        p=g2_swaption(model,quote%side,quote%exercise,quote%start,quote%pay_times, &
                      quote%df_start,quote%df_pay,quote%nominal,quote%coupon_cash)
        if (p%status==qf_ok) price=p%price
    end function g2_swaption_quote_price

    pure elemental function model_at(x1,x2,x3,x4,x5) result(m)
        real(dp), intent(in) :: x1,x2,x3,x4,x5
        type(g2_short_rate) :: m
        m=g2_short_rate(exp(x1),exp(x2),exp(x3),exp(x4),x5)
    end function model_at

    pure elemental function ordered(m) result(o)
        type(g2_short_rate), intent(in) :: m
        type(g2_short_rate) :: o
        o=m
        if (m%a>m%b.or.(m%a==m%b.and.m%sigma>m%eta)) o=g2_short_rate(m%b,m%eta,m%a,m%sigma,m%rho)
    end function ordered

    pure function good_quotes(quotes) result(ok)
        type(g2_swaption_quote), intent(in) :: quotes(:)
        logical :: ok
        ok=.false.
        if (size(quotes)<1.or.size(quotes)>500) return
        if (.not.all(ieee_is_finite(quotes%premium)).or..not.all(ieee_is_finite(quotes%scale))) return
        ok=all(quotes%premium>=0).and.all(quotes%premium<=1.e12_dp).and. &
           all(quotes%scale>=1.e-8_dp).and.all(quotes%scale<=1.e12_dp)
    end function good_quotes

    pure subroutine residual(x,quotes,r,ok)
        real(dp), intent(in) :: x(nf)
        type(g2_swaption_quote), intent(in) :: quotes(:)
        real(dp), intent(out) :: r(size(quotes))
        logical, intent(out) :: ok
        real(dp) :: prices(size(quotes))
        prices=g2_swaption_quote_price(model_at(x(1),x(2),x(3),x(4),x(5)),quotes)
        ok=all(ieee_is_finite(prices))
        if (ok) r=(prices-quotes%premium)/quotes%scale
    end subroutine residual

    pure subroutine jacobian(x,quotes,j,ok)
        real(dp), intent(in) :: x(nf)
        type(g2_swaption_quote), intent(in) :: quotes(:)
        real(dp), intent(out) :: j(size(quotes),nf)
        logical, intent(out) :: ok
        real(dp) :: p(nf),q(nf),r1(size(quotes)),r2(size(quotes))
        integer :: k
        do k=1,nf
            p=x
            q=x
            p(k)=max(lo(k),x(k)-2.e-5_dp)
            q(k)=min(hi(k),x(k)+2.e-5_dp)
            call residual(p,quotes,r1,ok)
            if (.not.ok) return
            call residual(q,quotes,r2,ok)
            if (.not.ok) return
            j(:,k)=(r2-r1)/(q(k)-p(k))
        end do
    end subroutine jacobian

    ! One-sided Jacobi SVD on five columns; avoids squaring the conditioning.
    pure subroutine column_spectrum(j,s)
        real(dp), intent(in) :: j(:,:)
        real(dp), intent(out) :: s(nf)
        real(dp) :: w(size(j,1),nf),u(size(j,1)),aa,bb,ab,z,t,c,sn,big,tmp
        integer :: i,k,sweep,l
        logical :: changed
        big=maxval(abs(j))
        s=0
        if (big==0) return
        w=j/big
        do sweep=1,35
            changed=.false.
            do i=1,nf-1
                do k=i+1,nf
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
        do i=1,nf-1
            l=i-1+maxloc(s(i:),dim=1)
            tmp=s(l)
            s(l)=s(i)
            s(i)=tmp
        end do
    end subroutine column_spectrum

    pure subroutine g2_identification(model,quotes,singular_values,rank,weak,status)
        type(g2_short_rate), intent(in) :: model
        type(g2_swaption_quote), intent(in) :: quotes(:)
        real(dp), intent(out) :: singular_values(nf)
        integer, intent(out) :: rank,status
        logical, intent(out) :: weak
        real(dp) :: x(nf),j(size(quotes),nf)
        logical :: ok
        singular_values=ieee_value(0.0_dp,ieee_quiet_nan)
        rank=0
        weak=.true.
        status=qf_invalid
        if (.not.good_quotes(quotes)) return
        x=[model%a,model%sigma,model%b,model%eta,model%rho]
        if (.not.all(ieee_is_finite(x))) return
        if (any(x(:4)<=0)) return
        x(:4)=log(x(:4))
        if (any(x<lo-1.e-12_dp).or.any(x>hi+1.e-12_dp)) return
        x=max(lo,min(hi,x))
        call jacobian(x,quotes,j,ok)
        if (.not.ok) return
        call column_spectrum(j,singular_values)
        rank=count(singular_values>max(1.e-10_dp,1.e-6_dp*singular_values(1)))
        weak=rank<nf.or.singular_values(nf)<1.e-3_dp*singular_values(1)
        status=qf_ok
    end subroutine g2_identification

    pure subroutine solve_damped(h,g,damping,step)
        real(dp), intent(in) :: h(nf,nf),g(nf),damping
        real(dp), intent(out) :: step(nf)
        real(dp) :: a(nf,nf),b(nf),r
        integer :: i,k
        a=h
        b=-g
        do k=1,nf
            a(k,k)=a(k,k)+damping
        end do
        ! Gaussian elimination on the positive definite damped system.
        do k=1,nf
            if (a(k,k)<=0.0_dp) then
                step=0.0_dp
                return
            end if
            do i=k+1,nf
                r=a(i,k)/a(k,k)
                a(i,k+1:)=a(i,k+1:)-r*a(k,k+1:)
                b(i)=b(i)-r*b(k)
            end do
        end do
        do i=nf,1,-1
            step(i)=(b(i)-dot_product(a(i,i+1:),step(i+1:)))/a(i,i)
        end do
    end subroutine solve_damped

    pure function g2_fit_swaptions(quotes,near_rms_tolerance) result(out)
        type(g2_swaption_quote), intent(in) :: quotes(:)
        real(dp), optional, intent(in) :: near_rms_tolerance
        type(g2_fit_result) :: out
        real(dp), parameter :: starts(nf,nstart)=reshape([ &
            .025_dp,.010_dp,.22_dp,.015_dp,-.7_dp, .08_dp,.012_dp,.60_dp,.015_dp,-.4_dp, &
            .12_dp,.012_dp,.12_dp,.012_dp,-.35_dp, .015_dp,.025_dp,.10_dp,.020_dp,-.85_dp, &
            .10_dp,.019_dp,1.00_dp,.035_dp,-.65_dp, .04_dp,.008_dp,.40_dp,.009_dp,.2_dp, &
            .20_dp,.016_dp,.70_dp,.014_dp,.5_dp],[nf,nstart])
        real(dp) :: r(size(quotes)),trial(size(quotes)),j(size(quotes),nf),results(nf,nstart),errs(nstart)
        real(dp) :: x(nf),y(nf),g(nf),h(nf,nf),step(nf),lambda,loss,candidate,hscale,pg,na,near
        integer :: n,s,k,best,ds
        logical :: ok,converged(nstart),keep(nstart)

        na=ieee_value(0.0_dp,ieee_quiet_nan)
        out%model=g2_short_rate(na,na,na,na,na)
        out%scaled_rms=na
        out%max_scaled_error=na
        out%singular_values=na
        out%local_rank=0
        out%status=qf_invalid
        out%near_optimal_starts=0
        out%at_bound=.false.
        out%weak_identification=.true.
        if (.not.good_quotes(quotes)) return
        n=size(quotes)
        near=1.e-6_dp
        if (present(near_rms_tolerance)) near=near_rms_tolerance
        if (.not.ieee_is_finite(near)) return
        if (near<0.0_dp.or.near>1.e12_dp) return
        converged=.false.
        errs=huge(1.0_dp)
        results=0
        do s=1,nstart
            x=starts(:,s)
            x(:4)=log(x(:4))
            call residual(x,quotes,r,ok)
            if (.not.ok) cycle
            loss=dot_product(r,r)/n
            lambda=1.e-3_dp
            do k=1,110
                if (loss<1.e-19_dp) then
                    converged(s)=.true.
                    exit
                end if
                call jacobian(x,quotes,j,ok)
                if (.not.ok) exit
                h=matmul(transpose(j),j)/n
                g=matmul(r,j)/n
                hscale=max(1.e-18_dp,maxval(abs(h)))
                h=h/hscale
                g=g/hscale
                pg=maxval(abs(x-max(lo,min(hi,x-g))))
                if (pg<1.e-11_dp) then
                    converged(s)=.true.
                    exit
                end if
                call solve_damped(h,g,lambda,step)
                step=step/max(1.0_dp,maxval(abs(step)))
                y=max(lo,min(hi,x+step))
                call residual(y,quotes,trial,ok)
                if (ok) then
                    candidate=dot_product(trial,trial)/n
                    if (candidate<loss) then
                        x=y
                        r=trial
                        loss=candidate
                        lambda=max(1.e-11_dp,lambda/4)
                        cycle
                    end if
                end if
                lambda=lambda*8
                if (lambda>1.e8_dp) then
                    converged(s)=pg<1.e-8_dp
                    exit
                end if
            end do
            errs(s)=sqrt(loss)
            results(:,s)=x
        end do
        best=minloc(errs,dim=1)
        if (errs(best)==huge(1.0_dp)) return
        x=results(:,best)
        out%model=ordered(model_at(x(1),x(2),x(3),x(4),x(5)))
        out%status=merge(qf_ok,qf_no_convergence,converged(best))
        out%scaled_rms=errs(best)
        out%at_bound=any(x-lo<1.e-6_dp.or.hi-x<1.e-6_dp)
        call residual(x,quotes,r,ok)
        if (ok) out%max_scaled_error=maxval(abs(r))
        call g2_identification(out%model,quotes,out%singular_values,out%local_rank,out%weak_identification,ds)
        keep=errs<=errs(best)+near
        out%near_optimal_starts=count(keep)
        allocate(out%near_optimal_models(out%near_optimal_starts))
        k=0
        do s=1,nstart
            if (.not.keep(s)) cycle
            k=k+1
            y=results(:,s)
            out%near_optimal_models(k)=ordered(model_at(y(1),y(2),y(3),y(4),y(5)))
        end do
    end function g2_fit_swaptions
end module qf_g2_calibration
