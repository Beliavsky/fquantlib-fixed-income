! Targeted adaptation of QuantLib 1.44 G2::discountBondOption and G2::swaption.
! See licenses/quantlib-g2-rates.txt.
module qf_g2_rates
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_is_finite
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds,qf_no_convergence,black_price
    use qf_hw_bond, only: hw_short_rate,hw_bond_option_result
    use qf_hw_swaption, only: hw_jamshidian_swaption,hw_swaption_result,hw_payer,hw_receiver
    use qf_brent, only: brent
    implicit none
    private
    real(dp), parameter :: root2=sqrt(2.0_dp),norm=1/sqrt(2*acos(-1.0_dp))
    type, public :: g2_short_rate
        real(dp) :: a,sigma,b,eta,rho
    end type g2_short_rate
    type, public :: g2_swaption_result
        real(dp) :: price,payer_swap_pv,integration_error
        integer :: status
    end type g2_swaption_result
    public :: g2_bond_option,g2_swaption
contains
    pure elemental function phi(x) result(v)
        real(dp), intent(in) :: x
        real(dp) :: v
        integer :: i
        if (x<.125_dp) then
            v=1
            do i=12,2,-1
                v=1-x*v/i
            end do
        else
            v=(1-exp(-x))/x
        end if
    end function phi

    pure elemental function valid(model) result(ok)
        type(g2_short_rate), intent(in) :: model
        logical :: ok
        ok=.false.
        if (.not. all(ieee_is_finite([model%a,model%b,model%sigma,model%eta,model%rho]))) return
        ok=min(model%a,model%b,model%sigma,model%eta)>=0 .and. &
           max(model%a,model%b,model%sigma,model%eta)<=10000 .and. abs(model%rho)<=1
    end function valid

    pure elemental subroutine loadings(model,e,s,t,x,y)
        type(g2_short_rate), intent(in) :: model
        real(dp), intent(in) :: e,s,t
        real(dp), intent(out) :: x,y
        real(dp) :: v1,v2,corr,l1,l2
        v1=phi(2*model%a*e)
        v2=phi(2*model%b*e)
        corr=model%rho*phi((model%a+model%b)*e)/sqrt(v1*v2)
        corr=max(-1.0_dp,min(1.0_dp,corr))
        l1=(t-s)*phi(model%a*(t-s))*exp(-model%a*(s-e))*model%sigma*sqrt(e*v1)
        l2=(t-s)*phi(model%b*(t-s))*exp(-model%b*(s-e))*model%eta*sqrt(e*v2)
        x=l1+corr*l2
        y=sqrt((1-corr)*(1+corr))*l2
    end subroutine loadings

    pure elemental function g2_bond_option(model,side,strike,expiry,maturity,df_expiry,df_maturity) result(out)
        type(g2_short_rate), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: strike,expiry,maturity,df_expiry,df_maturity
        type(hw_bond_option_result) :: out
        real(dp) :: x,y,nan,k,w,p
        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=hw_bond_option_result(nan,nan,qf_invalid)
        if (.not. valid(model) .or. (side/=qf_call .and. side/=qf_put)) return
        if (.not. all(ieee_is_finite([strike,expiry,maturity,df_expiry,df_maturity]))) return
        if (maturity<expiry .or. expiry<0 .or. maturity>1.e4_dp .or. strike<0 .or. strike>1.e40_dp) return
        if (min(df_expiry,df_maturity)<1.e-40_dp .or. max(df_expiry,df_maturity)>1.e40_dp) return
        if (expiry==0.0_dp .and. df_expiry/=1.0_dp) return
        if (expiry==maturity .and. df_expiry/=df_maturity) return
        call loadings(model,expiry,expiry,maturity,x,y)
        w=norm2([x,y])
        k=strike*df_expiry
        if (w==0 .or. k<1.e-100_dp) then
            p=max(0.0_dp,side*(df_maturity-k))
        else
            out%status=qf_outside_bounds
            if (w>32) return
            p=black_price(side,df_maturity,k,1.0_dp,w)
        end if
        out=hw_bond_option_result(p,w,qf_ok)
    end function g2_bond_option

    pure function exercise_equation(z,c) result(f)
        real(dp), intent(in) :: z,c(:)
        real(dp) :: f,y(size(c)/2),largest
        integer :: n
        n=size(y)
        y=c(:n)+c(n+1:)*z
        largest=maxval(y)
        f=largest+log(sum(exp(y-largest)))
    end function exercise_equation

    pure function conditional(x,beta,gamma,level,side) result(value)
        real(dp), intent(in) :: x,beta(:),gamma(:),level(:)
        integer, intent(in) :: side
        real(dp) :: value,ctx(2*size(level)),b(size(level)),z,flo,fhi
        logical :: ok
        integer :: n
        n=size(level)
        b=level+beta*x
        ctx(:n)=b
        ctx(n+1:)=gamma
        flo=exercise_equation(-14.0_dp,ctx)
        fhi=exercise_equation(14.0_dp,ctx)
        if (flo>=0) then
            value=0
            if (side==hw_receiver) value=sum(exp(b+gamma**2/2))-1
        else if (fhi<=0) then
            value=0
            if (side==hw_payer) value=1-sum(exp(b+gamma**2/2))
        else
            call brent(exercise_equation,ctx,-14.0_dp,14.0_dp,flo,fhi,z,ok)
            if (.not. ok) then
                value=ieee_value(0.0_dp,ieee_quiet_nan)
                return
            end if
            value=side*(0.5_dp*erfc(-side*z/root2)- &
                sum(exp(b+gamma**2/2)*0.5_dp*erfc(-side*(z-gamma)/root2)))
        end if
        value=max(0.0_dp,value)*norm*exp(-0.5_dp*x*x)
    end function conditional

    pure function integrate8(lo,hi,beta,gamma,level,side) result(v)
        real(dp), intent(in) :: lo,hi,beta(:),gamma(:),level(:)
        integer, intent(in) :: side
        real(dp) :: v,h,c
        real(dp), parameter :: node(4)=[.1834346424956498_dp,.5255324099163290_dp,.7966664774136267_dp,.9602898564975363_dp]
        real(dp), parameter :: weight(4)=[.3626837833783620_dp,.3137066458778873_dp,.2223810344533745_dp,.1012285362903763_dp]
        integer :: i
        h=(hi-lo)/2
        c=(hi+lo)/2
        v=0
        do i=1,4
            v=v+weight(i)*(conditional(c+h*node(i),beta,gamma,level,side)+conditional(c-h*node(i),beta,gamma,level,side))
        end do
        v=v*h
    end function integrate8

    pure recursive subroutine integrate(lo,hi,beta,gamma,level,side,base,tol,depth,v,err,ok)
        real(dp), intent(in) :: lo,hi,beta(:),gamma(:),level(:),base,tol
        integer, intent(in) :: side,depth
        real(dp), intent(out) :: v,err
        logical, intent(out) :: ok
        real(dp) :: mid,p,q,w1,w2,e1,e2
        logical :: a,b
        mid=(lo+hi)/2
        p=integrate8(lo,mid,beta,gamma,level,side)
        q=integrate8(mid,hi,beta,gamma,level,side)
        v=p+q
        err=abs(v-base)
        ok=ieee_is_finite(v)
        if (.not. ok) return
        if (err<=tol) return
        if (depth<=0) then
            ok=.false.
            return
        end if
        call integrate(lo,mid,beta,gamma,level,side,p,tol/2,depth-1,w1,e1,a)
        call integrate(mid,hi,beta,gamma,level,side,q,tol/2,depth-1,w2,e2,b)
        v=w1+w2
        err=e1+e2
        ok=a.and.b
    end subroutine integrate

    pure function g2_swaption(model,side,exercise,start,pay_times,df_start,df_pay,nominal,coupons) result(out)
        type(g2_short_rate), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: exercise,start,pay_times(:),df_start,df_pay(:),nominal,coupons(:)
        type(g2_swaption_result) :: out
        type(hw_swaption_result) :: hw
        type(hw_short_rate) :: equivalent
        real(dp), allocatable :: beta(:),gamma(:),level(:),amount(:)
        real(dp) :: nan,p,er,v,e,lo,hi,base,pv,price_unit,vol
        integer :: i,n,otm
        logical :: ok
        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=g2_swaption_result(nan,nan,nan,qf_invalid)
        n=size(pay_times)
        if (n<1 .or. n>512 .or. n/=size(df_pay) .or. n/=size(coupons)) return
        if (.not. valid(model) .or. (side/=hw_payer .and. side/=hw_receiver)) return
        if (.not. all(ieee_is_finite([exercise,start,pay_times,df_start,df_pay,nominal,coupons]))) return
        if (exercise<0 .or. start<exercise .or. pay_times(1)<=start) return
        if (any(pay_times(2:)<=pay_times(:n-1)) .or. pay_times(n)>1.e4_dp) return
        if (start==0 .and. df_start/=1) return
        if (df_start<1.e-20_dp .or. df_start>1.e20_dp .or. minval(df_pay)<1.e-20_dp .or. maxval(df_pay)>1.e20_dp) return
        if (nominal<1.e-12_dp .or. nominal>1.e12_dp .or. minval(coupons)<0 .or. maxval(coupons)>1.e12_dp) return
        if (exercise==0 .or. model%sigma==0 .or. model%eta==0 .or. model%a==model%b) then
            if (model%a==model%b) then
                vol=sqrt((model%sigma-model%eta)**2+2*(1+model%rho)*model%sigma*model%eta)
                equivalent=hw_short_rate(model%a,vol)
            else if (model%sigma==0) then
                equivalent=hw_short_rate(model%b,model%eta)
            else
                equivalent=hw_short_rate(model%a,model%sigma)
            end if
            hw=hw_jamshidian_swaption(equivalent,side,exercise,start,pay_times,df_start,df_pay,nominal,coupons)
            out=g2_swaption_result(hw%price,hw%payer_swap_pv,0.0_dp,hw%status)
            return
        end if

        allocate(beta(n),gamma(n),level(n),amount(n))
        call loadings(model,exercise,start,pay_times,beta,gamma)
        out%status=qf_outside_bounds
        if (maxval(beta**2+gamma**2)>9.0_dp) return
        if (maxval(gamma)==0) return
        amount=coupons
        amount(n)=amount(n)+nominal
        price_unit=nominal*df_start
        pv=price_unit-dot_product(amount,df_pay)
        level=-1.e100_dp
        do i=1,n
            if (amount(i)>0) level(i)=log(amount(i)/nominal)+log(df_pay(i)/df_start)-(beta(i)**2+gamma(i)**2)/2
        end do
        otm=merge(hw_payer,hw_receiver,pv<=0)
        p=0
        er=0
        do i=-12,11
            lo=real(i,dp)
            hi=lo+1
            base=integrate8(lo,hi,beta,gamma,level,otm)
            call integrate(lo,hi,beta,gamma,level,otm,base,5.e-14_dp,14,v,e,ok)
            if (.not. ok) then
                out%status=qf_no_convergence
                return
            end if
            p=p+v
            er=er+e
        end do
        out=g2_swaption_result(price_unit*p+max(0.0_dp,side*pv),pv,price_unit*er,qf_ok)
    end function g2_swaption
end module qf_g2_rates
