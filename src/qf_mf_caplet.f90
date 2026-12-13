! Contiguous caplet and co-terminal swaption specializations of QuantLib MarkovFunctional.
module qf_mf_caplet
    use qf_gaussian_grid, only: gaussian_linear
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_is_finite
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds,black_price
    implicit none
    private
    real(dp), parameter :: inv_root2=.70710678118654752440084436210485_dp
    integer, parameter :: max_knots=4096,max_components=64
    type, public :: mf_caplet_smile
        private
        integer :: status=qf_invalid
        real(dp) :: accrual=0,df=0,shift=0
        real(dp), allocatable :: rates(:),prob(:),stddev(:)
        logical :: smooth=.false.
    end type mf_caplet_smile
    type, public :: mf_swaption_smile
        private
        type(mf_caplet_smile) :: law
    end type mf_swaption_smile
    type, public :: mf_caplet_curve
        private
        integer :: status=qf_invalid
        real(dp) :: kappa=0,dx=0,zmin=0
        logical :: coterminal=.false.
        real(dp), allocatable :: times(:),discount(:),accrual(:),b(:,:),pay_weight(:,:)
    end type mf_caplet_curve
    public :: make_mf_caplet_curve,mf_curve_status,mf_curve_rate,mf_curve_bond,mf_curve_price,mf_curve_discount
    public :: make_mf_swaption_mixture,mf_swaption_smile_status,mf_swaption_market_price,make_mf_swaption_curve
    public :: mf_swaption_bermudan_price
    public :: fit_mf_caplet_calls,make_mf_caplet_mixture,mf_caplet_status
    public :: mf_caplet_rate,mf_caplet_bond,mf_caplet_price,mf_caplet_digital
contains
    pure elemental real(dp) function nan()
        nan=ieee_value(0._dp,ieee_quiet_nan)
    end function nan

    pure elemental logical function valid_scale(forward,accrual,df) result(ok)
        real(dp), intent(in) :: forward,accrual,df
        ok=.false.
        if (.not.all(ieee_is_finite([forward,accrual,df]))) return
        if (abs(forward)>100.or.accrual<1.e-8_dp.or.accrual>100.or.df<1.e-10_dp.or.df>1.e10_dp) return
        ok=1+accrual*forward>1.e-10_dp
    end function valid_scale

    pure elemental integer function mf_caplet_status(model) result(status)
        type(mf_caplet_smile), intent(in) :: model
        status=model%status
    end function mf_caplet_status

    ! Finite-support call interpolation: each slope drop is an atom.
    ! Inputs are PVs per unit notional. The two supplied endpoints close
    ! the curve to intrinsic value and to zero, respectively.
    pure function fit_mf_caplet_calls(forward,accrual,df,lower,upper,strikes,calls) result(model)
        real(dp), intent(in) :: forward,accrual,df,lower,upper,strikes(:),calls(:)
        type(mf_caplet_smile) :: model
        real(dp) :: x(size(strikes)+2),c(size(strikes)+2),tail(size(strikes)+1),mass(size(strikes)+2)
        real(dp), parameter :: tol=128*epsilon(1._dp)
        integer :: n
        n=size(strikes)
        if (n<1.or.n>max_knots.or.size(calls)/=n) return
        if (.not.valid_scale(forward,accrual,df)) return
        if (.not.all(ieee_is_finite([lower,upper,strikes,calls]))) return
        if (maxval(abs([lower,upper,strikes]))>100) return
        if (1+accrual*lower<=1.e-10_dp.or.forward<lower.or.forward>upper) return
        x=[lower,strikes,upper]
        if (any(x(2:)-x(:n+1)<1.e-10_dp)) return
        model%status=qf_outside_bounds
        if (any(calls<0).or.any(calls>accrual*df*(forward-lower))) return
        c=[forward-lower,calls/(accrual*df),0._dp]
        tail=(c(:n+1)-c(2:))/(x(2:)-x(:n+1))
        mass=[1-tail(1),tail(:n)-tail(2:),tail(n+1)]
        if (any(mass < -tol)) return
        mass=max(0._dp,mass)
        mass=mass/sum(mass)
        model%rates=x
        model%prob=mass
        model%accrual=accrual
        model%df=df
        model%status=qf_ok
    end function fit_mf_caplet_calls

    ! A smooth market smile specified as a mixture of shifted Black laws.
    ! Component forward means and weights must preserve the supplied forward.
    pure function make_mf_caplet_mixture(forward,accrual,df,shift,weights,forwards,stddev) result(model)
        real(dp), intent(in) :: forward,accrual,df,shift,weights(:),forwards(:),stddev(:)
        type(mf_caplet_smile) :: model
        if (.not.valid_scale(forward,accrual,df).or..not.ieee_is_finite(shift)) return
        if (abs(shift)>100) return
        if (1-accrual*shift<=1.e-10_dp) return
        model=make_mixture(forward,accrual,df,shift,weights,forwards,stddev)
    end function make_mf_caplet_mixture

    ! For swaptions the multiplier is the discounted fixed-leg annuity, not
    ! a single accrual times a payment discount. Positivity of the deflator
    ! is checked at each calibration step using the actual co-terminal annuity.
    pure function make_mf_swaption_mixture(forward,annuity,shift,weights,forwards,stddev) result(model)
        real(dp), intent(in) :: forward,annuity,shift,weights(:),forwards(:),stddev(:)
        type(mf_swaption_smile) :: model
        if (.not.all(ieee_is_finite([forward,annuity]))) return
        if (abs(forward)>100.or.annuity<1.e-10_dp.or.annuity>1.e10_dp) return
        model%law=make_mixture(forward,1._dp,annuity,shift,weights,forwards,stddev)
    end function make_mf_swaption_mixture

    pure elemental integer function mf_swaption_smile_status(model) result(status)
        type(mf_swaption_smile), intent(in) :: model
        status=model%law%status
    end function mf_swaption_smile_status

    pure elemental real(dp) function mf_swaption_market_price(model,side,strike) result(p)
        type(mf_swaption_smile), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: strike
        p=mf_caplet_price(model%law,side,strike)
    end function mf_swaption_market_price

    pure function make_mixture(forward,accrual,df,shift,weights,forwards,stddev) result(model)
        real(dp), intent(in) :: forward,accrual,df,shift,weights(:),forwards(:),stddev(:)
        type(mf_caplet_smile) :: model
        real(dp) :: total
        integer :: n
        n=size(weights)
        if (n<1.or.n>max_components.or.size(forwards)/=n.or.size(stddev)/=n) return
        if (.not.all(ieee_is_finite([shift,weights,forwards,stddev]))) return
        if (abs(shift)>100.or.any(abs(forwards)>100)) return
        if (any(forwards+shift<1.e-10_dp).or.any(weights<=0).or.any(weights>1)) return
        if (any(stddev<1.e-8_dp).or.any(stddev>3)) return
        total=sum(weights)
        if (abs(total-1)>1.e-12_dp.or.abs(dot_product(weights,forwards)/total-forward)>1.e-12_dp) return
        model%accrual=accrual
        model%df=df
        model%shift=shift
        model%rates=forwards
        model%prob=weights/total
        model%stddev=stddev
        model%smooth=.true.
        model%status=qf_ok
    end function make_mixture

    pure elemental real(dp) function mf_caplet_price(model,side,strike) result(p)
        type(mf_caplet_smile), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: strike
        real(dp) :: k
        p=nan()
        if (model%status/=qf_ok.or.(side/=qf_call.and.side/=qf_put).or..not.ieee_is_finite(strike)) return
        if (abs(strike)>100) return
        if (model%smooth) then
            k=strike+model%shift
            if (k>0) then
                p=dot_product(model%prob,black_price(side,model%rates+model%shift,k,1._dp,model%stddev))
            else
                p=merge(dot_product(model%prob,model%rates)-strike,0._dp,side==qf_call)
            end if
        else
            p=dot_product(model%prob,max(0._dp,side*(model%rates-strike)))
        end if
        p=p*model%accrual*model%df
    end function mf_caplet_price

    ! Undiscounted probability for a strict inequality, not a cash PV.
    pure elemental real(dp) function mf_caplet_digital(model,side,strike) result(p)
        type(mf_caplet_smile), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: strike
        real(dp) :: k
        p=nan()
        if (model%status/=qf_ok.or.(side/=qf_call.and.side/=qf_put).or..not.ieee_is_finite(strike)) return
        if (abs(strike)>100) return
        if (model%smooth) then
            k=strike+model%shift
            if (k<=0) then
                p=merge(1._dp,0._dp,side==qf_call)
            else
                p=mixture_tail(model,side,log(k))
            end if
        else
            p=sum(model%prob,mask=side*(model%rates-strike)>0)
        end if
    end function mf_caplet_digital

    pure real(dp) function mixture_tail(model,side,log_k) result(p)
        type(mf_caplet_smile), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: log_k
        real(dp) :: z(size(model%rates))
        z=(log_k-log(model%rates+model%shift))/model%stddev+.5_dp*model%stddev
        p=.5_dp*dot_product(model%prob,erfc(side*z*inv_root2))
    end function mixture_tail

    ! At the last reset, the caplet payment bond is the numeraire, so
    ! matching digital PVs reduces to matching the Gaussian tail.
    pure elemental real(dp) function mf_caplet_rate(model,z) result(rate)
        type(mf_caplet_smile), intent(in) :: model
        real(dp), intent(in) :: z
        real(dp) :: p
        integer :: side
        rate=nan()
        if (model%status/=qf_ok.or..not.ieee_is_finite(z)) return
        if (abs(z)>12) return
        side=merge(qf_call,qf_put,z>=0)
        p=.5_dp*erfc(abs(z)*inv_root2)
        rate=rate_from_tail(model,side,p,abs(z))
    end function mf_caplet_rate

    pure real(dp) function rate_from_tail(model,side,p,z_scale) result(rate)
        type(mf_caplet_smile), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: p,z_scale
        real(dp) :: c,lo,hi,mid,v,center(size(model%rates))
        integer :: i
        if (.not.model%smooth) then
            c=0
            if (side==qf_call) then
                do i=size(model%rates),1,-1
                    c=c+model%prob(i)
                    if (c>p) exit
                end do
            else
                do i=1,size(model%rates)
                    c=c+model%prob(i)
                    if (c>=p) exit
                end do
            end if
            rate=model%rates(i)
            return
        end if
        center=log(model%rates+model%shift)-.5_dp*model%stddev**2
        lo=minval(center-model%stddev*(z_scale+5))
        hi=maxval(center+model%stddev*(z_scale+5))
        do i=1,75
            mid=lo+(hi-lo)/2
            v=mixture_tail(model,side,mid)
            if (side*(v-p)>0) then
                lo=mid
            else
                hi=mid
            end if
            if (hi-lo<4.e-15_dp) exit
        end do
        rate=exp(lo+(hi-lo)/2)-model%shift
    end function rate_from_tail

    pure elemental real(dp) function mf_caplet_bond(model,z) result(bond)
        type(mf_caplet_smile), intent(in) :: model
        real(dp), intent(in) :: z
        real(dp) :: rate
        rate=mf_caplet_rate(model,z)
        bond=nan()
        if (ieee_is_finite(rate)) bond=1/(1+model%accrual*rate)
    end function mf_caplet_bond
    pure elemental integer function mf_curve_status(model) result(status)
        type(mf_caplet_curve), intent(in) :: model
        status=model%status
    end function mf_curve_status

    pure elemental real(dp) function stdnormal_cdf(z) result(v)
        real(dp), intent(in) :: z
        v=.5_dp*erfc(-z*inv_root2)
    end function stdnormal_cdf

    ! Unconditional standard-normal integral of a line through endpoints.
    pure real(dp) function normal_segment(lo,hi,y0,y1) result(v)
        real(dp), intent(in) :: lo,hi,y0,y1
        real(dp), parameter :: inv_root2pi=.398942280401432677939946059934_dp
        real(dp) :: mass,m
        if (hi<=lo) then
            v=0
            return
        end if
        if (lo>=0) then
            mass=stdnormal_cdf(-lo)-stdnormal_cdf(-hi)
        else
            mass=stdnormal_cdf(hi)-stdnormal_cdf(lo)
        end if
        m=(inv_root2pi*(exp(-.5_dp*lo*lo)-exp(-.5_dp*hi*hi))-lo*mass)/(hi-lo)
        m=min(mass,max(0._dp,m))
        v=(mass-m)*y0+m*y1
    end function normal_segment

    ! State standardized separately at each date. A common constant OU
    ! volatility cancels in the transition once smiles set marginal scales.
    pure real(dp) function state_scale2(k,t) result(v)
        real(dp), intent(in) :: k,t
        real(dp) :: x
        x=2*k*t
        if (x<1.e-4_dp) then
            v=t*(1-x*(.5_dp-x*(1._dp/6-x/24)))
        else
            v=(1-exp(-x))/(2*k)
        end if
    end function state_scale2

    pure subroutine mf_transition(k,t,u,rho,sd)
        real(dp), intent(in) :: k,t,u
        real(dp), intent(out) :: rho,sd
        real(dp) :: v
        v=state_scale2(k,u)
        rho=min(1._dp,exp(-k*(u-t))*sqrt(state_scale2(k,t)/v))
        sd=min(1._dp,sqrt(state_scale2(k,u-t)/v))
    end subroutine mf_transition

    ! At expiry i, rollback the next reciprocal numeraire under the
    ! terminal measure. Weight the marginal digital by that payment bond
    ! before inverting the caplet smile and rebuilding today's numeraire.
    pure function make_mf_caplet_curve(times,smiles,kappa,grid_points) result(model)
        real(dp), intent(in) :: times(:),kappa
        type(mf_caplet_smile), intent(in) :: smiles(:)
        integer, intent(in), optional :: grid_points
        type(mf_caplet_curve) :: model
        real(dp) :: start,forward
        integer :: i,n,m
        n=size(smiles)
        if (n<1.or.n>24.or.size(times)/=n+1) return
        if (.not.all(ieee_is_finite([times,kappa]))) return
        if (times(1)<=0.or.times(n+1)>100.or.kappa<0.or.kappa>5) return
        if (any(times(2:)-times(:n)<1.e-7_dp)) return
        if (any(smiles%status/=qf_ok).or..not.all(smiles%smooth)) return
        m=1601
        if (present(grid_points)) m=grid_points
        if (m<201.or.m>4001.or.mod(m,2)==0) return

        allocate(model%times(n+1),model%discount(n+1),model%accrual(n),model%b(m,n+1),model%pay_weight(m,n))
        do i=1,n
            forward=dot_product(smiles(i)%prob,smiles(i)%rates)
            start=smiles(i)%df*(1+smiles(i)%accrual*forward)
            if (i>1) then
                if (abs(start-model%discount(i))>2.e-12_dp*model%discount(i)) return
            else
                model%discount(1)=start
            end if
            model%discount(i+1)=smiles(i)%df
            model%accrual(i)=smiles(i)%accrual
        end do
        model%times=times
        model%kappa=kappa
        call calibrate_curve(model,smiles,m)
    end function make_mf_caplet_curve

    pure function make_mf_swaption_curve(times,discount,accrual,smiles,kappa,grid_points) result(model)
        real(dp), intent(in) :: times(:),discount(:),accrual(:),kappa
        type(mf_swaption_smile), intent(in) :: smiles(:)
        integer, intent(in), optional :: grid_points
        type(mf_caplet_curve) :: model
        type(mf_caplet_smile), allocatable :: laws(:)
        real(dp) :: annuity,forward
        integer :: i,m,n
        n=size(smiles)
        if (n<1.or.n>24.or.size(times)/=n+1.or.size(discount)/=n+1.or.size(accrual)/=n) return
        if (.not.all(ieee_is_finite([times,discount,accrual,kappa]))) return
        if (times(1)<=0.or.times(n+1)>100.or.kappa<0.or.kappa>5) return
        if (any(times(2:)-times(:n)<1.e-7_dp)) return
        if (any(discount<1.e-10_dp).or.any(discount>1.e10_dp)) return
        if (any(accrual<1.e-8_dp).or.any(accrual>100)) return
        if (any(smiles%law%status/=qf_ok)) return
        m=1601
        if (present(grid_points)) m=grid_points
        if (m<201.or.m>4001.or.mod(m,2)==0) return
        do i=1,n
            annuity=dot_product(accrual(i:),discount(i+1:))
            forward=(discount(i)-discount(n+1))/annuity
            if (abs(annuity-smiles(i)%law%df)>2.e-12_dp*annuity) return
            if (abs(forward-dot_product(smiles(i)%law%prob,smiles(i)%law%rates))>2.e-12_dp) return
        end do
        model%times=times
        model%discount=discount
        model%accrual=accrual
        model%kappa=kappa
        model%coterminal=.true.
        allocate(model%b(m,n+1),model%pay_weight(m,n))
        allocate(laws(n))
        do i=1,n
            laws(i)=smiles(i)%law
        end do
        call calibrate_curve(model,laws,m)
    end function make_mf_swaption_curve

    pure subroutine calibrate_curve(model,smiles,m)
        type(mf_caplet_curve), intent(inout) :: model
        type(mf_caplet_smile), intent(in) :: smiles(:)
        integer, intent(in) :: m
        real(dp) :: z(m),left(m),right(m),cell(m-1),w(m)
        real(dp) :: x0,dx,expected,actual,rho,sd,p,rate,zscale,kappa
        integer :: i,j,k,n,side
        n=size(smiles)
        kappa=model%kappa
        x0=-9
        dx=-2*x0/(m-1)
        model%zmin=x0
        model%dx=dx
        z=[(dx*(j-(m+1)/2),j=1,m)]
        model%b(:,n+1)=1
        model%status=qf_outside_bounds
        do i=n,1,-1
            if (model%coterminal) then
                w=model%accrual(n)
                do k=i+1,n
                    call mf_transition(kappa,model%times(i),model%times(k),rho,sd)
                    do j=1,m
                        w(j)=w(j)+model%accrual(k-1)*gaussian_linear(model%b(:,k),x0,dx,rho*z(j),sd)
                    end do
                end do
                expected=dot_product(model%accrual(i:),model%discount(i+1:))/model%discount(n+1)
            else if (i==n) then
                w=1
                expected=1
            else
                call mf_transition(kappa,model%times(i),model%times(i+1),rho,sd)
                do j=1,m
                    w(j)=gaussian_linear(model%b(:,i+1),x0,dx,rho*z(j),sd)
                end do
                expected=model%discount(i+1)/model%discount(n+1)
            end if
            if (any(w<=0).or..not.all(ieee_is_finite(w))) return
            left(1)=w(1)*stdnormal_cdf(z(1))
            right(m)=w(m)*stdnormal_cdf(-z(m))
            do j=1,m-1
                cell(j)=normal_segment(z(j),z(j+1),w(j),w(j+1))
                left(j+1)=left(j)+cell(j)
            end do
            do j=m-1,1,-1
                right(j)=right(j+1)+cell(j)
            end do
            actual=left(m)+right(m)
            if (abs(actual-expected)>.002_dp*expected) return
            model%pay_weight(:,i)=w
            do j=1,m
                if (i==n) then
                    rate=mf_caplet_rate(smiles(i),z(j))
                else
                    side=merge(qf_call,qf_put,right(j)<=left(j))
                    p=merge(right(j),left(j),side==qf_call)/actual
                    zscale=max(abs(z(j)),sqrt(max(0._dp,-2*log(p))))
                    rate=rate_from_tail(smiles(i),side,p,zscale)
                end if
                if (model%coterminal) then
                    model%b(j,i)=1+w(j)*rate
                else
                    model%b(j,i)=w(j)*(1+smiles(i)%accrual*rate)
                end if
            end do
            if (any(model%b(:,i)<=0).or..not.all(ieee_is_finite(model%b(:,i)))) return
            actual=gaussian_linear(model%b(:,i),x0,dx,0._dp,1._dp)
            expected=model%discount(i)/model%discount(n+1)
            if (abs(actual-expected)>.002_dp*expected) return
        end do
        model%status=qf_ok
    end subroutine calibrate_curve

    pure logical function curve_state_ok(model,index,z) result(ok)
        type(mf_caplet_curve), intent(in) :: model
        integer, intent(in) :: index
        real(dp), intent(in) :: z
        ok=.false.
        if (model%status/=qf_ok.or..not.ieee_is_finite(z)) return
        ok=index>=1.and.index<=size(model%times).and.abs(z)<=-model%zmin
    end function curve_state_ok

    pure elemental real(dp) function mf_curve_rate(model,index,z) result(r)
        type(mf_caplet_curve), intent(in) :: model
        integer, intent(in) :: index
        real(dp), intent(in) :: z
        real(dp) :: b,p
        r=nan()
        if (.not.curve_state_ok(model,index,z)) return
        if (index>=size(model%times)) return
        b=gaussian_linear(model%b(:,index),model%zmin,model%dx,z,0._dp)
        p=gaussian_linear(model%pay_weight(:,index),model%zmin,model%dx,z,0._dp)
        if (model%coterminal) then
            r=(b-1)/p
        else
            r=(b/p-1)/model%accrual(index)
        end if
    end function mf_curve_rate

    pure elemental real(dp) function mf_curve_bond(model,index,maturity,z) result(bond)
        type(mf_caplet_curve), intent(in) :: model
        integer, intent(in) :: index,maturity
        real(dp), intent(in) :: z
        real(dp) :: rho,sd,den,num
        bond=nan()
        if (.not.curve_state_ok(model,index,z)) return
        if (maturity<index.or.maturity>size(model%times)) return
        if (maturity==index) then
            bond=1
            return
        end if
        den=gaussian_linear(model%b(:,index),model%zmin,model%dx,z,0._dp)
        if (maturity==index+1.and..not.model%coterminal) then
            num=gaussian_linear(model%pay_weight(:,index),model%zmin,model%dx,z,0._dp)
        else if (maturity==size(model%times)) then
            num=1
        else
            call mf_transition(model%kappa,model%times(index),model%times(maturity),rho,sd)
            num=gaussian_linear(model%b(:,maturity),model%zmin,model%dx,rho*z,sd)
        end if
        bond=num/den
    end function mf_curve_bond

    ! Market discount factor and (optionally) the independently recovered
    ! factor from the simulated deflator on the state grid.
    pure real(dp) function mf_curve_discount(model,index,implied) result(d)
        type(mf_caplet_curve), intent(in) :: model
        integer, intent(in) :: index
        logical, intent(in), optional :: implied
        d=nan()
        if (.not.curve_state_ok(model,index,0._dp)) return
        d=model%discount(index)
        if (present(implied)) then
            if (implied) d=model%discount(size(model%times))* &
                gaussian_linear(model%b(:,index),model%zmin,model%dx,0._dp,1._dp)
        end if
    end function mf_curve_discount

    ! Exercise payoff deflated to terminal units is a positive part of
    ! a piecewise linear difference. Split intervals at payoff crossings.
    pure real(dp) function mf_curve_price(model,index,side,strike) result(p)
        type(mf_caplet_curve), intent(in) :: model
        integer, intent(in) :: index,side
        real(dp), intent(in) :: strike
        real(dp) :: x,y,v,w,root,k,base
        integer :: j,m
        p=nan()
        if (.not.curve_state_ok(model,index,0._dp).or..not.ieee_is_finite(strike)) return
        if (index>size(model%accrual).or.abs(strike)>100.or.(side/=qf_call.and.side/=qf_put)) return
        m=size(model%b,1)
        k=1+model%accrual(index)*strike
        base=0
        if (model%coterminal) then
            k=strike
            base=1
        end if
        x=model%zmin
        v=side*((model%b(1,index)-base)-k*model%pay_weight(1,index))
        p=max(0._dp,v)*stdnormal_cdf(x)
        do j=1,m-1
            y=model%zmin+j*model%dx
            w=side*((model%b(j+1,index)-base)-k*model%pay_weight(j+1,index))
            if (min(v,w)>=0) then
                p=p+normal_segment(x,y,v,w)
            else if (max(v,w)>0) then
                root=x+model%dx*abs(v)/(abs(v)+abs(w))
                if (v>0) then
                    p=p+normal_segment(x,root,v,0._dp)
                else
                    p=p+normal_segment(root,y,0._dp,w)
                end if
            end if
            v=w
            x=y
        end do
        p=(p+max(0._dp,v)*stdnormal_cdf(-x))*model%discount(size(model%times))
    end function mf_curve_price
    ! Enter the remaining co-terminal swap at any selected reset.
    ! Compare immediate exercise and continuation in terminal bond units.
    pure real(dp) function mf_swaption_bermudan_price(model,exercise,side,strike) result(p)
        type(mf_caplet_curve), intent(in) :: model
        integer, intent(in) :: exercise(:),side
        real(dp), intent(in) :: strike
        real(dp), allocatable :: v(:),next(:)
        real(dp) :: rho,sd,z,x0,dx
        integer :: i,j,k,m,n,last
        p=nan()
        if (model%status/=qf_ok.or..not.model%coterminal.or..not.ieee_is_finite(strike)) return
        if (abs(strike)>100.or.(side/=qf_call.and.side/=qf_put)) return
        n=size(exercise)
        if (n<1.or.n>size(model%accrual)) return
        if (any(exercise<1).or.any(exercise>size(model%accrual))) return
        if (any(exercise(2:)<=exercise(:n-1))) return
        if (n==1) then
            p=mf_curve_price(model,exercise(1),side,strike)
            return
        end if
        m=size(model%b,1)
        allocate(v(m),next(m))
        x0=model%zmin
        dx=model%dx
        last=exercise(n)
        v=max(0._dp,side*((model%b(:,last)-1)-strike*model%pay_weight(:,last)))
        do k=n-1,1,-1
            i=exercise(k)
            call mf_transition(model%kappa,model%times(i),model%times(last),rho,sd)
            do j=1,m
                z=x0+dx*(j-1)
                next(j)=gaussian_linear(v,x0,dx,rho*z,sd)
            end do
            v=max(next,side*((model%b(:,i)-1)-strike*model%pay_weight(:,i)))
            last=i
        end do
        p=model%discount(size(model%times))*gaussian_linear(v,x0,dx,0._dp,1._dp)
    end function mf_swaption_bermudan_price
end module qf_mf_caplet
