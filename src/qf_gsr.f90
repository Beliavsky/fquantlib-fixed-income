! QuantLib 1.44 Gsr adaptation; European cash-flow integration under the expiry forward measure.
module qf_gsr
    use qf_gaussian_grid, only: gaussian_linear
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_hw_swaption, only: gsr_payer=>hw_payer,gsr_receiver=>hw_receiver
    implicit none
    private
    integer, parameter :: max_steps=256,max_pay=512
    real(dp), parameter :: max_time=200._dp,inv_root2=.70710678118654752440084436210485_dp
    type, public :: gsr_model
        private
        real(dp), allocatable :: knots(:),kappa(:),sigma(:)
    end type gsr_model
    type, public :: gsr_swaption_result
        real(dp) :: price,payer_swap_pv,expiry_variance,expiry_boundary
        logical :: has_boundary
        integer :: status
    end type gsr_swaption_result
    type, public :: gsr_calibration_quote
        integer :: side=gsr_payer
        real(dp) :: exercise=0, start=0, df_start=0, nominal=0, premium=0
        real(dp), allocatable :: pay_times(:),df_pay(:),coupons(:)
    end type gsr_calibration_quote
    type, public :: gsr_calibration_result
        type(gsr_model) :: model
        real(dp), allocatable :: sigma(:),fitted(:),floor(:),ceiling(:),residual(:)
        integer :: status=qf_invalid, fitted_count=0, failed_quote=0
    end type gsr_calibration_result
    type, public :: gsr_bermudan_result
        real(dp) :: price,last_exercise_only,early_exercise_premium
        integer :: status
    end type gsr_bermudan_result
    type, public :: gsr_term_coupon
        real(dp) :: index_start=0, index_end=0, payment=0
        real(dp) :: projection_start=0, projection_end=0, df_payment=0
        real(dp) :: index_accrual=0, payment_accrual=0, spread=0
    end type gsr_term_coupon
    type, public :: gsr_dual_calibration_quote
        integer :: side=gsr_payer
        real(dp) :: exercise=0,nominal=0,premium=0
        real(dp), allocatable :: pay_fixed(:),df_fixed(:),fixed_cash(:)
        type(gsr_term_coupon), allocatable :: floating(:)
    end type gsr_dual_calibration_quote
    public :: calibrate_gsr_dual_volatilities
    public :: gsr_dual_curve_swaption,gsr_bermudan_swaption,calibrate_gsr_volatilities
    public :: gsr_payer,gsr_receiver,make_gsr_model,gsr_loading,gsr_variance,gsr_terminal_state_mean,gsr_swaption
contains
    pure elemental real(dp) function nan()
        nan=ieee_value(0._dp,ieee_quiet_nan)
    end function nan

    pure function make_gsr_model(knots,kappa,sigma) result(model)
        real(dp), intent(in) :: knots(:),kappa(:),sigma(:)
        type(gsr_model) :: model
        integer :: n
        n=size(knots)
        if (n>max_steps.or.size(kappa)/=n+1.or.size(sigma)/=n+1) return
        if (.not.all(ieee_is_finite(knots)).or..not.all(ieee_is_finite(kappa)).or..not.all(ieee_is_finite(sigma))) return
        if (any(knots<=0).or.any(knots>max_time)) return
        if (n>1) then
            if (any(knots(2:)<=knots(:n-1))) return
        end if
        if (any(kappa<0).or.any(kappa>10).or.any(sigma<0).or.any(sigma>2)) return
        model=gsr_model(knots,kappa,sigma)
    end function make_gsr_model

    ! Integral of exp(-a*s) for s in [0,h], including a=0.
    pure elemental real(dp) function decay_integral(a,h) result(v)
        real(dp), intent(in) :: a,h
        real(dp) :: x
        x=a*h
        if (x<1.e-4_dp) then
            v=h*(1-x*(.5_dp-x*(1._dp/6-x*(1._dp/24-x/120))))
        else
            v=(1-exp(-x))/a
        end if
    end function decay_integral

    pure elemental real(dp) function gsr_variance(model,t) result(v)
        type(gsr_model), intent(in) :: model
        real(dp), intent(in) :: t
        real(dp) :: left,right,h,a
        integer :: i,n
        v=nan()
        if (.not.allocated(model%knots).or..not.ieee_is_finite(t)) return
        if (t<0.or.t>max_time) return
        v=0
        left=0
        n=size(model%knots)
        do i=1,n+1
            right=t
            if (i<=n) right=min(t,model%knots(i))
            h=right-left
            a=2*model%kappa(i)
            v=v*exp(-a*h)+model%sigma(i)**2*decay_integral(a,h)
            if (right>=t) exit
            left=right
        end do
    end function gsr_variance

    pure elemental real(dp) function gsr_loading(model,t,maturity) result(g)
        type(gsr_model), intent(in) :: model
        real(dp), intent(in) :: t,maturity
        real(dp) :: left,right,h,a,decay
        integer :: i,n
        g=nan()
        if (.not.allocated(model%knots).or..not.all(ieee_is_finite([t,maturity]))) return
        if (t<0.or.maturity<t.or.maturity>max_time) return
        n=size(model%knots)
        i=1+count(model%knots<=t)
        g=0
        decay=1
        left=t
        do while (i<=n+1)
            right=maturity
            if (i<=n) right=min(maturity,model%knots(i))
            h=right-left
            a=model%kappa(i)
            g=g+decay*decay_integral(a,h)
            if (right>=maturity) exit
            decay=decay*exp(-a*h)
            left=right
            i=i+1
        end do
    end function gsr_loading

    ! Centering convention matches the model bond formula using D(T)/D(t).
    pure elemental real(dp) function gsr_terminal_state_mean(model,t,horizon) result(mu)
        type(gsr_model), intent(in) :: model
        real(dp), intent(in) :: t,horizon
        real(dp) :: v,g
        mu=nan()
        g=gsr_loading(model,t,horizon)
        v=gsr_variance(model,t)
        if (.not.all(ieee_is_finite([v,g]))) return
        mu=-v*g
    end function gsr_terminal_state_mean

    ! Sign of the payer exercise value, scaled by the largest exponential.
    pure real(dp) function exercise_value(z,weight,b) result(v)
        real(dp), intent(in) :: z,weight(:),b(:)
        real(dp) :: a(size(b))
        a=-b*z-.5_dp*b*b
        v=dot_product(weight,exp(a-maxval(a)))
    end function exercise_value

    ! Single-curve physical exercise; the fully forecast floating leg telescopes.
    pure function gsr_swaption(model,side,exercise,start,pay_times,df_start,df_pay,nominal,coupons) result(out)
        type(gsr_model), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: exercise,start,pay_times(:),df_start,df_pay(:),nominal,coupons(:)
        type(gsr_swaption_result) :: out
        real(dp) :: weighted(size(pay_times)+1),b(size(pay_times)+1)
        real(dp) :: variance,pv,payer,receiver,lo,hi,mid,sigma,root_payoff
        integer :: n,i
        logical :: negative_seen
        out=gsr_swaption_result(nan(),nan(),nan(),nan(),.false.,qf_invalid)
        n=size(pay_times)
        if (n<1.or.n>max_pay.or.size(df_pay)/=n.or.size(coupons)/=n) return
        if (side/=gsr_payer.and.side/=gsr_receiver) return
        if (.not.all(ieee_is_finite([exercise,start,pay_times,df_start,df_pay,nominal,coupons]))) return
        if (exercise<0.or.start<exercise.or.pay_times(1)<=start.or.pay_times(n)>max_time) return
        if (any(pay_times(2:)<=pay_times(:n-1))) return
        if (df_start<1.e-20_dp.or.df_start>1.e20_dp.or.any(df_pay<1.e-20_dp).or.any(df_pay>1.e20_dp)) return
        if (start==0.and.df_start/=1) return
        if (nominal<1.e-12_dp.or.nominal>1.e12_dp.or.any(abs(coupons)>1.e12_dp)) return
        variance=gsr_variance(model,exercise)
        if (.not.ieee_is_finite(variance)) return
        out%expiry_variance=variance
        weighted(1)=nominal*df_start
        weighted(2:)=-coupons*df_pay
        weighted(n+1)=weighted(n+1)-nominal*df_pay(n)
        negative_seen=.false.
        if (variance>0) then
            ! The exact single-root integration also permits negative fixed coupons
            ! provided payer cashflows change sign at most once (positive to negative).
            do i=2,n+1
                if (negative_seen.and.weighted(i)>0) return
                if (weighted(i)<0) negative_seen=.true.
            end do
        end if
        pv=sum(weighted)
        out%payer_swap_pv=pv
        out%status=qf_ok
        out%price=max(0._dp,side*pv)
        if (variance==0.or..not.negative_seen) return
        sigma=sqrt(variance)
        b(1)=sigma*gsr_loading(model,exercise,start)
        b(2:)=sigma*gsr_loading(model,exercise,pay_times)
        if (maxval(b)>16) then
            out%status=qf_outside_bounds
            out%price=nan()
            return
        end if

        ! Under the expiry-forward measure, each normalized bond is an
        ! exponential tilt of a standard normal. All relevant tilted means
        ! are within this interval by at least 14 standard deviations.
        lo=-maxval(b)-14
        hi=14
        if (exercise_value(lo,weighted,b)>=0.or.exercise_value(hi,weighted,b)<=0) return
        do i=1,90
            mid=lo+(hi-lo)/2
            root_payoff=exercise_value(mid,weighted,b)
            if (root_payoff>0) then
                hi=mid
            else
                lo=mid
            end if
            if (abs(hi-lo)<4.e-14_dp) exit
        end do
        out%expiry_boundary=lo+(hi-lo)/2
        out%has_boundary=.true.
        if (pv>=0) then
            receiver=max(0._dp,-.5_dp*dot_product(weighted,erfc(-(out%expiry_boundary+b)*inv_root2)))
            payer=receiver+pv
        else
            payer=max(0._dp,.5_dp*dot_product(weighted,erfc((out%expiry_boundary+b)*inv_root2)))
            receiver=payer-pv
        end if
        out%price=merge(payer,receiver,side==gsr_payer)
    end function gsr_swaption
    pure function quote_price(model,q) result(p)
        type(gsr_model), intent(in) :: model
        type(gsr_calibration_quote), intent(in) :: q
        type(gsr_swaption_result) :: p
        p=gsr_swaption(model,q%side,q%exercise,q%start,q%pay_times,q%df_start,q%df_pay,q%nominal,q%coupons)
    end function quote_price

    pure function calibrate_gsr_volatilities(kappa_knots,kappa,quotes,sigma_max) result(out)
        real(dp), intent(in) :: kappa_knots(:),kappa(:)
        type(gsr_calibration_quote), intent(in) :: quotes(:)
        real(dp), intent(in), optional :: sigma_max
        type(gsr_calibration_result) :: out
        out=calibrate_gsr_core(kappa_knots,kappa,quotes%exercise,quotes%premium,sigma_max,single=quotes)
    end function calibrate_gsr_volatilities

    pure function calibrate_gsr_dual_volatilities(kappa_knots,kappa,quotes,sigma_max,grid_points) result(out)
        real(dp), intent(in) :: kappa_knots(:),kappa(:)
        type(gsr_dual_calibration_quote), intent(in) :: quotes(:)
        real(dp), intent(in), optional :: sigma_max
        integer, intent(in), optional :: grid_points
        type(gsr_calibration_result) :: out
        integer :: points
        points=4801
        if (present(grid_points)) points=grid_points
        if (points<101.or.points>8001.or.mod(points,2)==0) return
        out=calibrate_gsr_core(kappa_knots,kappa,quotes%exercise,quotes%premium,sigma_max,dual=quotes,grid_points=points)
    end function calibrate_gsr_dual_volatilities

    pure function calibration_price(model,i,single,dual,grid_points) result(p)
        type(gsr_model), intent(in) :: model
        integer, intent(in) :: i
        type(gsr_calibration_quote), intent(in), optional :: single(:)
        type(gsr_dual_calibration_quote), intent(in), optional :: dual(:)
        integer, intent(in), optional :: grid_points
        type(gsr_swaption_result) :: p
        type(gsr_bermudan_result) :: price
        if (present(single)) then
            p=quote_price(model,single(i))
        else
            associate(q=>dual(i))
                price=gsr_dual_curve_swaption(model,q%side,[q%exercise],[1],[1],q%pay_fixed,q%df_fixed, &
                                             q%fixed_cash,q%nominal,q%floating,grid_points)
                ! Use nominal as the scale for roundoff in the sum of cashflows.
                p=gsr_swaption_result(price%price,q%nominal,gsr_variance(model,q%exercise),nan(),.false.,price%status)
            end associate
        end if
    end function calibration_price

    ! One independent volatility per expiry. Merge volatility and reversion
    ! knot dates only for the model representation; neither grid is resampled.
    pure function calibrate_gsr_core(kappa_knots,kappa,expiry,premiums,sigma_max,single,dual,grid_points) result(out)
        real(dp), intent(in) :: kappa_knots(:),kappa(:),expiry(:),premiums(:)
        real(dp), intent(in), optional :: sigma_max
        type(gsr_calibration_quote), intent(in), optional :: single(:)
        type(gsr_dual_calibration_quote), intent(in), optional :: dual(:)
        integer, intent(in), optional :: grid_points
        type(gsr_calibration_result) :: out
        type(gsr_model) :: trial
        type(gsr_swaption_result) :: p
        real(dp) :: grid(max_steps),reversion(max_steps+1)
        real(dp) :: cap,lo,hi,mid,tol,v0,v1,limit,loading,max_loading,terminal,earliest
        integer :: n,i,j,ik,m,first,last,it
        n=size(expiry)
        if (n<1.or.n>max_steps+1) return
        cap=.20_dp
        if (present(sigma_max)) cap=sigma_max
        if (.not.ieee_is_finite(cap)) return
        if (cap<=0.or.cap>2) return
        trial=make_gsr_model(kappa_knots,kappa,spread(0._dp,1,size(kappa)))
        if (.not.allocated(trial%knots)) return

        allocate(out%sigma(n),out%fitted(n),out%floor(n),out%ceiling(n),out%residual(n))
        out%sigma=nan()
        out%fitted=nan()
        out%floor=nan()
        out%ceiling=nan()
        out%residual=nan()
        do i=1,n
            out%failed_quote=i
            if (.not.all(ieee_is_finite([expiry(i),premiums(i)]))) return
            if (expiry(i)<=0.or.expiry(i)>max_time.or.premiums(i)<0) return
            if (i>1) then
                if (expiry(i)<=expiry(i-1)) return
            end if
            if (present(single)) then
                if (.not.allocated(single(i)%pay_times).or..not.allocated(single(i)%df_pay).or. &
                    .not.allocated(single(i)%coupons)) return
            else
                if (.not.allocated(dual(i)%pay_fixed).or..not.allocated(dual(i)%df_fixed).or. &
                    .not.allocated(dual(i)%fixed_cash).or..not.allocated(dual(i)%floating)) return
                if (.not.all(ieee_is_finite(dual(i)%floating%payment)).or. &
                    .not.all(ieee_is_finite(dual(i)%floating%index_end))) return
                ! With payment at the index end, the exponential cashflow
                ! weights are independent of variance. A lag can break
                ! monotonicity, so do not use this one-root fit for it.
                if (any(dual(i)%floating%payment/=dual(i)%floating%index_end)) return
            end if
        end do
        out%failed_quote=0
        ik=1
        j=1
        m=0
        do while (ik<=size(kappa_knots).or.j<n)
            limit=huge(1._dp)
            if (ik<=size(kappa_knots)) limit=kappa_knots(ik)
            if (j<n) limit=min(limit,expiry(j))
            if (m==max_steps) return
            m=m+1
            grid(m)=limit
            reversion(m)=kappa(ik)
            if (ik<=size(kappa_knots)) then
                if (kappa_knots(ik)==limit) ik=ik+1
            end if
            if (j<n) then
                if (expiry(j)==limit) j=j+1
            end if
        end do
        reversion(m+1)=kappa(ik)
        trial=make_gsr_model(grid(:m),reversion(:m+1),spread(0._dp,1,m+1))
        first=1
        do i=1,n
            out%failed_quote=i
            if (i<n) then
                last=count(trial%knots<expiry(i))+1
            else
                last=m+1             ! final fitted volatility extrapolates
            end if
            p=calibration_price(trial,i,single,dual,grid_points)
            out%status=p%status
            if (p%status/=qf_ok) return
            out%floor(i)=p%price
            v0=p%expiry_variance
            if (present(single)) then
                loading=gsr_loading(trial,expiry(i),maxval(single(i)%pay_times))
                max_loading=16
            else
                terminal=max(maxval(dual(i)%pay_fixed),maxval(dual(i)%floating%index_end))
                earliest=min(minval(dual(i)%pay_fixed),minval(dual(i)%floating%index_start))
                loading=gsr_loading(trial,expiry(i),terminal)-gsr_loading(trial,expiry(i),earliest)
                max_loading=6
            end if
            tol=64*epsilon(1._dp)*max(1._dp,abs(p%payer_swap_pv),premiums(i))
            hi=cap
            trial%sigma(first:last)=hi
            v1=gsr_variance(trial,expiry(i))
            if (sqrt(v1)*loading>max_loading) then
                ! Keep probes in the existing pricer's validated domain.
                hi=cap*sqrt(max(0._dp,((max_loading/loading)**2-v0)/(v1-v0)))*(1-1.e-10_dp)
                trial%sigma(first:last)=hi
            end if
            p=calibration_price(trial,i,single,dual,grid_points)
            out%status=p%status
            if (p%status/=qf_ok) return
            out%ceiling(i)=p%price
            out%status=qf_outside_bounds
            if (premiums(i)<out%floor(i)-tol.or.premiums(i)>out%ceiling(i)+tol) return
            ! A flat price over the full search interval cannot identify volatility.
            if (out%ceiling(i)-out%floor(i)<=tol) return
            lo=0
            if (abs(premiums(i)-out%floor(i))<=tol) then
                mid=0
            else if (abs(premiums(i)-out%ceiling(i))<=tol) then
                mid=hi
            else
                do it=1,80
                    mid=lo+(hi-lo)/2
                    trial%sigma(first:last)=mid
                    p=calibration_price(trial,i,single,dual,grid_points)
                    if (p%status/=qf_ok) then
                        out%status=p%status
                        return
                    end if
                    if (abs(p%price-premiums(i))<=tol.or.hi-lo<=4*epsilon(hi)*hi) exit
                    if (p%price>premiums(i)) then
                        hi=mid
                    else
                        lo=mid
                    end if
                end do
            end if
            trial%sigma(first:last)=mid
            p=calibration_price(trial,i,single,dual,grid_points)
            out%status=p%status
            if (p%status/=qf_ok) return
            out%residual(i)=p%price-premiums(i)
            if (abs(out%residual(i))>8*tol) then
                out%status=qf_outside_bounds
                return
            end if
            out%sigma(i)=mid
            out%fitted(i)=p%price
            out%fitted_count=i
            first=last+1
        end do
        out%status=qf_ok
        out%failed_quote=0
        out%model=trial
    end function calibrate_gsr_core
    ! Transition of the centered Gaussian state. The change of numeraire
    ! shifts its mean but leaves this decay and innovation variance unchanged.
    pure subroutine gsr_transition(model,t,u,decay,innovation)
        type(gsr_model), intent(in) :: model
        real(dp), intent(in) :: t,u
        real(dp), intent(out) :: decay,innovation
        integer :: i,n
        real(dp) :: left,right,h,k,d
        left=t
        decay=1
        innovation=0
        n=size(model%knots)
        do i=1+count(model%knots<=t),n+1
            right=u
            if (i<=n) right=min(u,model%knots(i))
            h=right-left
            k=model%kappa(i)
            d=exp(-k*h)
            innovation=innovation*d*d+model%sigma(i)**2*decay_integral(2*k,h)
            decay=decay*d
            if (right>=u) exit
            left=right
        end do
    end subroutine gsr_transition



    ! Physical, single-curve exercise into explicit suffixes of the same
    ! constant-notional swap. All time-zero DFs are supplied by the caller.
    pure function gsr_bermudan_swaption(model,side,exercise,start,first_pay,pay_times,df_start,df_pay, &
                                      nominal,coupons,grid_points) result(out)
        type(gsr_model), intent(in) :: model
        integer, intent(in) :: side,first_pay(:)
        real(dp), intent(in) :: exercise(:),start(:),pay_times(:),df_start(:),df_pay(:),nominal,coupons(:)
        integer, intent(in), optional :: grid_points
        type(gsr_bermudan_result) :: out
        type(gsr_swaption_result) :: euro
        real(dp), allocatable :: w(:,:),b(:,:)
        real(dp) :: vol(size(exercise)),gh,t
        integer :: ne,n,nodes_n,i,k,terms(size(exercise))
        out=gsr_bermudan_result(nan(),nan(),nan(),qf_invalid)
        n=size(pay_times)
        ne=size(exercise)
        if (.not.allocated(model%knots)) return
        if (n<1.or.n>max_pay.or.ne<1.or.ne>max_steps+1) return
        if (size(df_pay)/=n.or.size(coupons)/=n) return
        if (size(start)/=ne.or.size(df_start)/=ne.or.size(first_pay)/=ne) return
        if (side/=gsr_payer.and.side/=gsr_receiver) return
        if (.not.all(ieee_is_finite([exercise,start,pay_times,df_start,df_pay,nominal,coupons]))) return
        if (exercise(1)<0.or.any(start<exercise).or.pay_times(n)>max_time) return
        if (any(exercise(2:)<=exercise(:ne-1)).or.any(start(2:)<start(:ne-1))) return
        if (any(first_pay<1).or.any(first_pay>n).or.any(first_pay(2:)<first_pay(:ne-1))) return
        if (any(pay_times(first_pay)<=start).or.any(pay_times(2:)<=pay_times(:n-1))) return
        if (any(df_start<1.e-20_dp).or.any(df_start>1.e20_dp).or.any(df_pay<1.e-20_dp).or.any(df_pay>1.e20_dp)) return
        if (any(start==0.and.df_start/=1)) return
        if (nominal<1.e-12_dp.or.nominal>1.e12_dp.or.any(abs(coupons)>1.e12_dp)) return
        nodes_n=1201
        if (present(grid_points)) nodes_n=grid_points
        if (nodes_n<101.or.nodes_n>8001.or.mod(nodes_n,2)==0) return

        k=first_pay(ne)
        euro=gsr_swaption(model,side,exercise(ne),start(ne),pay_times(k:),df_start(ne),df_pay(k:),nominal,coupons(k:))
        if (euro%status==qf_ok) then
            out%last_exercise_only=euro%price
            if (ne==1) then
                out%price=euro%price
                out%early_exercise_premium=0
                out%status=qf_ok
                return
            end if
        end if

        vol=sqrt(gsr_variance(model,exercise))
        allocate(w(n+1,ne),b(n+1,ne))
        do i=1,ne
            t=exercise(i)
            k=first_pay(i)
            gh=gsr_loading(model,t,pay_times(n))
            terms(i)=n-k+2
            b(1,i)=vol(i)*(gh-gsr_loading(model,t,start(i)))
            b(2:terms(i),i)=vol(i)*(gh-gsr_loading(model,t,pay_times(k:)))
            w(1,i)=nominal*df_start(i)
            w(2:terms(i),i)=-coupons(k:)*df_pay(k:)
            w(terms(i),i)=w(terms(i),i)-nominal*df_pay(n)
        end do
        out=gsr_rollback(model,side,exercise,vol,terms,w,b,nodes_n,out%last_exercise_only)
    end function gsr_bermudan_swaption

    ! Two-curve version with fully forecast term-rate coupons.
    ! Fixed and float legs may have distinct coupon schedules and payments.
    pure function gsr_dual_curve_swaption(model,side,exercise,first_fixed,first_float,pay_fixed,df_fixed, &
                                        fixed_cash,nominal,floating,grid_points) result(out)
        type(gsr_model), intent(in) :: model
        integer, intent(in) :: side,first_fixed(:),first_float(:)
        real(dp), intent(in) :: exercise(:),pay_fixed(:),df_fixed(:),fixed_cash(:),nominal
        type(gsr_term_coupon), intent(in) :: floating(:)
        integer, intent(in), optional :: grid_points
        type(gsr_bermudan_result) :: out
        real(dp), allocatable :: w(:,:),b(:,:)
        real(dp) :: vol(size(exercise)),terminal,t,gh,bs,be,bp
        integer :: n,m,ne,i,k,j,c,nodes_n,terms(size(exercise))
        out=gsr_bermudan_result(nan(),nan(),nan(),qf_invalid)
        if (.not.allocated(model%knots)) return
        n=size(pay_fixed)
        m=size(floating)
        ne=size(exercise)
        if (n<1.or.n>max_pay.or.m<1.or.m>max_pay.or.ne<1.or.ne>max_steps+1) return
        if (size(df_fixed)/=n.or.size(fixed_cash)/=n.or.size(first_fixed)/=ne.or.size(first_float)/=ne) return
        if (side/=gsr_payer.and.side/=gsr_receiver) return
        if (.not.all(ieee_is_finite([exercise,pay_fixed,df_fixed,fixed_cash,nominal]))) return
        if (exercise(1)<0.or.any(exercise(2:)<=exercise(:ne-1))) return
        if (nominal<1.e-12_dp.or.nominal>1.e12_dp.or.any(abs(fixed_cash)>1.e12_dp)) return
        if (any(df_fixed<1.e-20_dp).or.any(df_fixed>1.e20_dp)) return
        if (any(pay_fixed(2:)<pay_fixed(:n-1))) return
        if (any(first_fixed<1).or.any(first_fixed>n).or.any(first_float<1).or.any(first_float>m)) return
        if (any(first_fixed(2:)<first_fixed(:ne-1)).or.any(first_float(2:)<first_float(:ne-1))) return
        if (any(pay_fixed(first_fixed)<=exercise)) return
        do j=1,m
            associate(f=>floating(j))
                if (.not.all(ieee_is_finite([f%index_start,f%index_end,f%payment,f%projection_start, &
                    f%projection_end,f%df_payment,f%index_accrual,f%payment_accrual,f%spread]))) return
                if (f%index_start<0.or.f%index_end<=f%index_start.or.f%payment<=f%index_start) return
                if (min(f%projection_start,f%projection_end,f%df_payment)<1.e-20_dp) return
                if (max(f%projection_start,f%projection_end,f%df_payment)>1.e20_dp) return
                if (min(f%index_accrual,f%payment_accrual)<1.e-10_dp) return
                if (max(f%index_accrual,f%payment_accrual,abs(f%spread))>100) return
                if (f%index_start==0.and.f%projection_start/=1) return
            end associate
        end do
        if (any(floating(2:)%index_start<floating(:m-1)%index_start)) return
        if (any(floating(first_float)%index_start<exercise)) return
        terminal=max(pay_fixed(n),maxval(floating%payment),maxval(floating%index_end))
        if (terminal>max_time) return
        nodes_n=1201
        if (present(grid_points)) nodes_n=grid_points
        if (nodes_n<101.or.nodes_n>8001.or.mod(nodes_n,2)==0) return
        vol=sqrt(gsr_variance(model,exercise))
        allocate(w(n+2*m,ne),b(n+2*m,ne))
        do i=1,ne
            t=exercise(i)
            gh=gsr_loading(model,t,terminal)
            j=first_fixed(i)
            k=n-j+1
            w(:k,i)=-fixed_cash(j:)*df_fixed(j:)
            b(:k,i)=vol(i)*(gh-gsr_loading(model,t,pay_fixed(j:)))
            if (any(abs(b(:k,i))>6)) then
                out%status=qf_outside_bounds
                return
            end if
            do c=first_float(i),m
                associate(f=>floating(c))
                    bp=vol(i)*(gh-gsr_loading(model,t,f%payment))
                    bs=vol(i)*(gh-gsr_loading(model,t,f%index_start))
                    be=vol(i)*(gh-gsr_loading(model,t,f%index_end))
                    b(k+1:k+2,i)=[bp+bs-be,bp]
                    if (maxval(abs(b(k+1:k+2,i)))>6.or.max(abs(bs),abs(be))>6) then
                        out%status=qf_outside_bounds
                        return
                    end if
                    ! Combine payment bond with the projection bond ratio.
                    ! A payment date different from index end adds a tilt correction.
                    w(k+1,i)=nominal*f%payment_accrual/f%index_accrual*f%df_payment* &
                             (f%projection_start/f%projection_end)*exp((bp-be)*(bs-be))
                    w(k+2,i)=nominal*f%payment_accrual*f%df_payment*(f%spread-1/f%index_accrual)
                end associate
                k=k+2
            end do
            terms(i)=k
        end do
        out=gsr_rollback(model,side,exercise,vol,terms,w,b,nodes_n,nan())
    end function gsr_dual_curve_swaption

    ! Cashflows in time-zero currency under one terminal-forward numeraire.
    pure function gsr_rollback(model,side,exercise,vol,terms,w,b,nodes_n,last_exact) result(out)
        type(gsr_model), intent(in) :: model
        integer, intent(in) :: side,terms(:),nodes_n
        real(dp), intent(in) :: exercise(:),vol(:),w(:,:),b(:,:),last_exact
        type(gsr_bermudan_result) :: out
        real(dp) :: old(nodes_n),next(nodes_n),nodes(nodes_n),load(size(w,1))
        real(dp) :: decay,noise,rho,sd,width,dx,lim,z,payoff,continuation,prev
        integer :: i,j,ne,k
        ne=size(exercise)
        out=gsr_bermudan_result(nan(),last_exact,nan(),qf_outside_bounds)
        lim=0
        do i=1,ne
            lim=max(lim,maxval(abs(b(:terms(i),i))))
        end do
        if (lim>6) return
        width=9+lim
        dx=2*width/(nodes_n-1)
        nodes=[(dx*(j-(nodes_n+1)/2),j=1,nodes_n)]
        next=0
        do i=ne,1,-1
            rho=0
            sd=0
            if (i<ne) then
                if (vol(i+1)>0) then
                    call gsr_transition(model,exercise(i),exercise(i+1),decay,noise)
                    rho=min(1._dp,decay*(vol(i)/vol(i+1)))
                    sd=min(1._dp,sqrt(noise)/vol(i+1))
                end if
            end if
            k=terms(i)
            load(:k)=b(:k,i)
            do j=1,nodes_n
                z=nodes(j)
                payoff=dot_product(w(:k,i),exp(load(:k)*(z-.5_dp*load(:k))))
                continuation=0
                if (i<ne) continuation=gaussian_linear(next,nodes(1),dx,rho*z,sd)
                old(j)=max(continuation,side*payoff)
            end do
            if (i==ne.and..not.ieee_is_finite(last_exact)) then
                prev=merge(1._dp,0._dp,vol(i)>0)
                out%last_exercise_only=gaussian_linear(old,nodes(1),dx,0._dp,prev)
            end if
            next=old
        end do
        prev=merge(1._dp,0._dp,vol(1)>0)
        out%price=gaussian_linear(old,nodes(1),dx,0._dp,prev)
        out%price=max(out%price,out%last_exercise_only)
        out%early_exercise_premium=out%price-out%last_exercise_only
        out%status=qf_ok
    end function gsr_rollback
end module qf_gsr
