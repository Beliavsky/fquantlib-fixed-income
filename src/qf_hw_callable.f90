! Targeted adaptation of QuantLib HullWhite::tree, TrinomialTree and callable-bond rollback.
! Black--Karasinski adaptation: licenses/quantlib-bk-tree.txt.
! Continuous OAS adaptation: licenses/quantlib-hw-oas.txt.
! See licenses/quantlib-hw-callable.txt.
module qf_hw_callable
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds,qf_no_convergence,qf_call,qf_put
    use qf_brent, only: brent
    use qf_dates, only: actual_365_fixed,valid_day
    use qf_hw_bond, only: hw_short_rate
    use qf_treasury_curve, only: treasury_discount_curve,treasury_curve_nodes
    use qf_treasury_bond, only: treasury_bond,treasury_bond_result,treasury_price,treasury_cashflows,bond_compounded
    implicit none
    private
    integer, parameter :: max_steps=1600,max_nodes=4000000
    type :: tree_slice
        integer :: lo,hi
        integer, allocatable :: central(:)
        real(dp), allocatable :: prob(:,:),discount(:)
    end type tree_slice
    type, public :: hw_callable_result
        real(dp) :: price, straight_price, curve_fit_error
        integer :: steps, largest_slice,status
    end type hw_callable_result
    type :: hw_tree
        type(tree_slice), allocatable :: layer(:)
        real(dp), allocatable :: t(:),flows(:),calls(:)
        real(dp) :: fit_error
        integer :: largest
    end type hw_tree
    type, public :: hw_bermudan_result
        real(dp) :: price, curve_fit_error
        integer :: steps, largest_slice, status
    end type hw_bermudan_result
    type, public :: hw_oas_result
        real(dp) :: spread, target_dirty, fitted_dirty, straight_dirty, price_residual
        real(dp) :: effective_duration, effective_convexity
        integer :: evaluations,status
    end type hw_oas_result
    type, public :: bk_short_rate
        real(dp) :: mean_reversion,log_rate_volatility
    end type bk_short_rate
    public :: hw_oas_cashflows,hw_bond_oas
    public :: bk_tree_cashflows,bk_callable_bond,bk_oas_cashflows
    public :: hw_tree_cashflows,hw_callable_bond,hw_bermudan_swaption,bk_bermudan_swaption
contains
    pure elemental function phi(x) result(v)
        real(dp), intent(in) :: x
        real(dp) :: v
        integer :: j
        if (x<0.125_dp) then
            v=1
            do j=12,2,-1
                v=1-x*v/j
            end do
        else
            v=(1-exp(-x))/x
        end if
    end function phi

    pure function log_discount(times,logdf,t) result(x)
        real(dp), intent(in) :: times(:),logdf(:),t
        real(dp) :: x,w
        integer :: lo,hi,mid
        lo=1
        hi=size(times)
        do while (hi-lo>1)
            mid=(hi+lo)/2
            if (times(mid)>t) then
                hi=mid
            else
                lo=mid
            end if
        end do
        w=(t-times(lo))/(times(hi)-times(lo))
        x=(1-w)*logdf(lo)+w*logdf(hi)
    end function log_discount

    pure function bad(status) result(out)
        integer, intent(in) :: status
        type(hw_callable_result) :: out
        real(dp) :: nan
        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=hw_callable_result(nan,nan,nan,0,0,status)
    end function bad

    ! Guard extreme trial rates; their discounts are already zero to working precision.
    pure elemental function bk_discount(log_rate_times_dt) result(v)
        real(dp), intent(in) :: log_rate_times_dt
        real(dp) :: v
        if (log_rate_times_dt>log(745.0_dp)) then
            v=0.0_dp
        else
            v=exp(-exp(log_rate_times_dt))
        end if
    end function bk_discount

    pure function bk_objective(theta,ctx) result(v)
        real(dp), intent(in) :: theta,ctx(:)
        real(dp) :: v
        integer :: n
        n=(size(ctx)-1)/2
        v=dot_product(ctx(2:n+1),bk_discount(theta+ctx(n+2:)))-ctx(1)
    end function bk_objective

    ! cash is paid on the event date regardless of exercise. cap<0 denotes no call;
    ! otherwise the issuer buys the remaining bond for cap, in addition to that date's cash.
    pure subroutine prepare_tree(model,curve_times,dfs,event_times,cash,cap,steps,tree,status,lognormal)
        type(hw_short_rate), intent(in) :: model
        real(dp), intent(in) :: curve_times(:),dfs(:),event_times(:),cash(:),cap(:)
        integer, intent(in) :: steps
        type(hw_tree), intent(out) :: tree
        integer, intent(out) :: status
        logical, optional, intent(in) :: lognormal
        type(tree_slice), allocatable :: layer(:)
        real(dp), allocatable :: mass(:),next_mass(:),ctx(:)
        real(dp) :: t(0:max_steps),flows(0:max_steps),calls(0:max_steps),logdf(size(dfs))
        real(dp) :: a,sigma,dt,delta,from,span,dx,dx_next,decay,e,fit,df_next,fit_error,theta,left,right
        integer :: i,j,k,m,n,subdiv,lo,hi,used,largest
        real(dp) :: p(3),expected
        logical :: bk,root_ok

        status=qf_invalid
        m=size(event_times)
        if (size(dfs)/=size(curve_times) .or. size(dfs)<2 .or. m<1 .or. m>1000) return
        if (size(cash)/=m .or. size(cap)/=m .or. steps<1 .or. steps>max_steps) return
        if (.not. all(ieee_is_finite([curve_times,dfs,event_times,cash,cap, &
                                      model%mean_reversion,model%volatility]))) return
        a=model%mean_reversion
        sigma=model%volatility
        if (a<0 .or. a>10 .or. sigma<0 .or. sigma>1) return
        if (curve_times(1)/=0.0_dp .or. dfs(1)/=1.0_dp) return
        if (any(curve_times(2:)<=curve_times(:size(dfs)-1))) return
        if (minval(dfs)<1.e-8_dp .or. maxval(dfs)>1.e8_dp) return
        if (event_times(1)<=0.0_dp .or. event_times(m)>min(100.0_dp,curve_times(size(dfs)))) return
        if (any(event_times(2:)<=event_times(:m-1)) .or. any(cash<0) .or. cap(m)>=0) return
        if (maxval(cash)>1.e12_dp .or. maxval(cap)>1.e12_dp .or. cash(m)<=0.0_dp) return

        bk=.false.
        if (present(lognormal)) bk=lognormal
        if (bk) then
            status=qf_outside_bounds
            if (any(dfs(2:)>=dfs(:size(dfs)-1))) return
        end if
        logdf=log(dfs)
        delta=event_times(m)/steps
        n=0
        t(0)=0
        flows=0
        calls=-1
        from=0
        do j=1,m
            span=event_times(j)-from
            subdiv=max(1,nint(span/delta))
            if (n+subdiv>max_steps) then
                status=qf_outside_bounds
                return
            end if
            do k=1,subdiv-1
                t(n+k)=from+span*k/subdiv
            end do
            n=n+subdiv
            t(n)=event_times(j)
            flows(n)=cash(j)
            calls(n)=cap(j)
            from=t(n)
        end do

        allocate(layer(0:n))
        layer(0)%lo=0
        layer(0)%hi=0
        allocate(mass(0:0),source=1.0_dp)
        dx=0
        fit_error=0
        used=1
        largest=1
        status=qf_outside_bounds
        do i=0,n-1
            dt=t(i+1)-t(i)
            if (dt<1.e-10_dp) return
            dx_next=sigma*sqrt(3*dt*phi(2*a*dt))
            decay=exp(-a*dt)
            lo=layer(i)%lo
            hi=layer(i)%hi
            if (real(max(abs(lo),abs(hi)),dp)*dx*dt>100) return
            allocate(layer(i)%central(lo:hi),layer(i)%prob(3,lo:hi),layer(i)%discount(lo:hi))
            do j=lo,hi
                if (dx_next>0.0_dp) then
                    expected=(j*dx)*decay/dx_next
                    if (abs(expected)>max_nodes) return
                    k=floor(expected+0.5_dp)
                    e=expected-k
                    p=[(1.0_dp/3+e*e-e)/2,2.0_dp/3-e*e,(1.0_dp/3+e*e+e)/2]
                else
                    k=0
                    p=[0.0_dp,1.0_dp,0.0_dp]
                end if
                layer(i)%central(j)=k
                layer(i)%prob(:,j)=p
                layer(i)%discount(j)=exp(-j*dx*dt)
            end do
            ! Fit the deterministic Hull--White shift to the next market discount factor.
            df_next=exp(log_discount(curve_times,logdf,t(i+1)))
            if (bk) then
                ! Fit the slice's log-rate shift by a monotone state-price equation.
                ctx=[df_next,mass,[(j*dx+log(dt),j=lo,hi)]]
                left=bk_objective(-50.0_dp,ctx)
                right=bk_objective(50.0_dp,ctx)
                if (left<=0 .or. right>=0) return
                call brent(bk_objective,ctx,-50.0_dp,50.0_dp,left,right,theta,root_ok)
                if (.not. root_ok .or. abs(bk_objective(theta,ctx))>2.e-12_dp*df_next) return
                layer(i)%discount=bk_discount(theta+ctx(2+size(mass):))
            else
                fit=df_next/dot_product(mass,layer(i)%discount)
                layer(i)%discount=fit*layer(i)%discount
            end if
            lo=minval(layer(i)%central)-1
            hi=maxval(layer(i)%central)+1
            used=used+hi-lo+1
            if (used>max_nodes) return
            largest=max(largest,hi-lo+1)
            layer(i+1)%lo=lo
            layer(i+1)%hi=hi
            allocate(next_mass(lo:hi),source=0.0_dp)
            do j=layer(i)%lo,layer(i)%hi
                k=layer(i)%central(j)
                next_mass(k-1:k+1)=next_mass(k-1:k+1)+mass(j)*layer(i)%discount(j)*layer(i)%prob(:,j)
            end do
            fit_error=max(fit_error,abs(sum(next_mass)-df_next))
            call move_alloc(next_mass,mass)
            dx=dx_next
        end do

        call move_alloc(layer,tree%layer)
        allocate(tree%t(0:n),tree%flows(0:n),tree%calls(0:n))
        tree%t=t(:n)
        tree%flows=flows(:n)
        tree%calls=calls(:n)
        tree%fit_error=fit_error
        tree%largest=largest
        status=qf_ok
    end subroutine prepare_tree

    pure function roll(tree,spread) result(out)
        type(hw_tree), intent(in) :: tree
        real(dp), intent(in) :: spread
        type(hw_callable_result) :: out
        real(dp), allocatable :: v(:),vs(:),w(:),ws(:)
        real(dp) :: factor
        integer :: i,j,k,lo,hi,n
        out=bad(qf_invalid)
        if (.not. ieee_is_finite(spread)) return
        if (abs(spread)>2) return
        n=ubound(tree%t,1)
        out=bad(qf_outside_bounds)
        associate(layer=>tree%layer,t=>tree%t,flows=>tree%flows,calls=>tree%calls)
        allocate(v(layer(n)%lo:layer(n)%hi),source=flows(n))
        allocate(vs(layer(n)%lo:layer(n)%hi),source=flows(n))
        do i=n-1,0,-1
            lo=layer(i)%lo
            hi=layer(i)%hi
            if (maxval(layer(i)%discount)>1.e60_dp .or. maxval(vs)>1.e220_dp) return
            allocate(w(lo:hi),ws(lo:hi))
            factor=exp(-spread*(t(i+1)-t(i)))
            do j=lo,hi
                k=layer(i)%central(j)
                w(j)=factor*layer(i)%discount(j)*dot_product(layer(i)%prob(:,j),v(k-1:k+1))
                ws(j)=factor*layer(i)%discount(j)*dot_product(layer(i)%prob(:,j),vs(k-1:k+1))+flows(i)
                if (calls(i)>=0) w(j)=min(w(j),calls(i))
                w(j)=w(j)+flows(i)
            end do
            call move_alloc(w,v)
            call move_alloc(ws,vs)
        end do
        out=hw_callable_result(v(0),vs(0),tree%fit_error,n,tree%largest,qf_ok)
        end associate
    end function roll

    pure function hw_tree_cashflows(model,curve_times,dfs,event_times,cash,cap,steps,spread) result(out)
        type(hw_short_rate), intent(in) :: model
        real(dp), intent(in) :: curve_times(:),dfs(:),event_times(:),cash(:),cap(:),spread
        integer, intent(in) :: steps
        type(hw_callable_result) :: out
        type(hw_tree) :: tree
        integer :: status
        call prepare_tree(model,curve_times,dfs,event_times,cash,cap,steps,tree,status)
        out=bad(status)
        if (status/=qf_ok) return
        out=roll(tree,spread)
    end function hw_tree_cashflows

    pure function bk_tree_cashflows(model,curve_times,dfs,event_times,cash,cap,steps,spread) result(out)
        type(bk_short_rate), intent(in) :: model
        real(dp), intent(in) :: curve_times(:),dfs(:),event_times(:),cash(:),cap(:),spread
        integer, intent(in) :: steps
        type(hw_callable_result) :: out
        type(hw_tree) :: tree
        integer :: status
        call prepare_tree(hw_short_rate(model%mean_reversion,model%log_rate_volatility),curve_times,dfs, &
                          event_times,cash,cap,steps,tree,status,.true.)
        out=bad(status)
        if (status/=qf_ok) return
        out=roll(tree,spread)
    end function bk_tree_cashflows

    pure function hw_bermudan_swaption(model,side,curve_times,dfs,event_times,coupons,exercise,steps) result(out)
        type(hw_short_rate), intent(in) :: model
        integer, intent(in) :: side,steps
        real(dp), intent(in) :: curve_times(:),dfs(:),event_times(:),coupons(:)
        logical, intent(in) :: exercise(:)
        type(hw_bermudan_result) :: out
        out=bermudan_tree(model,side,curve_times,dfs,event_times,coupons,exercise,steps,.false.)
    end function hw_bermudan_swaption

    pure function bk_bermudan_swaption(model,side,curve_times,dfs,event_times,coupons,exercise,steps) result(out)
        type(bk_short_rate), intent(in) :: model
        integer, intent(in) :: side,steps
        real(dp), intent(in) :: curve_times(:),dfs(:),event_times(:),coupons(:)
        logical, intent(in) :: exercise(:)
        type(hw_bermudan_result) :: out
        out=bermudan_tree(hw_short_rate(model%mean_reversion,model%log_rate_volatility),side, &
                          curve_times,dfs,event_times,coupons,exercise,steps,.true.)
    end function bk_bermudan_swaption

    ! Targeted QuantLib TreeSwaptionEngine adaptation for aligned exercise/reset dates.
    ! A single-curve zero-spread floating leg telescopes. At exercise the payer
    ! receives a unit less the PV of the fixed leg and synthetic terminal principal.
    ! Fixed cash at the exercise date belongs to the preceding swap period.
    pure function bermudan_tree(model,side,curve_times,dfs,event_times,coupons,exercise,steps,lognormal) result(out)
        type(hw_short_rate), intent(in) :: model
        integer, intent(in) :: side,steps
        real(dp), intent(in) :: curve_times(:),dfs(:),event_times(:),coupons(:)
        logical, intent(in) :: exercise(:),lognormal
        type(hw_bermudan_result) :: out
        type(hw_tree) :: tree
        real(dp), allocatable :: bond(:),option(:),prev_bond(:),prev_option(:)
        real(dp) :: nan, cash(size(coupons)), cap(size(coupons))
        integer :: n,m,i,j,k,event,lo,hi,status
        logical :: exercise_now

        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=hw_bermudan_result(nan,nan,0,0,qf_invalid)
        m=size(event_times)
        if (m<2.or.size(coupons)/=m.or.size(exercise)/=m) return
        if (side/=qf_call.and.side/=qf_put) return
        if (.not.any(exercise).or.exercise(m)) return
        if (.not.all(ieee_is_finite(coupons))) return
        if (any(abs(coupons)>10.0_dp)) return
        cash=0.0_dp
        cash(m)=1.0_dp
        cap=-1.0_dp
        call prepare_tree(model,curve_times,dfs,event_times,cash,cap,steps,tree,status,lognormal)
        if (status/=qf_ok) then
            out%status=status
            return
        end if
        n=ubound(tree%layer,1)
        lo=tree%layer(n)%lo
        hi=tree%layer(n)%hi
        allocate(bond(lo:hi),source=1.0_dp+coupons(m))
        allocate(option(lo:hi),source=0.0_dp)
        event=m-1
        do i=n-1,0,-1
            lo=tree%layer(i)%lo
            hi=tree%layer(i)%hi
            allocate(prev_bond(lo:hi),prev_option(lo:hi))
            exercise_now=.false.
            if (event>0) then
                if (tree%t(i)==event_times(event)) exercise_now=exercise(event)
            end if
            do j=lo,hi
                k=tree%layer(i)%central(j)
                prev_bond(j)=tree%layer(i)%discount(j)*dot_product(tree%layer(i)%prob(:,j),bond(k-1:k+1))
                prev_option(j)=tree%layer(i)%discount(j)*dot_product(tree%layer(i)%prob(:,j),option(k-1:k+1))
                if (exercise_now) prev_option(j)=max(prev_option(j),side*(1.0_dp-prev_bond(j)))
            end do
            if (event>0) then
                if (tree%t(i)==event_times(event)) then
                    prev_bond=prev_bond+coupons(event)
                    event=event-1
                end if
            end if
            call move_alloc(prev_bond,bond)
            call move_alloc(prev_option,option)
        end do
        out=hw_bermudan_result(option(0),tree%fit_error,n,tree%largest,qf_ok)
    end function bermudan_tree

    pure function solve_oas(tree,target) result(out)
        type(hw_tree), intent(in) :: tree
        real(dp), intent(in) :: target
        type(hw_oas_result) :: out
        type(hw_callable_result) :: p,up,down
        real(dp) :: nan,left,right,mid,tol,h
        integer :: j
        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=hw_oas_result(nan,target,nan,nan,nan,nan,nan,0,qf_invalid)
        if (.not. ieee_is_finite(target)) return
        if (target<=0 .or. target>1.e12_dp) return
        ! Do not accept a numerically flat price as an identified OAS.
        left=-0.50_dp
        right=0.50_dp
        down=roll(tree,left)
        up=roll(tree,right)
        out%evaluations=2
        out%status=qf_outside_bounds
        if (down%status/=qf_ok .or. up%status/=qf_ok) return
        if (target>down%price .or. target<up%price) return
        tol=max(1.e-13_dp,2.e-14_dp*target)
        if (down%price-up%price<=tol) return
        out%status=qf_no_convergence
        do j=1,72
            mid=(left+right)/2
            p=roll(tree,mid)
            out%evaluations=out%evaluations+1
            if (p%status/=qf_ok) return
            if (abs(p%price-target)<=tol) exit
            if (p%price>target) then
                left=mid
            else
                right=mid
            end if
        end do
        if (abs(p%price-target)>tol) return
        h=1.e-4_dp
        up=roll(tree,mid+h)
        down=roll(tree,mid-h)
        out%evaluations=out%evaluations+2
        if (up%status/=qf_ok .or. down%status/=qf_ok .or. p%price<=tol) return
        if (down%price-up%price<=tol) return
        out=hw_oas_result(mid,target,p%price,p%straight_price,p%price-target, &
                         (down%price-up%price)/(2*h*p%price), &
                         (down%price+up%price-2*p%price)/(h*h*p%price),out%evaluations,qf_ok)
    end function solve_oas

    pure function hw_oas_cashflows(model,curve_times,dfs,event_times,cash,cap,steps,target_dirty) result(out)
        type(hw_short_rate), intent(in) :: model
        real(dp), intent(in) :: curve_times(:),dfs(:),event_times(:),cash(:),cap(:),target_dirty
        integer, intent(in) :: steps
        type(hw_oas_result) :: out
        type(hw_tree) :: tree
        integer :: status
        real(dp) :: nan
        call prepare_tree(model,curve_times,dfs,event_times,cash,cap,steps,tree,status)
        if (status/=qf_ok) then
            nan=ieee_value(0.0_dp,ieee_quiet_nan)
            out=hw_oas_result(nan,target_dirty,nan,nan,nan,nan,nan,0,status)
            return
        end if
        out=solve_oas(tree,target_dirty)
    end function hw_oas_cashflows


    pure function bk_oas_cashflows(model,curve_times,dfs,event_times,cash,cap,steps,target_dirty) result(out)
        type(bk_short_rate), intent(in) :: model
        real(dp), intent(in) :: curve_times(:),dfs(:),event_times(:),cash(:),cap(:),target_dirty
        integer, intent(in) :: steps
        type(hw_oas_result) :: out
        type(hw_tree) :: tree
        integer :: status
        real(dp) :: nan
        call prepare_tree(hw_short_rate(model%mean_reversion,model%log_rate_volatility),curve_times,dfs, &
                          event_times,cash,cap,steps,tree,status,.true.)
        if (status/=qf_ok) then
            nan=ieee_value(0.0_dp,ieee_quiet_nan)
            out=hw_oas_result(nan,target_dirty,nan,nan,nan,nan,nan,0,status)
            return
        end if
        out=solve_oas(tree,target_dirty)
    end function bk_oas_cashflows

    pure subroutine bond_events(bond,curve,settlement,call_days,call_prices,clean_calls, &
                                times,dfs,events,cash,cap,accrued,status)
        type(treasury_bond), intent(in) :: bond
        type(treasury_discount_curve), intent(in) :: curve
        integer, intent(in) :: settlement,call_days(:)
        real(dp), intent(in) :: call_prices(:)
        logical, intent(in) :: clean_calls
        real(dp), allocatable, intent(out) :: times(:),dfs(:),events(:),cash(:),cap(:)
        real(dp), intent(out) :: accrued
        integer, intent(out) :: status
        type(treasury_bond_result) :: settle
        integer, allocatable :: days(:),pillars(:),ev(:)
        real(dp), allocatable :: amounts(:),cp(:),flows(:)
        integer :: i,j,k,n,m

        status=qf_invalid
        accrued=0
        m=size(call_days)
        if (size(call_prices)/=m .or. m>800) return
        if (.not. valid_day(settlement) .or. .not. all(valid_day(call_days))) return
        if (.not. all(ieee_is_finite(call_prices))) return
        if (any(call_prices<0) .or. any(call_days<=settlement)) return
        if (any(call_days(2:m)<=call_days(:m-1))) return
        call treasury_curve_nodes(curve,pillars,dfs)
        if (size(pillars)<2) return
        if (pillars(1)/=settlement) return
        settle=treasury_price(bond,settlement,0.0_dp,bond_compounded)
        if (settle%status/=qf_ok) return
        accrued=settle%accrued
        call treasury_cashflows(bond,days,amounts)
        n=size(days)
        if (any(call_days>=days(n))) return
        allocate(ev(n+m),cp(n+m),flows(n+m))
        i=1+count(days<=settlement)
        j=1
        k=0
        do while (i<=n .or. j<=m)
            k=k+1
            ev(k)=huge(1)
            if (i<=n) ev(k)=days(i)
            if (j<=m) ev(k)=min(ev(k),call_days(j))
            cp(k)=-1
            flows(k)=0
            if (i<=n) then
                if (ev(k)==days(i)) then
                    flows(k)=amounts(i)
                    i=i+1
                end if
            end if
            if (j<=m) then
                if (ev(k)==call_days(j)) then
                    cp(k)=call_prices(j)
                    if (clean_calls) then
                        settle=treasury_price(bond,call_days(j),0.0_dp,bond_compounded)
                        cp(k)=cp(k)+settle%accrued
                    end if
                    j=j+1
                end if
            end if
        end do
        times=actual_365_fixed(settlement,pillars)
        events=actual_365_fixed(settlement,ev(:k))
        cash=flows(:k)
        cap=cp(:k)
        status=qf_ok
    end subroutine bond_events

    pure function hw_callable_bond(bond,curve,settlement,model,call_days,call_prices,clean_calls,steps,spread) result(out)
        type(treasury_bond), intent(in) :: bond
        type(treasury_discount_curve), intent(in) :: curve
        integer, intent(in) :: settlement,call_days(:),steps
        type(hw_short_rate), intent(in) :: model
        real(dp), intent(in) :: call_prices(:),spread
        logical, intent(in) :: clean_calls
        type(hw_callable_result) :: out
        real(dp), allocatable :: times(:),dfs(:),events(:),cash(:),cap(:)
        real(dp) :: accrued
        integer :: status
        call bond_events(bond,curve,settlement,call_days,call_prices,clean_calls,times,dfs,events,cash,cap,accrued,status)
        out=bad(status)
        if (status/=qf_ok) return
        out=hw_tree_cashflows(model,times,dfs,events,cash,cap,steps,spread)
    end function hw_callable_bond

    pure function bk_callable_bond(bond,curve,settlement,model,call_days,call_prices,clean_calls,steps,spread) result(out)
        type(treasury_bond), intent(in) :: bond
        type(treasury_discount_curve), intent(in) :: curve
        integer, intent(in) :: settlement,call_days(:),steps
        type(bk_short_rate), intent(in) :: model
        real(dp), intent(in) :: call_prices(:),spread
        logical, intent(in) :: clean_calls
        type(hw_callable_result) :: out
        real(dp), allocatable :: times(:),dfs(:),events(:),cash(:),cap(:)
        real(dp) :: accrued
        integer :: status
        call bond_events(bond,curve,settlement,call_days,call_prices,clean_calls,times,dfs,events,cash,cap,accrued,status)
        out=bad(status)
        if (status/=qf_ok) return
        out=bk_tree_cashflows(model,times,dfs,events,cash,cap,steps,spread)
    end function bk_callable_bond

    pure function hw_bond_oas(bond,curve,settlement,model,call_days,call_prices,clean_calls,steps,target_clean) result(out)
        type(treasury_bond), intent(in) :: bond
        type(treasury_discount_curve), intent(in) :: curve
        integer, intent(in) :: settlement,call_days(:),steps
        type(hw_short_rate), intent(in) :: model
        real(dp), intent(in) :: call_prices(:),target_clean
        logical, intent(in) :: clean_calls
        type(hw_oas_result) :: out
        real(dp), allocatable :: times(:),dfs(:),events(:),cash(:),cap(:)
        real(dp) :: accrued,nan
        integer :: status
        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=hw_oas_result(nan,nan,nan,nan,nan,nan,nan,0,qf_invalid)
        if (.not. ieee_is_finite(target_clean)) return
        if (abs(target_clean)>1.e12_dp) return
        call bond_events(bond,curve,settlement,call_days,call_prices,clean_calls,times,dfs,events,cash,cap,accrued,status)
        if (status/=qf_ok) return
        out=hw_oas_cashflows(model,times,dfs,events,cash,cap,steps,target_clean+accrued)
    end function hw_bond_oas
end module qf_hw_callable
