program g2_calibrate
    use qf_equity, only: dp,qf_ok,status_name
    use qf_g2_rates, only: g2_short_rate
    use qf_g2_calibration
    implicit none
    type(g2_swaption_quote), allocatable :: quotes(:),train(:)
    type(g2_fit_result) :: fit
    real(dp), allocatable :: times(:),dfs(:),tau(:),premium(:),reference(:),holdout_range(:)
    integer, allocatable :: hold(:)
    integer :: panels,n,panel,i,m,side,unused,j
    real(dp) :: d,t,k,observed,known,scale,lower,upper,v
    type(g2_short_rate) :: inputs
    character(160) :: heading

    read(*,'(a)') heading
    read(*,*) panels
    do panel=1,panels
        read(*,*) n,unused,inputs
        if (n<1.or.n>500) error stop "invalid number of swaps"
        allocate(quotes(n),hold(n),reference(n),holdout_range(n))
        do i=1,n
            read(*,*) m,hold(i),side,t,d,k,observed,known,scale
            if (m<1.or.m>512) error stop "invalid coupon count"
            allocate(times(m),dfs(m),tau(m))
            read(*,*) times
            read(*,*) dfs
            read(*,*) tau
            quotes(i)=g2_swaption_quote(t,t,d,100.0_dp,observed,scale,side,times,dfs,100.0_dp*k*tau)
            reference(i)=known
            deallocate(times,dfs,tau)
        end do
        train=pack(quotes,hold==0)
        fit=g2_fit_swaptions(train,1.e-5_dp)
        print '(a,i0,2a)',"Panel ",panel,": ",status_name(fit%status)
        if (fit%status/=qf_ok) error stop "G2 calibration did not converge"
        premium=g2_swaption_quote_price(fit%model,quotes)
        print '(a,5f14.8)',"a, sigma, b, eta, rho: ",fit%model
        print '(a,es14.6e3,a,i0,a,l1,a,l1)',"Scaled RMS: ",fit%scaled_rms, &
            "; rank: ",fit%local_rank,"; weak identification: ",fit%weak_identification,"; at bound: ",fit%at_bound
        print '(a,5es15.6e3)',"Jacobian singular values: ",fit%singular_values
        print '(a,i0)',"Near-optimal starts: ",fit%near_optimal_starts
        holdout_range=0.0_dp
        do i=1,n
            if (hold(i)==0) cycle
            lower=premium(i)
            upper=premium(i)
            do j=1,fit%near_optimal_starts
                v=g2_swaption_quote_price(fit%near_optimal_models(j),quotes(i))
                lower=min(lower,v)
                upper=max(upper,v)
            end do
            holdout_range(i)=upper-lower
        end do
        if (any(hold/=0)) then
            print '(a)'," holdout        model premium       reference           error        spread across fits"
            do i=1,n
                if (hold(i)==0) cycle
                print '(i8,4es20.9e3)',hold(i),premium(i),reference(i),premium(i)-reference(i),holdout_range(i)
            end do
        end if
        deallocate(quotes,reference,hold,holdout_range)
    end do
end program g2_calibrate
