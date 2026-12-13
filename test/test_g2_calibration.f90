program test_g2_calibration
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_call
    use qf_g2_rates, only: g2_short_rate
    use qf_g2_calibration
    use qf_market_swaption, only: swaption_normal
    implicit none
    type(g2_swaption_quote), allocatable :: quotes(:),train(:),holdouts(:)
    type(g2_swaption_quote) :: q
    type(g2_short_rate) :: target,collapsed,alternative
    type(g2_fit_result) :: fit
    real(dp), allocatable :: times(:),dfs(:),tau(:),reference(:),price(:),band(:,:)
    integer, allocatable :: hold(:)
    real(dp) :: t,d,k,px,ref,scale,err,expiry_error,tenor_error,dispersion,s(5),x,benchmark
    real(dp) :: pay(5),dis(5),unit(5)
    integer :: u,panels,panel,case_id,n,i,m,side,j,rank,status
    logical :: weak

    open(newunit=u,file="fixtures/g2_calibration.txt",status="old",action="read")
    read(u,*)
    read(u,*) panels
    do panel=1,panels
        read(u,*) n,case_id,target%a,target%sigma,target%b,target%eta,target%rho
        allocate(quotes(n),reference(n),hold(n))
        do i=1,n
            read(u,*) m,hold(i),side,t,d,k,px,ref,scale
            allocate(times(m),dfs(m),tau(m))
            read(u,*) times
            read(u,*) dfs
            read(u,*) tau
            quotes(i)=g2_swaption_quote(t,t,d,100.0_dp,px,scale,side,times,dfs,100.0_dp*k*tau)
            reference(i)=ref
            deallocate(times,dfs,tau)
        end do
        price=g2_swaption_quote_price(target,quotes)
        if (.not.all(ieee_is_finite(price))) error stop "reference pricing status"
        err=maxval(abs(price-reference))
        if (err>5.e-8_dp) then
            print *,err,maxloc(abs(price-reference))
            error stop "QuantLib pricing reference"
        end if
        train=pack(quotes,hold==0)
        holdouts=pack(quotes,hold/=0)
        fit=g2_fit_swaptions(train,1.e-5_dp)
        if (fit%status/=qf_ok) then
            print *,fit%status,fit%scaled_rms,fit%local_rank
            error stop "fit status"
        end if
        if (fit%local_rank/=5.or.fit%model%a>fit%model%b) error stop "rank or ordered factors"
        price=g2_swaption_quote_price(fit%model,quotes)
        expiry_error=maxval(abs(price-reference),mask=iand(hold,1)/=0)
        tenor_error=maxval(abs(price-reference),mask=iand(hold,2)/=0)
        allocate(band(size(holdouts),fit%near_optimal_starts))
        do j=1,fit%near_optimal_starts
            band(:,j)=g2_swaption_quote_price(fit%near_optimal_models(j),holdouts)
        end do
        dispersion=maxval(maxval(band,dim=2)-minval(band,dim=2))
        print '(a,i0,a,i0,a,i0,a,i0,5(a,es11.3))', "G2 panel ",case_id,", train ",size(train), &
            ", withheld ",size(holdouts),", rank ",fit%local_rank,", reference ",err,", fit RMS ",fit%scaled_rms, &
            ", expiry holdout ",expiry_error,", tenor holdout ",tenor_error,", holdout dispersion ",dispersion
        print '(a,5es14.6,a,5es11.3,a,i0)',"parameters ",fit%model,", singular values ",fit%singular_values, &
            ", near-optimal starts ",fit%near_optimal_starts
        if (case_id==0) then
            if (fit%scaled_rms>1.e-8_dp.or.max(expiry_error,tenor_error)>1.e-7_dp) error stop "clean fit/holdout"
        else
            if (fit%scaled_rms>0.003_dp.or.max(expiry_error,tenor_error)>0.02_dp) error stop "noisy fit/holdout"
        end if

        if (panel==1) then
            collapsed=g2_short_rate(.12_dp,.015_dp,.12_dp,.010_dp,-.20_dp)
            alternative=g2_short_rate(.12_dp,.020_dp,.12_dp,.015_dp,-.60_dp)
            call g2_identification(collapsed,train,s,rank,weak,status)
            if (status/=qf_ok.or..not.weak.or.rank>2) then
                print *,rank,s
                error stop "equal-rate degeneracy missed"
            end if
            price=g2_swaption_quote_price(collapsed,quotes)
            if (maxval(abs(g2_swaption_quote_price(alternative,quotes)-price))>2.e-12_dp) error stop "identical OU sums"
            alternative=g2_short_rate(target%b,target%eta,target%a,target%sigma,target%rho)
            if (maxval(abs(g2_swaption_quote_price(alternative,quotes) &
                         -g2_swaption_quote_price(target,quotes)))>2.e-11_dp) error stop "label exchange"
            print '(a,i0,a,5es11.3)',"Equal-speed rank ",rank,", singular values ",s
        end if
        deallocate(quotes,reference,hold,band)
    end do
    close(u)

    pay=[3.0_dp,4.0_dp,5.0_dp,6.0_dp,7.0_dp]
    dis=exp(-.03_dp*pay)
    unit=1.0_dp
    d=exp(-.06_dp)
    k=exp(.03_dp)-1
    q=g2_quote_from_vol(qf_call,2.0_dp,2.0_dp,pay,d,dis,unit,100.0_dp,k,2.0_dp,.008_dp,swaption_normal,1.0_dp)
    benchmark=100*sum(dis)*.008_dp/sqrt(acos(-1.0_dp))
    if (.not.ieee_is_finite(q%premium)) error stop "normal helper status"
    if (abs(q%premium-benchmark)>2.e-14_dp) error stop "normal quote to ATM premium"
    x=g2_swaption_quote_price(collapsed,q)
    if (abs(x-2.750789704310_dp)>5.e-12_dp) error stop "independent collapsed G2 benchmark"
    print '(a,f15.12)',"Collapsed 2Y x 5Y ATM premium per 100: ",x
end program test_g2_calibration
