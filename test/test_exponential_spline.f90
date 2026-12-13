program test_exponential_spline
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_no_convergence
    use qf_treasury_fit
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    implicit none
    type(treasury_fit_quote), allocatable :: q(:)
    type(treasury_spline_result) :: fit,fixed
    integer, allocatable :: dates(:),mat(:)
    real(dp), allocatable :: flows(:),pv(:),df(:)
    real(dp) :: kappa,c(3),clean,ac,w,x,err(3)
    integer :: u,n,cnt,ref,a,b,noisy,i,j,m
    open(newunit=u,file='fixtures/exponential_spline.txt',status='old',action='read')
    read(u,*) n
    err=0
    do cnt=1,n
        read(u,*) ref,a,b,noisy,kappa
        read(u,*) c
        allocate(q(a+b),pv(a+b),df(a+b),mat(a+b))
        do i=1,a+b
            read(u,*) m,ac,clean,w,pv(i),df(i)
            allocate(dates(m),flows(m))
            read(u,*) dates
            read(u,*) flows
            q(i)=make_treasury_fit_quote(ref,dates,flows,clean,ac,w)
            mat(i)=dates(m)
            deallocate(dates,flows)
        end do
        fixed=fit_treasury_exponential_splines(ref,q(:a),3,kappa=kappa,horizon=40._dp)
        if (fixed%status/=qf_ok.or.fixed%rank/=2) error stop 'fixed decay'
        fit=fit_treasury_exponential_splines(ref,q(:a),3,decay_range=[.025_dp,.08_dp],horizon=40._dp)
        if (fit%status/=qf_ok.or.fit%rank/=3.or.fit%weak_identification) error stop 'profiled decay'
        if (fit%weighted_rmse>fixed%weighted_rmse+1.e-10_dp) error stop 'profile worse than known decay'
        if (noisy==0) then
            if (abs(fit%curve%kappa-kappa)>1.e-8_dp) error stop 'decay recovery'
            if (maxval(abs(fixed%curve%coefficient(:3)-c))>1.e-10_dp) error stop 'coefficient recovery'
        end if
        if (abs(fitted_discount(fit%curve,0._dp)-1)>1.e-13_dp) error stop 'unit origin'
        if (.not.ieee_is_nan(fitted_discount(fit%curve,40.001_dp))) error stop 'unspecified extrapolation'
        do i=1,a+b
            err(1)=max(err(1),abs(fitted_clean_price(fit%curve,q(i))-pv(i)))
            err(2)=max(err(2),abs(fitted_discount_day(fit%curve,mat(i))-df(i)))
        end do
        x=12._dp
        err(3)=max(err(3),abs(fitted_forward(fit%curve,x)+ &
            log(fitted_discount(fit%curve,x+.0001_dp)/fitted_discount(fit%curve,x-.0001_dp))/.0002_dp))
        deallocate(q,pv,df,mat)
    end do
    close(u)
    print '(i0,a,3es14.6)',n,' QuantLib exponential fits: $/100, discount and forward error ',err
    if (any(err>[5.e-5_dp,5.e-7_dp,1.e-10_dp])) error stop 'QuantLib fit'
    allocate(q(3))
    do i=1,3
        x=exp(-.25_dp*i)
        q(i)=make_treasury_fit_quote(ref,[ref+365*i],[100._dp],100*x*(-.1_dp+1.1_dp*x),0._dp)
    end do
    fit=fit_treasury_exponential_splines(ref,q,2,kappa=.25_dp,horizon=3._dp)
    if (fit%status/=qf_ok) error stop 'positive within short horizon'
    fit=fit_treasury_exponential_splines(ref,q,2,kappa=.25_dp,horizon=15._dp)
    if (fit%status/=qf_no_convergence) error stop 'negative long-horizon discount accepted'
    q(2)=make_treasury_fit_quote(ref+1,[ref+731],[100._dp],94._dp,0._dp)
    fit=fit_treasury_exponential_splines(ref,q,3,kappa=.03_dp)
    if (fit%status/=qf_invalid) error stop 'mixed settlement should not be accepted'
end program test_exponential_spline
