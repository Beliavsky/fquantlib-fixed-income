program test_gsr_bermudan_swaption
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_gsr
    implicit none
    type(gsr_model) :: model
    type(gsr_bermudan_result) :: b,one,low
    real(dp), allocatable :: ex(:),starts(:),ds(:),pay(:),df(:),cash(:)
    integer, allocatable :: first(:)
    real(dp) :: knots(2),kappa(3),sigma(3),nominal,price,err,err_default
    real(dp), parameter :: e(2)=[1._dp,2._dp],p(1)=[3._dp],rate=.025_dp,d(2)=exp(-rate*e),f(1)=exp(-rate*p)
    integer :: u,nc,j,n,m,side,k
    open(newunit=u,file='fixtures/gsr_bermudan.txt',status='old',action='read')
    read(u,*) nc
    err=0
    err_default=0
    do j=1,nc
        read(u,*) n,m,side,nominal,price
        allocate(ex(n),starts(n),ds(n),first(n),pay(m),df(m),cash(m))
        read(u,*) knots
        read(u,*) kappa
        read(u,*) sigma
        read(u,*) ex
        read(u,*) starts
        read(u,*) first
        read(u,*) ds
        read(u,*) pay
        read(u,*) df
        read(u,*) cash
        model=make_gsr_model(knots,kappa,sigma)
        low=gsr_bermudan_swaption(model,side,ex,starts,first,pay,ds,df,nominal,cash)
        b=gsr_bermudan_swaption(model,side,ex,starts,first,pay,ds,df,nominal,cash,2401)
        k=n
        one=gsr_bermudan_swaption(model,side,ex(k:),starts(k:),first(k:),pay,ds(k:),df,nominal,cash)
        if (b%status/=qf_ok.or.one%status/=qf_ok.or.low%status/=qf_ok) error stop 'Bermudan status'
        if (b%price<one%price.or.b%last_exercise_only/=one%price.or.one%early_exercise_premium/=0) &
            error stop 'European reduction'
        err=max(err,abs(b%price-price))
        err_default=max(err_default,abs(low%price-price))
        deallocate(ex,starts,ds,first,pay,df,cash)
    end do
    close(u)
    print '(i0,a,2es14.6)',nc,' QuantLib Bermudans: max errors default and fine ',err_default,err
    if (err>8.e-5_dp.or.err_default>2.e-4_dp) error stop 'QuantLib Bermudan parity'

    model=make_gsr_model([real(dp)::],[.03_dp],[.014_dp])
    b=gsr_bermudan_swaption(model,gsr_payer,e,e,[1,1],p,d,f,100._dp,[6._dp],2401)
    if (b%status/=qf_ok.or.abs(b%price-.691612728983731_dp)>2.e-5_dp.or. &
        abs(b%last_exercise_only-.02910219375750156_dp)>1.e-12_dp) error stop 'independent payer'
    b=gsr_bermudan_swaption(model,gsr_receiver,e,e,[1,1],p,d,f,100._dp,[6._dp],2401)
    if (b%status/=qf_ok.or.abs(b%price-3.263856800467978_dp)>2.e-5_dp.or. &
        abs(b%last_exercise_only-3.246969294512695_dp)>1.e-12_dp) error stop 'independent receiver'
    model=make_gsr_model([real(dp)::],[.03_dp],[0._dp])
    b=gsr_bermudan_swaption(model,gsr_payer,e,e,[1,1],p,d,f,100._dp,[2._dp])
    if (b%status/=qf_ok.or.abs(b%price-(100*d(1)-102*f(1)))>2.e-14_dp) error stop 'zero volatility'
    model=make_gsr_model([1._dp],[.03_dp,.08_dp],[.014_dp,0._dp])
    b=gsr_bermudan_swaption(model,gsr_payer,e,e,[1,1],p,d,f,100._dp,[6._dp])
    if (b%status/=qf_ok.or.b%price<=0.or.b%last_exercise_only<=0) error stop 'no new volatility past first exercise'
    b=gsr_bermudan_swaption(model,gsr_payer,e,e,[0,1],p,d,f,100._dp,[6._dp])
    if (b%status/=qf_invalid) error stop 'bad mapping'
    b=gsr_bermudan_swaption(model,gsr_payer,e,e,[1,1],p,d,f,100._dp,[6._dp],200)
    if (b%status/=qf_invalid) error stop 'even mesh'
    b=gsr_bermudan_swaption(model,gsr_payer,[0._dp,2._dp],[0._dp,2._dp],[1,1],p,[1._dp,d(2)],f,100._dp,[0._dp])
    if (b%status/=qf_ok.or.abs(b%price-(100-100*f(1)))>2.e-14_dp) error stop 'explicit immediate exercise'
    model=make_gsr_model([real(dp)::],[0._dp],[1._dp])
    b=gsr_bermudan_swaption(model,gsr_payer,e,e,[1,1],[50._dp],d,[.3_dp],100._dp,[6._dp])
    if (b%status/=qf_outside_bounds) error stop 'unsupported grid load'
end program test_gsr_bermudan_swaption
