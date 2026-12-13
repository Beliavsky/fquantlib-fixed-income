program test_gsr_swaption
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_gsr
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption, only: hw_jamshidian_swaption,hw_swaption_result
    implicit none
    type(gsr_model) :: model,zero_vol,frozen
    type(gsr_swaption_result) :: p,r,check,approximation
    type(hw_swaption_result) :: hw
    real(dp) :: horizon(2),e,start,ds,notional,kappa(3),sigma(3),knots(2),v(2),means(2),prices(4)
    real(dp) :: err(5),vref,rate,df4(4)
    real(dp), parameter :: times(4)=[2.5_dp,3._dp,3.5_dp,4._dp]
    real(dp), allocatable :: pay(:),df(:),coupons(:)
    integer :: u,n,j,m,regime
    open(newunit=u,file='fixtures/gsr_swaption.txt',status='old',action='read')
    read(u,*) n,horizon
    err=0
    do j=1,n
        read(u,*) e,start,ds,notional,m,regime
        allocate(pay(m),df(m),coupons(m))
        read(u,*) knots
        read(u,*) kappa
        read(u,*) sigma
        read(u,*) pay
        read(u,*) df
        read(u,*) coupons
        read(u,*) v
        read(u,*) means
        read(u,*) prices
        model=make_gsr_model(knots,kappa,sigma)
        p=gsr_swaption(model,gsr_payer,e,start,pay,ds,df,notional,coupons)
        r=gsr_swaption(model,gsr_receiver,e,start,pay,ds,df,notional,coupons)
        if (p%status/=qf_ok.or.r%status/=qf_ok) error stop 'piecewise GSR calibration fixture'
        err(1)=max(err(1),maxval(abs([p%price,r%price,p%price,r%price]-prices)))
        err(2)=max(err(2),maxval(abs(p%expiry_variance-v)))
        err(3)=max(err(3),maxval(abs(gsr_terminal_state_mean(model,e,horizon)-means)))
        err(4)=max(err(4),maxval(abs(prices(1:2)-prices(3:4))))
        if (abs(p%price-r%price-p%payer_swap_pv)>1.e-12_dp) error stop 'payer/receiver parity'
        if (regime==1.and.all(coupons>=0)) then
            hw=hw_jamshidian_swaption(hw_short_rate(kappa(1),sigma(1)),gsr_payer,e,start,pay,ds,df,notional,coupons)
            if (hw%status/=qf_ok) error stop 'constant case Jamshidian'
            err(5)=max(err(5),abs(hw%price-p%price))
        end if
        deallocate(pay,df,coupons)
    end do
    close(u)
    print '(i0,a,5es14.6)',n,' QuantLib cases: price, variance, terminal state mean, horizon gap, HW limit ',err
    if (any(err>[2.e-6_dp,1.e-13_dp,1.e-12_dp,2.e-6_dp,2.e-10_dp])) error stop 'GSR direct parity'

    model=make_gsr_model([1._dp,2.25_dp],[0._dp,.13_dp,.04_dp],[.010_dp,.018_dp,.006_dp])
    frozen=make_gsr_model([1._dp],[0._dp,.13_dp],[.010_dp,.018_dp])
    vref=.00030305873807425583_dp
    if (abs(gsr_variance(model,1.75_dp)-vref)>1.e-16_dp) error stop 'GSR variance'
    if (abs(gsr_variance(model,1._dp)-.0001_dp)>1.e-16_dp) error stop 'variance at knot'
    if (abs(gsr_variance(model,1+1._dp/365)-.000100816147639_dp)>1.e-15_dp) error stop 'first step after knot'
    if (abs(gsr_loading(model,1.75_dp,4._dp)-2.067885227793_dp)>1.e-12_dp) error stop 'load across post-expiry knot'
    rate=.035_dp
    df4=exp(-rate*times)
    p=gsr_swaption(model,gsr_payer,1.75_dp,2._dp,times,exp(-2*rate),df4,100._dp,[2._dp,2._dp,2._dp,2._dp])
    r=gsr_swaption(model,gsr_receiver,1.75_dp,2._dp,times,exp(-2*rate),df4,100._dp,[2._dp,2._dp,2._dp,2._dp])
    approximation=gsr_swaption(frozen,gsr_payer,1.75_dp,2._dp,times,exp(-2*rate),df4,100._dp,[2._dp,2._dp,2._dp,2._dp])
    if (p%status/=qf_ok.or.r%status/=qf_ok.or.approximation%status/=qf_ok) error stop 'independent GSR fixture'
    if (abs(p%price-.780654227206_dp)>1.e-11_dp.or.abs(r%price-1.618310845651_dp)>1.e-11_dp) &
        error stop 'forward starting single curve'
    if (abs(approximation%price-.711026884021_dp)>1.e-11_dp) error stop 'post-expiry freeze controlled comparison'
    if (.not.p%has_boundary.or.abs(p%expiry_boundary-.270298234117_dp)>1.e-12_dp) error stop 'expiry measure boundary'
    if (maxval(abs(p%expiry_boundary+sqrt(p%expiry_variance)*gsr_loading(model,1.75_dp,[5._dp,30._dp])- &
                   [.321207152375_dp,.552148552761_dp]))>1.e-12_dp) error stop 'numeraire exercise point'
    check=gsr_swaption(model,gsr_payer,1._dp,2._dp,times,exp(-2*rate),df4,100._dp,[2._dp,2._dp,2._dp,2._dp])
    if (check%status/=qf_ok.or.abs(check%price-.271843151221_dp)>1.e-11_dp) error stop 'swaption at regime change'

    rate=-.005_dp
    df4=exp(-rate*times)
    p=gsr_swaption(model,gsr_payer,1.75_dp,2._dp,times,exp(-2*rate),df4,100._dp,[.1_dp,.1_dp,.1_dp,.1_dp])
    r=gsr_swaption(model,gsr_receiver,1.75_dp,2._dp,times,exp(-2*rate),df4,100._dp,[.1_dp,.1_dp,.1_dp,.1_dp])
    if (p%status/=qf_ok.or.r%status/=qf_ok) error stop 'negative-rate fixture'
    if (abs(p%price-.697398016756_dp)>1.e-11_dp.or.abs(r%price-2.119069998849_dp)>1.e-11_dp) error stop 'negative rates'
    zero_vol=make_gsr_model([1._dp,2.25_dp],[0._dp,.13_dp,.04_dp],[0._dp,0._dp,0._dp])
    p=gsr_swaption(zero_vol,gsr_payer,1.75_dp,2._dp,times,exp(-2*rate),df4,100._dp,[.1_dp,.1_dp,.1_dp,.1_dp])
    if (p%status/=qf_ok.or.p%price/=0.or.p%has_boundary) error stop 'deterministic payer'
    r=gsr_swaption(zero_vol,gsr_receiver,1.75_dp,2._dp,times,exp(-2*rate),df4,100._dp,[.1_dp,.1_dp,.1_dp,.1_dp])
    if (r%status/=qf_ok.or.r%price/=-r%payer_swap_pv.or.r%has_boundary) error stop 'deterministic receiver'
    check=gsr_swaption(model,gsr_receiver,1.75_dp,2._dp,times,exp(-2*rate),df4,100._dp,[.1_dp,-.1_dp,.1_dp,.1_dp])
    if (check%status/=qf_invalid) error stop 'multiple cashflow sign changes not supported'
end program test_gsr_swaption
