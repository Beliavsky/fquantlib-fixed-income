program test_bk_calibration
    use qf_equity, only: dp,qf_ok,qf_outside_bounds
    use qf_hw_callable, only: bk_short_rate
    use qf_bk_calibration
    implicit none
    type(bk_fit_result) :: fit,fitnoisy
    type(bk_swaption_quote), allocatable :: q(:)
    type(bk_short_rate) :: truth
    real(dp), allocatable :: t(:),d(:)
    integer, allocatable :: ex(:)
    integer :: u,n,c,ng,nq,nh,steps,i,m
    real(dp) :: pv,err(3)
    open(newunit=u,file='fixtures/bk_calibration.txt',status='old',action='read')
    read(u,*) n
    err=0
    do c=1,n
        read(u,*) ng,nq,nh,steps,truth%mean_reversion,truth%log_rate_volatility
        allocate(t(ng),d(ng),q(nq+nh))
        read(u,*) t
        read(u,*) d
        do i=1,nq+nh
            read(u,*) m,q(i)%side,q(i)%premium,q(i)%scale
            allocate(q(i)%times(m),q(i)%coupons(m),q(i)%exercise(m),ex(m))
            read(u,*) q(i)%times
            read(u,*) q(i)%coupons
            read(u,*) ex
            q(i)%exercise=ex/=0
            deallocate(ex)
            pv=bk_swaption_quote_price(truth,t,d,q(i),steps)
            err(1)=max(err(1),abs(pv-q(i)%premium))
        end do
        fit=bk_fit_swaptions(t,d,q(:nq),steps)
        if (fit%status/=qf_ok.or.fit%rank/=2.or.fit%at_bound) error stop 'BK fit'
        err(2)=max(err(2),abs(fit%model%mean_reversion-truth%mean_reversion), &
            abs(fit%model%log_rate_volatility-truth%log_rate_volatility))
        do i=nq+1,nq+nh
            pv=bk_swaption_quote_price(fit%model,t,d,q(i),steps)
            err(3)=max(err(3),abs(pv-q(i)%premium))
        end do
        do i=1,nq
            q(i)%premium=q(i)%premium+1.e-5_dp*cos(.74_dp*i)
        end do
        fitnoisy=bk_fit_swaptions(t,d,q(:nq),steps)
        if (fitnoisy%status/=qf_ok.or.fitnoisy%rank/=2.or.fitnoisy%scaled_rms>.003_dp) error stop 'noisy BK fit'
        fit=bk_fit_swaptions(t,1/d,q(:nq),steps)
        if (fit%status/=qf_outside_bounds) error stop 'reject nonpositive forward curve'
        deallocate(t,d,q)
    end do
    close(u)
    print '(i0,a,3es14.6)',n,' QuantLib BK panels: fixed model PV, parameter and held-out PV errors ',err
    if (any(err>[5.e-8_dp,1.e-4_dp,5.e-8_dp])) error stop 'QuantLib BK calibration comparison'
end program test_bk_calibration
