program test_fd_g2_swaption
    use qf_equity, only: dp,qf_ok
    use qf_g2_rates, only: g2_short_rate,g2_swaption,g2_swaption_result
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption, only: hw_payer,hw_receiver
    use qf_fd_hw_swaption, only: hw_fd_swaption,hw_fd_swaption_result
    use qf_fd_g2_swaption
    implicit none
    type(g2_short_rate) :: model
    type(hw_fd_swaption_result) :: opt,one,coarse
    type(g2_swaption_result) :: exact
    real(dp) :: t(5),d(5),ac(4),k,p(2,2),err(2),ana,eur,k0,rough,refined
    integer :: u,n,c,j,side,l,m,es(3)
    open(newunit=u,file='fixtures/fd_g2_swaption.txt',status='old',action='read')
    read(u,*) n
    err=0
    ana=0
    rough=0
    refined=0
    do c=1,n
        read(u,*) model%a,model%sigma,model%b,model%eta,model%rho
        read(u,*) t
        read(u,*) d
        read(u,*) ac
        do j=1,2
            read(u,*) k,p
            do l=1,2
                side=merge(hw_payer,hw_receiver,l==1)
                do m=1,2
                    es=[1,2,4]
                    opt=g2_fd_swaption(model,side,t,d,ac,es(:2*m-1),k,181,260)
                    if (opt%status/=qf_ok) error stop 'ADI rollback'
                    err(m)=max(err(m),abs(100*opt%price-p(l,m)))
                    if (m==1) then
                        eur=opt%price
                        if (k<0) cycle
                        exact=g2_swaption(model,side,t(1),t(1),t(2:),d(1),d(2:),1._dp,k*ac)
                        if (exact%status/=qf_ok) error stop 'G2 exact'
                        ana=max(ana,100*abs(opt%price-exact%price))
                        coarse=g2_fd_swaption(model,side,t,d,ac,[1],k,61,80)
                        if (coarse%status/=qf_ok) error stop 'G2 coarse'
                        rough=max(rough,100*abs(coarse%price-exact%price))
                        if (c==2.and.l==1) then
                            coarse=g2_fd_swaption(model,side,t,d,ac,[1],k,261,400)
                            if (coarse%status/=qf_ok) error stop 'G2 refined'
                            refined=100*abs(coarse%price-exact%price)
                            if (refined>100*abs(opt%price-exact%price)+2.e-4_dp) error stop 'G2 refinement'
                        end if
                    else
                        if (opt%price<eur-1.e-5_dp) error stop 'exercise premium'
                    end if
                end do
            end do
        end do
    end do
    close(u)
    print '(i0,a,4es14.6)',8*n,' QuantLib prices: European, Bermudan, exact fine/coarse (per 100) ',err,ana,rough
    print '(a,es14.6)','Refined European analytic error per 100 ',refined
    if (maxval(err)>.009_dp.or.ana>.003_dp.or.ana>rough/2) error stop 'ADI reference error'
    model=g2_short_rate(.11_dp,.02_dp,.11_dp,.014_dp,-.6_dp)
    k0=sqrt(model%sigma**2+model%eta**2+2*model%rho*model%sigma*model%eta)
    opt=g2_fd_swaption(model,hw_payer,t,d,ac,[1,4],.025_dp,121,200)
    one=hw_fd_swaption(hw_short_rate(model%a,k0),hw_payer,t,d,ac,[1,4],.025_dp,485,200)
    if (opt%status/=qf_ok.or.one%status/=qf_ok.or.abs(opt%price-one%price)>1.e-13_dp) &
        error stop 'equal reversion one-factor collapse'
end program test_fd_g2_swaption
