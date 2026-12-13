program test_fd_hw_swaption
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption, only: hw_payer,hw_receiver,hw_jamshidian_swaption,hw_swaption_result
    use qf_fd_hw_swaption
    implicit none
    type(hw_short_rate) :: model
    type(hw_fd_swaption_result) :: opt
    type(hw_swaption_result) :: exact
    real(dp) :: t(5),d(5),ac(4),k,p(2,2),err(2),ana,eur,det,stress(2)
    real(dp), parameter :: oracle(2)=[17.360567383784602_dp,.0017759831017833477_dp]
    integer :: u,n,c,j,side,l,m,es(3)
    open(newunit=u,file='fixtures/fd_hw_swaption.txt',status='old',action='read')
    read(u,*) n
    err=0
    ana=0
    do c=1,n
        read(u,*) model%mean_reversion,model%volatility
        read(u,*) t
        read(u,*) d
        read(u,*) ac
        do j=1,4
            read(u,*) k,p
            do l=1,2
                side=merge(hw_payer,hw_receiver,l==1)
                do m=1,2
                    es=[1,2,4]
                    opt=hw_fd_swaption(model,side,t,d,ac,es(:2*m-1),k,1601,1200)
                    if (opt%status/=qf_ok) error stop 'FD rollback'
                    if (c==8.and.j==1.and.m==1) then
                        stress(l)=100*opt%price
                    else
                        err(m)=max(err(m),abs(100*opt%price-p(l,m)))
                    end if
                    if (m==1) then
                        eur=opt%price
                        if (k<0) cycle
                        exact=hw_jamshidian_swaption(model,side,t(1),t(1),t(2:),d(1),d(2:),1._dp,k*ac)
                        if (exact%status/=qf_ok) error stop 'Jamshidian'
                        ana=max(ana,100*abs(opt%price-exact%price))
                    else
                        if (opt%price<eur-1.e-6_dp) error stop 'exercise premium'
                    end if
                end do
            end do
        end do
    end do
    close(u)
    print '(i0,a,3es14.6)',16*n-2,' QuantLib prices: European, Bermudan, exact European (per 100) ',err,ana
    if (max(maxval(err),ana)>3.e-4_dp) error stop 'FD reference error'
    print '(a,2es16.8)','Rare-payoff independent stress: payer and receiver ',stress
    if (any(abs(stress-oracle)>1.e-6_dp)) error stop 'independent negative-coupon stress'
    model=hw_short_rate(0._dp,0._dp)
    k=-.04_dp
    es=[1,2,4]
    opt=hw_fd_swaption(model,hw_payer,t,d,ac,es,k)
    det=0
    do j=1,3
        l=es(j)
        det=max(det,d(l)-d(5)-k*dot_product(ac(l:),d(l+1:)))
    end do
    if (opt%status/=qf_ok.or.abs(opt%price-det)>1.e-14_dp) error stop 'deterministic limit'
    opt=hw_fd_swaption(model,hw_payer,t,d,ac,[2,1],k)
    if (opt%status/=qf_invalid) error stop 'unsorted exercise dates'
end program test_fd_hw_swaption
