program test_gsr_dual_curve
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_gsr
    implicit none
    type(gsr_model) :: model
    type(gsr_term_coupon), allocatable :: flt(:)
    type(gsr_term_coupon) :: one(1)
    type(gsr_bermudan_result) :: b,r,single
    real(dp), allocatable :: e(:),pay(:),df(:),cash(:)
    integer, allocatable :: kf(:),kt(:)
    real(dp) :: knots(2),kappa(3),sigma(3),nominal,price,err(2),paydf,dv
    integer :: u,ncases,c,ne,n,m,j,side
    open(newunit=u,file='fixtures/gsr_dual_curve.txt',status='old',action='read')
    read(u,*) ncases
    err=0
    do c=1,ncases
        read(u,*) ne,n,m,side,nominal,price
        allocate(e(ne),kf(ne),kt(ne),pay(n),df(n),cash(n),flt(m))
        read(u,*) knots
        read(u,*) kappa
        read(u,*) sigma
        read(u,*) e
        read(u,*) kf
        read(u,*) kt
        do j=1,n
            read(u,*) pay(j),df(j),cash(j)
        end do
        do j=1,m
            read(u,*) flt(j)
        end do
        model=make_gsr_model(knots,kappa,sigma)
        b=gsr_dual_curve_swaption(model,side,e,kf,kt,pay,df,cash,nominal,flt,2401)
        if (b%status/=qf_ok.or.b%price<b%last_exercise_only) error stop 'dual-curve quote'
        if (ne==1.and.b%early_exercise_premium/=0) error stop 'European limit'
        j=merge(1,2,ne==1)
        err(j)=max(err(j),abs(b%price-price))
        deallocate(e,kf,kt,pay,df,cash,flt)
    end do
    close(u)
    print '(i0,a,2es14.6)',ncases,' dual-curve QuantLib cases, European and Bermudan errors ',err
    if (any(err>[5.e-5_dp,1.5e-4_dp])) error stop 'dual-curve QuantLib parity'

    ! Payment follows index maturity; the forward ratio alone does not fix the payoff's PV.
    paydf=exp(-.025_dp*7.2_dp)
    one(1)=gsr_term_coupon(1.2_dp,6.2_dp,7.2_dp,exp(-.038_dp*1.2_dp),exp(-.038_dp*6.2_dp),paydf, &
                          5._dp,4.9_dp,.002_dp)
    model=make_gsr_model([real(dp)::],[.03_dp],[.06_dp])
    b=gsr_dual_curve_swaption(model,gsr_payer,[1._dp],[1],[1],[7.2_dp],[paydf],[21._dp],100._dp,one,8001)
    r=gsr_dual_curve_swaption(model,gsr_receiver,[1._dp],[1],[1],[7.2_dp],[paydf],[21._dp],100._dp,one,8001)
    if (b%status/=qf_ok.or.r%status/=qf_ok) error stop 'payment-lag independent fixture'
    if (max(abs(b%price-10.186805583741993_dp),abs(r%price-11.116800635008019_dp))>1.e-5_dp) &
        error stop 'payment lag analytic benchmark'
    print '(a,2f14.8)','Independent delayed-payment payer and receiver: ',b%price,r%price
    model=make_gsr_model([real(dp)::],[.03_dp],[0._dp])
    b=gsr_dual_curve_swaption(model,gsr_payer,[1._dp],[1],[1],[7.2_dp],[paydf],[21._dp],100._dp,one)
    dv=paydf*(100*4.9_dp*((exp(.038_dp*5)-1)/5+.002_dp)-21)
    if (b%status/=qf_ok.or.abs(b%price-max(0._dp,dv))>1.e-12_dp) error stop 'deterministic curve and spread'

    ! When index maturity equals payment and both curves match, terms telescope.
    paydf=exp(-.025_dp*2)
    one(1)=gsr_term_coupon(1._dp,2._dp,2._dp,exp(-.025_dp),paydf,paydf,1._dp,1._dp,0._dp)
    model=make_gsr_model([real(dp)::],[.03_dp],[.016_dp])
    b=gsr_dual_curve_swaption(model,gsr_payer,[.9_dp],[1],[1],[2._dp],[paydf],[2.5_dp],100._dp,one,4801)
    single=gsr_bermudan_swaption(model,gsr_payer,[.9_dp],[1._dp],[1],[2._dp],[exp(-.025_dp)], &
                                [paydf],100._dp,[2.5_dp])
    if (b%status/=qf_ok.or.single%status/=qf_ok.or.abs(b%price-single%price)>2.e-6_dp) &
        error stop 'single-curve reduction'
    b=gsr_dual_curve_swaption(model,gsr_payer,[1.01_dp],[1],[1],[2._dp],[paydf],[2.5_dp],100._dp,one)
    if (b%status/=qf_invalid) error stop 'coupon starts before exercise'
end program test_gsr_dual_curve
