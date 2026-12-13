program test_risky_bond
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_risky_bond
    implicit none
    type(bond_survival_curve) :: surv
    type(ois_discount_curve) :: disc
    type(risky_bond_result) :: p,nocredit,full
    integer :: n,count,u,i,j,start,settle,nodes(4),days(3),short(3)
    integer,allocatable :: payments(:)
    real(dp),allocatable :: cash(:)
    real(dp) :: rate,rec,prob(4),acc,values(8),mx(8),pv,s
    real(dp),parameter :: face=1.e6_dp
    open(newunit=u,file="fixtures/risky_bond.txt",status="old",action="read")
    read(u,*) count,n,nodes
    allocate(payments(n),cash(n))
    mx=0
    do i=1,count
        read(u,*) start,settle,rate,rec,prob,acc,values
        do j=1,n
            read(u,*) payments(j),cash(j)
        end do
        disc=make_ois_curve(nodes([1,4]),[1._dp,exp(-rate*real(nodes(4)-nodes(1),dp)/365)])
        surv=make_bond_survival_curve(nodes,prob)
        p=price_risky_bond(start,settle,payments,cash,face,100._dp,rec,disc,surv,acc)
        if (p%status/=qf_ok.or..not.p%has_price) error stop "QuantLib fixture status"
        mx=max(mx,abs([p%npv,p%settlement_value,p%dirty,p%clean,p%coupon_pv,p%principal_pv,p%recovery_pv, &
                       p%settlement_recovery]-values))
    end do
    close(u)
    if (any(mx>[5.e-9_dp,5.e-9_dp,1.e-11_dp,1.e-11_dp,5.e-9_dp,5.e-9_dp,5.e-9_dp,5.e-9_dp])) then
        print *,mx
        error stop "QuantLib or component mismatch"
    end if
    print '(i0,a,8es11.3)',count,' QuantLib risk and recovery cases, max errors ',mx

    ! Independent constant-intensity checks with zero rates, where midpoint recovery is exact.
    start=nodes(1)
    days=start+[0,365,730]
    short=start+[0,182,364]
    disc=make_ois_curve(days,[1._dp,1._dp,1._dp])
    surv=make_bond_survival_curve(days,exp(-.1_dp*[0._dp,1._dp,2._dp]))
    s=exp(-.2_dp)
    p=price_risky_bond(start,start,days(2:),[50._dp,50._dp],1000._dp,102._dp,.4_dp,disc,surv)
    pv=50*exp(-.1_dp)+1070*s+400*(1-s)
    if (p%status/=qf_ok.or.abs(p%npv-pv)>1.e-12_dp) error stop "constant hazard"
    full=price_risky_bond(start,start,days(2:),[0._dp,0._dp],1000._dp,100._dp,1._dp,disc,surv)
    if (full%status/=qf_ok.or.abs(full%npv-1000)>1.e-12_dp) error stop "full recovery"
    nocredit=price_risky_bond(start,start,days(2:),[50._dp,50._dp],1000._dp,100._dp,.4_dp,disc, &
                             make_bond_survival_curve(days,[1._dp,1._dp,1._dp]))
    if (nocredit%status/=qf_ok.or.nocredit%npv/=1100.or.nocredit%recovery_pv/=0) error stop "zero hazard"
    p=price_risky_bond(start,start+200,days(2:),[0._dp,0._dp],1000._dp,100._dp,1._dp,disc,surv)
    if (p%status/=qf_ok.or.abs(p%settlement_recovery-1000*(1-s))>1.e-12_dp) error stop "upstream interval convention"
    p=price_risky_bond(start,days(3),days(2:),[0._dp,0._dp],1000._dp,100._dp,1._dp,disc,surv)
    if (p%status/=qf_ok.or.p%has_price.or.p%settlement_value/=0) error stop "matured settlement"
    p=price_risky_bond(start,start,days(2:),[0._dp,0._dp],1000._dp,100._dp,1._dp,disc, &
                      make_bond_survival_curve(days,[1._dp,.9_dp,.95_dp]))
    if (p%status/=qf_invalid) error stop "increasing survival"
    p=price_risky_bond(start,start,days(2:),[0._dp,0._dp],1000._dp,100._dp,1._dp,disc, &
                      make_bond_survival_curve(short,[1._dp,.9_dp,.8_dp]))
    if (p%status/=qf_outside_bounds) error stop "coverage"
end program test_risky_bond
