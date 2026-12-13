program test_isda_cds_curve
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_ois, only: make_ois_curve,ois_discount_curve
    use qf_cds_curve
    use qf_isda_cds, only: price_isda_cds,isda_cds_result,cds_cash_settlement,cds_buyer
    use qf_risky_bond, only: bond_survival_probability,bond_survival_reference_day
    implicit none
    type(cds_curve_quote), allocatable :: q(:)
    type(cds_curve_quote) :: holdout
    type(cds_curve_result) :: fit
    type(ois_discount_curve) :: disc
    type(cds_cash_settlement) :: same_day_cash
    type(isda_cds_result) :: with_cash,without_cash
    integer :: u,n,i,j,m,no,ref,last,flows,code,rolls,total_holdouts,cash_day,rebate_day
    integer, allocatable :: pillars(:)
    real(dp) :: r,rr,v,up,sp,prob,rebate_years,err(6)
    real(dp), allocatable :: h(:),s(:)

    open(newunit=u,file='fixtures/isda_cds_curve.txt',status='old',action='read')
    read(u,*) n
    err=0
    rolls=0
    total_holdouts=0
    do i=1,n
        read(u,*) r,rr,ref,last,m,no
        allocate(q(m),h(m),s(m),pillars(m))
        do j=1,m
            read(u,*) q(j)%kind,q(j)%protection_start,pillars(j),flows,q(j)%quote,q(j)%running_coupon, &
                      q(j)%cash%upfront_day,q(j)%cash%rebate_day,q(j)%cash%rebate_years,h(j),s(j)
            q(j)%last_day_inclusive=.true.
            allocate(q(j)%accrual(flows+1),q(j)%payment(flows))
            read(u,*) q(j)%accrual
            read(u,*) q(j)%payment
            if (q(j)%payment(flows)>q(j)%accrual(flows+1)) rolls=rolls+1
            ! Do not supply QuantLib's pillar: compare against the one constructed by Fortran.
        end do
        disc=make_ois_curve([ref,last],[1._dp,exp(-r*(last-ref)/365)])
        fit=bootstrap_isda_cds_curve(q,disc,rr)
        if (fit%status/=qf_ok) then
            print *,i,fit%failed_quote,fit%status,fit%zero_hazard_quote,fit%upper_hazard_quote
            error stop 'QuantLib ISDA panel did not fit'
        end if
        if (any(fit%dates(2:)/=pillars)) error stop 'ISDA pillar mismatch'
        err(1)=max(err(1),maxval(abs(fit%hazard-h)))
        err(2)=max(err(2),maxval(abs(fit%survival(2:)-s)))
        err(3)=max(err(3),maxval(abs(fit%residual)))
        do j=1,no
            read(u,*) holdout%protection_start,flows,cash_day,rebate_day,rebate_years,up,sp,prob
            allocate(holdout%accrual(flows+1),holdout%payment(flows))
            read(u,*) holdout%accrual
            read(u,*) holdout%payment
            holdout%last_day_inclusive=.true.
            holdout%cash%upfront_day=cash_day
            holdout%cash%rebate_day=rebate_day
            holdout%cash%rebate_years=rebate_years
            holdout%kind=cds_quote_upfront
            holdout%running_coupon=.01_dp
            call implied_isda_cds_quote(holdout,disc,fit%curve,rr,v,code)
            if (code/=qf_ok) error stop 'held-out ISDA upfront'
            err(4)=max(err(4),abs(v-up))
            holdout%kind=cds_quote_running
            call implied_isda_cds_quote(holdout,disc,fit%curve,rr,v,code)
            if (code/=qf_ok) error stop 'held-out ISDA running'
            err(5)=max(err(5),abs(v-sp))
            err(6)=max(err(6),abs(bond_survival_probability(fit%curve,holdout%accrual(flows+1))-prob))
            deallocate(holdout%accrual,holdout%payment)
            total_holdouts=total_holdouts+1
        end do
        deallocate(q,h,s,pillars)
    end do
    close(u)
    print '(i0,a,i0,a,i0,a)',n,' QuantLib ISDA curves, ',total_holdouts,' held-out CDSs, ',rolls,' rolled final payments'
    print '(a,6es13.5)','Max errors (hazard, survival, residual, holdout upfront/spread/survival): ',err
    if (any(err>[5.e-11_dp,5.e-11_dp,8.e-14_dp,5.e-11_dp,5.e-11_dp,5.e-11_dp])) error stop 'QuantLib ISDA curve mismatch'
    if (total_holdouts<1.or.rolls<1) error stop 'missing holdouts or rolled payments'

    ! Independent quadrature: final payment on day 92, adjusted-payout pillar 93.
    allocate(q(2))
    disc=make_ois_curve(ref+[0,200],[1._dp,exp(-.03_dp*200/365)])
    q(1)%kind=cds_quote_upfront
    q(1)%protection_start=ref+1
    q(1)%accrual=ref+[0,90]
    q(1)%payment=ref+[92]
    q(1)%running_coupon=.01_dp
    q(1)%cash%upfront_day=ref+3
    q(1)%quote=-.0017435809102813063_dp
    q(2)%protection_start=ref+1
    q(2)%accrual=ref+[0,90,180]
    q(2)%payment=ref+[92,180]
    q(2)%quote=.05801502455451559_dp
    fit=bootstrap_isda_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_ok) error stop 'independent mixed ISDA curve'
    if (any(fit%dates/=ref+[0,93,181])) error stop 'rolled-payment pillar'
    if (any(abs(fit%hazard-[.005_dp,.2_dp])>1.e-12_dp)) error stop 'independent hazards'
    if (any(abs(fit%survival(2:)-[.9987268385558553_dp,.9517116766872663_dp])>1.e-13_dp)) error stop 'survival at pillars'
    holdout=q(2)
    holdout%accrual=ref+[0,90,120]
    holdout%payment=ref+[92,120]
    call implied_isda_cds_quote(holdout,disc,fit%curve,.4_dp,v,code)
    if (code/=qf_ok.or.abs(v-.0287500603816251_dp)>1.e-13_dp) error stop 'correct day-120 spread'
    if (abs(bond_survival_probability(fit%curve,ref+120)-.9840599163828307_dp)>1.e-13_dp) error stop 'day-120 survival'

    holdout%kind=cds_quote_upfront
    holdout%running_coupon=.01_dp
    holdout%cash%upfront_day=ref+3
    call implied_isda_cds_quote(holdout,disc,fit%curve,.4_dp,v,code)
    if (code/=qf_ok.or.abs(v-.006187055578445628_dp)>1.e-13_dp) error stop 'correct day-120 upfront'
    holdout%kind=cds_quote_running

    ! Reference-date cash can be included independently of the protection-cutoff coupon.
    same_day_cash=cds_cash_settlement(ref,ref,.012_dp,31._dp/360)
    without_cash=price_isda_cds(ref+1,ref+[-90,1,90],ref+[1,90],1._dp,.01_dp,.4_dp,disc,fit%curve, &
                                cds_buyer,cash=same_day_cash)
    with_cash=price_isda_cds(ref+1,ref+[-90,1,90],ref+[1,90],1._dp,.01_dp,.4_dp,disc,fit%curve, &
                             cds_buyer,cash=same_day_cash,include_cutoff_cash=.true.)
    if (with_cash%status/=qf_ok.or.without_cash%status/=qf_ok) error stop 'same-day CDS cash'
    if (without_cash%upfront_pv/=0.or.without_cash%rebate_pv/=0) error stop 'same-day cash must default to excluded'
    if (abs(with_cash%upfront_pv+.012_dp)>1.e-15_dp) error stop 'same-day upfront PV'
    if (abs(with_cash%rebate_pv-.01_dp*31/360)>1.e-15_dp) error stop 'same-day rebate PV'
    if (with_cash%scheduled_premium_pv/=without_cash%scheduled_premium_pv) error stop 'coupon cutoff changed'

    q(1)%pillar=ref+92
    fit=bootstrap_isda_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_ok) error stop 'explicit alternate pillar did not fit'
    call implied_isda_cds_quote(holdout,disc,fit%curve,.4_dp,v,code)
    if (code/=qf_ok.or.abs(v-.0293954566225466_dp)>1.e-13_dp) error stop 'alternate node hides holdout error'
    q(1)%pillar=0

    q(2)%quote=.0015405036446944214_dp
    fit=bootstrap_isda_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_ok) print '(2i4,3es24.15)',fit%status,fit%failed_quote,fit%zero_hazard_quote, &
                                              q(2)%quote,fit%zero_hazard_quote-q(2)%quote
    if (fit%status/=qf_ok) error stop 'valid zero ISDA hazard boundary'
    if (fit%hazard(2)/=0) error stop 'second hazard must be zero'
    q(2)%quote=.001_dp
    fit=bootstrap_isda_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_outside_bounds.or.fit%failed_quote/=2) error stop 'reject negative required ISDA hazard'
    if (bond_survival_reference_day(fit%curve)/=0) error stop 'do not expose a partially fit curve'
    q(1)%pillar=ref+90 ! Survival at day 91 is also needed for the rolled day-92 payment.
    fit=bootstrap_isda_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_invalid.or.fit%failed_quote/=1) error stop 'pillar before coupon survival horizon'
    q(1)%pillar=0
    q(1)%settles_accrual=.false.
    fit=bootstrap_isda_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_invalid.or.fit%failed_quote/=1) error stop 'unsupported ISDA accrual convention'
end program test_isda_cds_curve
