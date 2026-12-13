program test_cds_curve
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_ois, only: make_ois_curve,ois_discount_curve
    use qf_midpoint_cds, only: cds_cash_settlement
    use qf_cds_curve
    use qf_risky_bond, only: risky_bond_result,price_risky_bond,bond_survival_reference_day
    implicit none
    type(cds_curve_quote), allocatable :: q(:)
    type(cds_curve_quote) :: holdout,original
    type(cds_curve_result) :: fit
    type(ois_discount_curve) :: disc
    type(risky_bond_result) :: bond
    integer :: u,n,i,j,m,ref,last,flows,code
    real(dp) :: r,rr,sp,max_h,max_s,max_q
    real(dp), allocatable :: h(:),s(:)

    open(newunit=u,file='fixtures/cds_curve.txt',status='old',action='read')
    read(u,*) n
    max_h=0
    max_s=0
    max_q=0
    do i=1,n
        read(u,*) r,rr,ref,last,m
        allocate(q(m),h(m),s(m))
        do j=1,m
            read(u,*) q(j)%kind,q(j)%protection_start,q(j)%pillar,flows,q(j)%quote,q(j)%running_coupon, &
                      q(j)%cash%upfront_day,q(j)%cash%rebate_day,q(j)%cash%rebate_years,h(j),s(j)
            q(j)%last_day_inclusive=.true.
            allocate(q(j)%accrual(flows+1),q(j)%payment(flows))
            read(u,*) q(j)%accrual
            read(u,*) q(j)%payment
        end do
        disc=make_ois_curve([ref,last],[1._dp,exp(-r*(last-ref)/365)])
        fit=bootstrap_cds_curve(q,disc,rr)
        if (fit%status/=qf_ok) then
            print *,i,fit%failed_quote,fit%status,fit%zero_hazard_quote,fit%upper_hazard_quote
            error stop 'QuantLib panel did not fit'
        end if
        if (any(fit%dates(2:)/=q%pillar)) error stop 'pillar mismatch'
        max_h=max(max_h,maxval(abs(fit%hazard-h)))
        max_s=max(max_s,maxval(abs(fit%survival(2:)-s)))
        max_q=max(max_q,maxval(abs(fit%residual)))
        deallocate(q,h,s)
    end do
    close(u)
    print '(i0,a,3es12.4)',n,' QuantLib credit curves; max hazard, survival, quote residual ',max_h,max_s,max_q
    if (max_h>5.e-11_dp.or.max_s>5.e-11_dp.or.max_q>8.e-14_dp) error stop 'QuantLib curve mismatch'

    ! Independent 90-day schedule, generated from 1% and 4% ACT/365F hazard.
    allocate(q(2))
    q(1)%protection_start=ref
    q(1)%accrual=[(ref+90*j,j=0,4)]
    q(1)%payment=q(1)%accrual(2:)
    q(1)%quote=.005944828295153039_dp
    q(2)%kind=cds_quote_upfront
    q(2)%protection_start=ref
    q(2)%accrual=[(ref+90*j,j=0,8)]
    q(2)%payment=q(2)%accrual(2:)
    q(2)%quote=.008668121194592036_dp
    q(2)%running_coupon=.01_dp
    q(2)%cash=cds_cash_settlement(ref+3,0,0._dp,0._dp)
    disc=make_ois_curve(ref+[0,800],[1._dp,exp(-.037_dp*800/365)])
    fit=bootstrap_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_ok.or.any(abs(fit%hazard-[.01_dp,.04_dp])>3.e-13_dp)) error stop 'mixed independently'
    holdout=q(1)
    holdout%accrual=[(ref+90*j,j=0,6)]
    holdout%payment=holdout%accrual(2:)
    call implied_cds_quote(holdout,disc,fit%curve,.4_dp,sp,code)
    if (code/=qf_ok.or.abs(sp-.0117235103067578_dp)>3.e-13_dp) error stop 'held-out CDS'
    bond=price_risky_bond(ref,ref,ref+[180,360,540,720],[2._dp,2._dp,2._dp,2._dp], &
                         100._dp,100._dp,.4_dp,disc,fit%curve)
    if (bond%status/=qf_ok.or.abs(bond%npv-97.796021060001_dp)>5.e-11_dp) error stop 'shared risky bond curve'

    fit=bootstrap_cds_curve(q,disc,.2_dp)
    if (fit%status/=qf_ok.or.abs(fit%survival(3)-.963805012176349_dp)>5.e-12_dp) error stop 'low recovery'
    fit=bootstrap_cds_curve(q,disc,.6_dp)
    if (fit%status/=qf_ok.or.abs(fit%survival(3)-.928243378628142_dp)>5.e-12_dp) error stop 'high recovery'

    original=q(1)
    q(1)%kind=cds_quote_upfront
    q(1)%running_coupon=.01_dp
    q(1)%cash%upfront_day=ref+3
    q(1)%quote=-.00394578432918555_dp
    q(2)%running_coupon=.05_dp
    q(2)%quote=-.06687137176458693_dp
    fit=bootstrap_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_ok.or.any(abs(fit%hazard-[.01_dp,.04_dp])>3.e-13_dp)) error stop 'negative upfront quotes'

    q(1)=original
    q(2)%running_coupon=.01_dp
    q(2)%quote=-.01328084092653389_dp
    fit=bootstrap_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_ok.or.fit%hazard(2)/=0) error stop 'valid zero hazard boundary'
    q(2)%quote=-.015_dp
    fit=bootstrap_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_outside_bounds.or.fit%failed_quote/=2) error stop 'infeasible quote'
    if (abs(fit%zero_hazard_quote+.01328084092653389_dp)>1.e-13_dp) error stop 'zero hazard bound'
    if (bond_survival_reference_day(fit%curve)/=0) error stop 'do not expose a partial fit as calibrated'

    q(2)%payment(8)=ref+719
    q(2)%pillar=ref+719
    fit=bootstrap_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_invalid.or.fit%failed_quote/=2) error stop 'pillar before accrual end'
    q(2)=q(1)
    fit=bootstrap_cds_curve(q,disc,.4_dp)
    if (fit%status/=qf_invalid.or.fit%failed_quote/=2) error stop 'duplicate pillar'
end program test_cds_curve
