program test_midpoint_cds
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_risky_bond, only: bond_survival_curve,make_bond_survival_curve
    use qf_midpoint_cds
    implicit none
    type(ois_discount_curve) :: disc
    type(bond_survival_curve) :: surv
    type(midpoint_cds_result) :: r,z
    type(cds_cash_settlement) :: cash
    integer :: u,i,n,ref,nodes(4),today,ps,side,sa,pad,basis,last,accrual(4),pay(3)
    real(dp) :: rate,rr,s(4),target(8),mx(8),prot,ann
    real(dp), parameter :: notional=1.e7_dp,k=.0125_dp

    open(newunit=u,file='fixtures/midpoint_cds.txt',status='old',action='read')
    read(u,*) n,nodes
    ref=nodes(1)
    mx=0
    do i=1,n
        read(u,*) today,ps,side,sa,pad,rate,rr,s,basis,last, &
                  cash%upfront_day,cash%upfront_fraction,cash%rebate_day,cash%rebate_years,target
        read(u,*) accrual,pay
        disc=make_ois_curve(nodes([1,4]),[1._dp,exp(-rate*(nodes(4)-ref)/365)])
        surv=make_bond_survival_curve(nodes,s)
        r=price_midpoint_cds(today,ps,accrual,pay,notional,k,rr,disc,surv,side,sa==1,pad==1,basis,last/=0,cash=cash)
        if (r%status/=qf_ok) then
            print *,i,r%status
            error stop 'fixture status'
        end if
        mx=max(mx,abs([r%npv,r%protection_pv,r%premium_pv,r%upfront_pv,r%rebate_pv,r%premium_leg_bps, &
                      r%fair_spread,r%fair_upfront]-target))
        z=price_midpoint_cds(today,ps,accrual,pay,notional,k,rr,disc,surv,-side,sa==1,pad==1,basis,last/=0,cash=cash)
        if (z%npv/=-r%npv.or.z%fair_spread/=r%fair_spread.or.z%fair_upfront/=r%fair_upfront) &
            error stop 'buyer/seller mirror'
    end do
    close(u)
    print '(i0,a,8es11.3)',n,' QuantLib CDS cases, max errors ',mx
    if (any(mx>[5.e-9_dp,5.e-9_dp,5.e-9_dp,5.e-9_dp,5.e-9_dp,1.e-10_dp,1.e-13_dp,1.e-13_dp])) &
        error stop 'QuantLib mismatch'

    ! With zero rates and scheduled premium in full even after default, the
    ! protection PV telescopes and the premium annuity sums survival at period starts.
    disc=make_ois_curve(ref+[0,360,720],[1._dp,1._dp,1._dp])
    surv=make_bond_survival_curve(ref+[0,360,720],[1._dp,.8_dp,.64_dp])
    prot=.6_dp*notional*.36_dp
    ann=1.8_dp*notional
    r=price_midpoint_cds(ref,ref,ref+[0,360,720],ref+[360,720],notional,k,.4_dp,disc,surv,cds_buyer,.true.,.false.)
    if (abs(r%protection_pv-prot)>1.e-8_dp.or.abs(r%premium_pv+k*ann)>1.e-8_dp) error stop 'zero-rate closed form'
    if (abs(r%fair_spread-prot/ann)>1.e-14_dp.or..not.ieee_is_nan(r%fair_upfront)) error stop 'zero-rate par'
    r=price_midpoint_cds(ref,ref,ref+[0,360,720],ref+[360,720],notional,0._dp,.4_dp,disc,surv,cds_buyer,.true.,.true.)
    ann=(.80_dp+.64_dp+(.2_dp+.16_dp)/2)*notional
    if (r%status/=qf_ok.or.r%premium_pv/=0.or.abs(r%fair_spread-prot/ann)>1.e-14_dp) &
        error stop 'fair spread with zero running coupon'
    if (abs(r%net_running_bps+1.e-4_dp*ann)>1.e-9_dp) error stop 'analytical running bp'

    cash=cds_cash_settlement(ref,ref,-.01_dp,.1_dp)
    r=price_midpoint_cds(ref,ref,ref+[0,360],ref+[360],notional,k,.4_dp,disc,surv,cds_buyer,.true.,.true.,cash=cash)
    z=price_midpoint_cds(ref,ref,ref+[0,360],ref+[360],notional,k,.4_dp,disc,surv,cds_buyer,.true.,.true., &
                        include_reference_flows=.true.,cash=cash)
    if (r%upfront_pv/=0.or.r%rebate_pv/=0.or.abs(z%npv-r%npv-112500._dp)>1.e-8_dp) error stop 'same-day flows'
    cash%upfront_fraction=z%fair_upfront
    r=price_midpoint_cds(ref,ref,ref+[0,360],ref+[360],notional,k,.4_dp,disc,surv,cds_buyer,.true.,.true., &
                        include_reference_flows=.true.,cash=cash)
    if (abs(r%npv)>1.e-8_dp) error stop 'par upfront repricing'
    r=price_midpoint_cds(ref,ref,ref+[0,721],ref+[721],notional,k,.4_dp,disc,surv,cds_buyer,.true.,.true.)
    if (r%status/=qf_outside_bounds) error stop 'coverage'
    r=price_midpoint_cds(ref,ref,ref+[0,360],ref+[0],notional,k,.4_dp,disc,surv,cds_buyer,.true.,.true.)
    if (r%status/=qf_invalid) error stop 'payment not after accrual start'
end program test_midpoint_cds
