program test_isda_cds
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_risky_bond, only: bond_survival_curve,make_bond_survival_curve
    use qf_isda_cds
    implicit none
    type(ois_discount_curve) :: disc
    type(bond_survival_curve) :: surv
    type(isda_cds_result) :: p,x
    type(cds_cash_settlement) :: cash
    integer :: u,n,i,nd(4),ns(4),ref,ps,side,half,piece,basis,last,inc,accrual(4),payment(3)
    real(dp) :: df(4),s(4),ret(8),actual(8),mx(8),rr
    real(dp), parameter :: face=1.e7_dp, coupon=.0125_dp

    open(newunit=u,file='fixtures/isda_cds.txt',status='old',action='read')
    read(u,*) n,nd,ns
    ref=nd(1)
    mx=0
    do i=1,n
        read(u,*) ps,side,half,piece,basis,last,inc,cash%upfront_day,cash%upfront_fraction, &
                  cash%rebate_day,cash%rebate_years,rr,df,s,ret
        read(u,*) accrual,payment
        disc=make_ois_curve(nd,df)
        surv=make_bond_survival_curve(ns,s)
        p=price_isda_cds(ps,accrual,payment,face,coupon,rr,disc,surv,side,basis,last==1,inc==1,cash,half==1,piece==1)
        if (p%status/=qf_ok) then
            print *,i,p%status
            error stop 'ISDA pricing status'
        end if
        actual=[p%npv,p%protection_pv,p%premium_pv,p%upfront_pv,p%rebate_pv,p%premium_leg_bps,p%fair_spread,p%fair_upfront]
        if (cash%upfront_day==ref.and.inc==0) then
            if (.not.ieee_is_nan(p%fair_upfront)) error stop 'excluded fair upfront'
            actual(8)=0
        end if
        mx=max(mx,abs(actual-ret))
        if (abs(p%premium_pv-p%scheduled_premium_pv-p%default_accrual_pv)>3.e-10_dp) error stop 'premium components'
    end do
    close(u)
    print '(i0,a,8es12.4)',n,' QuantLib ISDA CDS cases, max errors ',mx
    if (any(mx>[8.e-8_dp,8.e-8_dp,8.e-8_dp,1.e-9_dp,1.e-9_dp,7.e-10_dp,1.e-13_dp,1.e-13_dp])) &
        error stop 'QuantLib pricing comparison'

    ! One coupon with exact cancellation: benchmark expectations from analytic integration.
    cash=cds_cash_settlement(ref+3,0,0._dp,0._dp)
    disc=make_ois_curve(ref+[0,91],[1._dp,exp(.02_dp*91/365)])
    surv=make_bond_survival_curve(ref+[0,91],[1._dp,exp(-.02_dp*91/365)])
    p=price_isda_cds(ref,ref+[0,90],ref+[90],face,.01_dp,.4_dp,disc,surv,cds_buyer,cash=cash)
    if (p%status/=qf_ok.or.abs(p%npv-4525.357648921982_dp)>1.e-8_dp) error stop 'zero exponent finite limit'
    if (abs(10000*p%fair_spread-118.05543729634608_dp)>1.e-9_dp) error stop 'zero exponent fair spread'
    cash%upfront_fraction=p%fair_upfront
    x=price_isda_cds(ref,ref+[0,90],ref+[90],face,.01_dp,.4_dp,disc,surv,cds_buyer,cash=cash)
    if (abs(x%npv)>1.e-8_dp) error stop 'zero PV at fair upfront'
    cash%upfront_fraction=0
    x=price_isda_cds(ref,ref+[0,90],ref+[90],face,.01_dp,.4_dp,disc,surv,cds_buyer,cash=cash,half_day_bias=.false.)
    if (abs(x%npv-4526.03497008_dp)>1.e-8_dp) error stop 'NoBias analytic'

    ! Distinct credit and discount knots: independent segment-wise quadrature.
    disc=make_ois_curve(ref+[0,28,91],[1._dp,exp(-.02_dp*28/365),exp(-(.02_dp*28+.065_dp*63)/365)])
    surv=make_bond_survival_curve(ref+[0,61,91],[1._dp,exp(-.01_dp*61/365),exp(-(.01_dp*61+.08_dp*30)/365)])
    x=price_isda_cds(ref,ref+[0,90],ref+[90],face,.01_dp,.4_dp,disc,surv,cds_buyer,cash=cash,exact_integration=.true.)
    if (x%status/=qf_ok.or.abs(x%npv-22927.8323879547_dp)>1.e-7_dp) error stop 'distinct nodes analytic'

    ! Deliberate compatibility differences, verified in pinned QuantLib.
    disc=make_ois_curve(ref+[0,3651],[1._dp,exp(.05_dp*3651/365)])
    surv=make_bond_survival_curve(ref+[0,3651],[1._dp,exp(-.0025_dp*3651/365)])
    p=price_isda_cds(ref,ref+[0,3650],ref+[3650],face,.01_dp,.4_dp,disc,surv,cds_buyer)
    x=price_isda_cds(ref,ref+[0,3650],ref+[3650],face,.01_dp,.4_dp,disc,surv,cds_buyer,exact_integration=.true.)
    if (abs(p%protection_pv-191999.0825195317_dp)>1.e-7_dp) error stop 'signed Taylor branch'
    if (abs(x%protection_pv-192004.48341656313_dp)>1.e-7_dp) error stop 'exact negative exponent'
    disc=make_ois_curve(ref+[0,91],[1._dp,exp(-.03_dp*91/365)])
    surv=make_bond_survival_curve(ref+[0,1,91],exp(-[0._dp,.50_dp,.50_dp+.005_dp*90]/365))
    p=price_isda_cds(ref,ref+[0,90],ref+[90],face,.01_dp,.4_dp,disc,surv,cds_buyer)
    x=price_isda_cds(ref,ref+[0,90],ref+[90],face,.01_dp,.4_dp,disc,surv,cds_buyer,exact_integration=.true.)
    if (abs(p%protection_pv-15456.939293365687_dp)>1.e-7_dp) error stop 'compatibility cutoff'
    if (abs(x%protection_pv-15486.58741390015_dp)>1.e-7_dp) error stop 'exact start knot'
    p=price_isda_cds(ref,ref+[0,92],ref+[92],face,.01_dp,.4_dp,disc,surv,cds_buyer)
    if (p%status/=qf_outside_bounds) error stop 'curve coverage'
    p=price_isda_cds(ref,ref+[0,90],ref+[90],face,.01_dp,.4_dp,disc,surv,0)
    if (p%status/=qf_invalid) error stop 'side validation'
end program test_isda_cds
