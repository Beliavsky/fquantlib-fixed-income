program test_cds_conversion
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use qf_equity, only: dp,qf_ok,qf_outside_bounds,qf_invalid
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_cds_conversion
    implicit none
    type(ois_discount_curve) :: discount
    type(cds_conversion_result) :: fwd,rev
    integer :: unit,n,ref,i,ps,settle,bounds(4),pay(3),one(2),one_pay(1)
    real(dp) :: rate,recovery,coupon,years,h,s,u,accr,cash,mx(6)
    real(dp), parameter :: face=1.e7_dp

    open(newunit=unit,file='fixtures/cds_conversion.txt',status='old',action='read')
    read(unit,*) n,ref
    mx=0
    do i=1,n
        read(unit,*) ps,settle,rate,recovery,coupon,years,h,s,u,accr,cash
        read(unit,*) bounds,pay
        discount=make_ois_curve(ref+[0,400],[1._dp,exp(-rate*400/365)])
        fwd=convert_isda_cds_quote(cds_from_spread,s,ps,bounds,pay,settle, &
                                   face,coupon,recovery,years,discount,last_day_inclusive=.true.)
        rev=convert_isda_cds_quote(cds_from_upfront,u,ps,bounds,pay,settle, &
                                   face,coupon,recovery,years,discount,last_day_inclusive=.true.)
        if (fwd%status/=qf_ok.or.rev%status/=qf_ok) then
            print *,i,fwd%status,rev%status
            error stop 'conversion status'
        end if
        mx=max(mx,abs([fwd%flat_hazard-h,rev%flat_hazard-h,fwd%clean_upfront-u, &
                       rev%conventional_spread-s,fwd%settlement_cash-cash,fwd%accrued_premium-accr]))
        if (abs(fwd%fitted_residual)>1.e-7_dp.or.abs(rev%fitted_residual)>1.e-7_dp) error stop 'PV round trip'
        if (abs(rev%settlement_cash-cash)>1.e-9_dp) error stop 'settlement from upfront'
    end do
    close(unit)
    print '(i0,a,6es12.4)',n,' QuantLib conversion rows, max errors ',mx
    if (any(mx>[1.e-12_dp,1.e-12_dp,2.e-13_dp,2.e-13_dp,2.e-6_dp,1.e-9_dp])) error stop 'conversion oracle'

    ! Independently integrated and checked with pinned QuantLib: clean and cash signs are opposite.
    one=ref+[-30,90]
    one_pay=ref+[90]
    ps=one(1)
    settle=ref+3
    years=31._dp/360
    discount=make_ois_curve(ref+[0,100],[1._dp,exp(-.03_dp*100/365)])
    fwd=convert_isda_cds_quote(cds_from_spread,.012042378040647948_dp,ps,one,one_pay,settle,face,.01_dp,.4_dp,years,discount)
    if (fwd%status/=qf_ok.or.abs(fwd%flat_hazard-.02_dp)>1.e-12_dp) error stop 'seasoned hazard'
    if (abs(fwd%settlement_cash+3622.4104482_dp)>2.e-7_dp.or.abs(fwd%clean_amount-4988.70066291_dp)>2.e-7_dp) &
        error stop 'sign-changing settlement'
    rev=convert_isda_cds_quote(cds_from_upfront,fwd%clean_upfront,ps,one,one_pay,settle,face,.01_dp,.4_dp,years,discount)
    if (rev%status/=qf_ok.or.abs(rev%conventional_spread-.012042378040647948_dp)>1.e-12_dp) error stop 'reverse conversion'

    fwd=convert_isda_cds_quote(cds_from_spread,0._dp,ps,one,one_pay,settle,face,.01_dp,.4_dp,years,discount)
    if (fwd%status/=qf_ok.or.fwd%flat_hazard/=0.or.abs(fwd%settlement_cash+33095.82734621_dp)>1.e-7_dp) &
        error stop 'zero hazard boundary'
    rev=convert_isda_cds_quote(cds_from_upfront,fwd%clean_upfront,ps,one,one_pay,settle,face,.01_dp,.4_dp,years,discount)
    if (rev%status/=qf_ok.or.rev%flat_hazard/=0.or.rev%conventional_spread/=0) error stop 'zero hazard reverse'

    rev=convert_isda_cds_quote(cds_from_upfront,.7_dp,ps,one,one_pay,settle,face,.01_dp,.4_dp,years,discount)
    if (rev%status/=qf_outside_bounds.or..not.ieee_is_nan(rev%conventional_spread)) error stop 'unattainable quote'
    if (abs(rev%settlement_cash-6991388.888888889_dp)>2.e-9_dp) error stop 'unattainable quote cash is valid'
    rev=convert_isda_cds_quote(cds_from_upfront,-.01_dp,ps,one,one_pay,settle,face,.01_dp,.4_dp,years,discount)
    if (rev%status/=qf_outside_bounds.or..not.ieee_is_nan(rev%flat_hazard)) error stop 'negative implied hazard refused'
    if (abs(rev%settlement_cash+108611.11111111111_dp)>2.e-9_dp) error stop 'below minimum upfront cash'
    fwd=convert_isda_cds_quote(cds_from_spread,.012_dp,ps,one,one_pay,ref,face,0._dp,.4_dp,0._dp,discount)
    rev=convert_isda_cds_quote(cds_from_upfront,fwd%clean_upfront,ps,one,one_pay,ref,face,0._dp,.4_dp,0._dp,discount)
    if (rev%status/=qf_ok.or.abs(rev%conventional_spread-.012_dp)>1.e-12_dp) error stop 'zero coupon same-day cash'
    rev=convert_isda_cds_quote(cds_from_upfront,.01_dp,ps,one,one_pay,ref-1,face,0._dp,.4_dp,0._dp,discount)
    if (rev%status/=qf_invalid) error stop 'past settlement rejected'
end program test_cds_conversion
