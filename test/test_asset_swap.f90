program test_asset_swap
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,ois_schedule,make_ois_curve,make_ois_schedule,ois_df
    use qf_treasury_bond, only: treasury_bond,make_treasury_bond
    use qf_asset_swap
    implicit none
    type(asset_swap_bond_leg) :: bond,from_treasury
    type(treasury_bond) :: fixed_bond
    type(asset_swap_result) :: x,explicit,y
    type(ois_discount_curve) :: forecast,discount
    type(ois_schedule) :: schedule
    integer, allocatable :: bd(:),pd(:),vd(:),ed(:),bounds(:)
    real(dp), allocatable :: cf(:),tau(:),rates(:),idx_tau(:)
    real(dp) :: expv(8),actual(8),err(8),clean,face,accrued,fwd,disc,spread,z,yield,swap_rate
    integer :: u,n,i,ref,start,report_day,kind,side,on,nb,nf
    open(newunit=u,file='fixtures/asset_swap.txt',status='old',action='read')
    read(u,*) n
    err=0
    do i=1,n
        read(u,*) ref,start,report_day,kind,side,on,nb,nf,clean,face,accrued,fwd,disc,spread
        allocate(bd(nb),cf(nb),pd(nf),tau(nf),rates(nf),vd(nf),ed(nf),idx_tau(nf),bounds(nf+1))
        read(u,*) expv
        read(u,*) bd
        read(u,*) cf
        read(u,*) pd
        read(u,*) tau
        read(u,*) rates
        read(u,*) vd
        read(u,*) ed
        read(u,*) idx_tau
        read(u,*) bounds
        forecast=make_ois_curve(ref+[0,1800],[1._dp,exp(-fwd*1800/365)])
        discount=make_ois_curve(ref+[0,1800],[1._dp,exp(-disc*1800/365)])
        bond=make_asset_swap_bond(start,bd,cf,accrued)
        explicit=price_asset_swap(bond,clean,face,pd,tau,rates,discount,spread,kind,side,npv_day=report_day)
        if (explicit%status/=qf_ok) error stop 'explicit paid coupon fixture'
        if (on==1) then
            schedule=make_ois_schedule(bounds,pd,tau)
            x=price_overnight_asset_swap(bond,clean,face,schedule,forecast,discount,spread,kind,side,npv_day=report_day)
        else
            x=price_term_asset_swap(bond,clean,face,pd,tau,vd,ed,idx_tau,forecast,discount,spread,kind,side,npv_day=report_day)
        end if
        if (x%status/=qf_ok) error stop 'forecast fixture'
        if (abs(x%npv-explicit%npv)>4.e-6_dp) error stop 'supplied floating rates vs projected'
        actual=[x%npv,x%bond_leg_pv,x%float_leg_pv,x%float_spread_pv01,x%fair_spread,x%fair_clean_price, &
                x%dirty_price,x%float_notional]
        err=max(err,abs(actual-expv))
        y=price_asset_swap(bond,x%fair_clean_price,face,pd,tau,rates,discount,spread,kind,side,npv_day=report_day)
        if (y%status/=qf_ok.or.abs(y%npv)>4.e-6_dp) error stop 'fair clean price inversion'
        y=price_asset_swap(bond,clean,face,pd,tau,rates,discount,x%fair_spread,kind,side,npv_day=report_day)
        if (y%status/=qf_ok.or.abs(y%npv)>4.e-6_dp) error stop 'fair spread inversion'
        if (kind==asset_swap_par.and.start==ref) then
            y=price_asset_swap(bond,clean,face,pd,tau,rates,discount,spread,kind,side,.false.,report_day)
            if (y%status/=qf_ok) error stop 'exclude same-day cash'
            if (abs(y%npv-(x%npv-x%start_cash_pv))>4.e-6_dp) error stop 'start cash only'
            if (ieee_is_finite(y%fair_clean_price)) error stop 'clean price no longer identified without start cash'
        end if
        deallocate(bd,cf,pd,tau,rates,vd,ed,idx_tau,bounds)
    end do
    close(u)
    print '(i0,a,8es13.5)',n,' QuantLib asset swaps, max errors: ',err
    if (any(err>[4.e-6_dp,4.e-6_dp,4.e-6_dp,4.e-8_dp,4.e-12_dp,4.e-10_dp,1.e-12_dp,1.e-8_dp])) &
        error stop 'QuantLib asset swap parity'

    ! Distinct forecasting and discounting, with accrued interest at the deal start.
    discount=make_ois_curve(ref+[0,2,182,362],[1._dp,.998_dp,.980_dp,.956_dp])
    bond=make_asset_swap_bond(ref+2,ref+[182,362],[2.5_dp,102.5_dp],1.2_dp)
    x=price_asset_swap(bond,96._dp,1.e6_dp,ref+[182,362],[.5_dp,.5_dp],[.032_dp,.038_dp], &
                       discount,.005_dp,asset_swap_par,asw_receive_float)
    if (x%status/=qf_ok) error stop 'independent par'
    if (abs(1.e4_dp*x%fair_spread-439.049586776860_dp)>1.e-10_dp) error stop 'include par start payment'
    if (abs(x%npv+37660._dp)>1.e-8_dp.or.abs(x%fair_clean_price-99.773547094188_dp)>1.e-10_dp) error stop 'par PV/clean'
    if (abs(x%float_spread_pv01-96.8_dp)>1.e-10_dp) error stop 'par spread DV01'
    y=price_asset_swap(bond,96._dp,1.e6_dp,ref+[182,362],[.5_dp,.5_dp],[.032_dp,.038_dp], &
                       discount,.005_dp,asset_swap_market,asw_receive_float)
    if (y%status/=qf_ok) error stop 'independent market'
    if (abs(1.e4_dp*y%fair_spread-449.269972451790_dp)>1.e-10_dp) error stop 'dirty notional scaling'
    if (abs(y%npv+37567.152_dp)>1.e-8_dp.or.abs(y%fair_clean_price-99.776792629619_dp)>1.e-10_dp) error stop 'market PV/clean'
    if (abs(y%float_spread_pv01-94.0896_dp)>1.e-10_dp) error stop 'market spread DV01'
    explicit=price_asset_swap(bond,96._dp,1.e6_dp,ref+[182,362],[.5_dp,.5_dp],[.032_dp,.038_dp], &
                              discount,.005_dp,asset_swap_par,asw_pay_float,npv_day=ref+362)
    if (abs(explicit%npv*ois_df(discount,ref+362)+x%npv)>1.e-8_dp) error stop 'direction and reporting date'
    if (abs(explicit%fair_spread-x%fair_spread)>1.e-15_dp) error stop 'reporting date does not change fair spread'

    ! Coupon-date example: cash YTM minus par swap is a different statistic from both contractual spreads.
    discount=make_ois_curve(ref+[0,180,360],[1._dp,.980_dp,.956_dp])
    bond=make_asset_swap_bond(ref,ref+[180,360],[2.5_dp,102.5_dp],0._dp)
    x=price_asset_swap(bond,97.2_dp,1.e6_dp,ref+[180,360],[.5_dp,.5_dp],[.032_dp,.038_dp], &
                       discount,0._dp,asset_swap_par,asw_receive_float)
    z=(-.025_dp+sqrt(.025_dp**2+4*1.025_dp*.972_dp))/(2*1.025_dp)
    yield=2*(1/z-1)
    swap_rate=(.032_dp*.980_dp+.038_dp*.956_dp)/(.980_dp+.956_dp)
    if (abs(1.e4_dp*(yield-swap_rate)-447.21454366347_dp)>1.e-10_dp) error stop 'cash minus swap'
    if (abs(1.e4_dp*x%fair_spread-439.628099173554_dp)>1.e-10_dp) error stop 'par ASW at coupon date'

    ref=iso_day('2026-03-16')
    fixed_bond=make_treasury_bond('2025-09-16','2029-09-16',.046_dp)
    from_treasury=treasury_asset_swap_bond(fixed_bond,ref)
    discount=make_ois_curve(ref+[0,1800],[1._dp,exp(-.03_dp*1800/365)])
    y=price_asset_swap(from_treasury,100._dp,1.e6_dp,[iso_day('2029-09-16')],[3.5_dp],[.032_dp], &
                       discount,0._dp,asset_swap_market,asw_receive_float)
    if (y%status/=qf_ok.or.y%dirty_price/=100) error stop 'Treasury conversion and coupon paid at start excluded'
    y=price_asset_swap(from_treasury,100._dp,1.e6_dp,[iso_day('2029-09-15')],[3.5_dp],[.032_dp], &
                       discount,0._dp,asset_swap_market,asw_receive_float)
    if (y%status/=qf_invalid) error stop 'no mismatched maturity'
end program test_asset_swap
