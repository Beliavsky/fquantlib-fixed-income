program test_treasury_fit
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_dates, only: iso_day
    use qf_treasury_bond, only: treasury_bond,make_treasury_bond,treasury_accrual
    use qf_treasury_fit
    implicit none
    type(fitted_treasury_curve) :: true,guess,fed,singular_curve
    type(treasury_fit_result) :: fit,automatic
    type(treasury_fit_quote), allocatable :: quotes(:)
    type(treasury_fit_quote) :: sample
    type(treasury_bond) :: bond
    real(dp), allocatable :: flows(:),observed(:),weight(:),ql_price(:),ql_df(:),price(:)
    integer, allocatable :: dates(:),final(:)
    integer :: u,np,i,j,n,m,ref,ns,nh,family,noisy,settle,c,status,rank,ref_example
    real(dp) :: accrued,df_error,p_error,exact_error,held_error,sval(6),weighted_ql
    logical :: weak

    open(newunit=u,file='fixtures/treasury_fit.txt',status='old',action='read')
    read(u,*) np
    df_error=0
    p_error=0
    exact_error=0
    held_error=0
    do i=1,np
        read(u,*) family,noisy,ref,ns,nh
        true=fitted_treasury_curve(family,ref)
        guess=true
        c=merge(3,4,family==fit_nelson_siegel)
        read(u,*) true%beta(:c),true%tau(:c-2)
        read(u,*) guess%beta(:c),guess%tau(:c-2)
        n=ns+nh
        allocate(quotes(n),observed(n),weight(n),ql_price(n),ql_df(n),final(n),price(n))
        do j=1,n
            read(u,*) settle,m,accrued,observed(j),weight(j),ql_price(j),ql_df(j)
            allocate(dates(m),flows(m))
            read(u,*) dates
            read(u,*) flows
            quotes(j)=make_treasury_fit_quote(settle,dates,flows,observed(j),accrued,weight(j))
            final(j)=dates(m)
            deallocate(dates,flows)
        end do
        if (family==fit_svensson) then
            singular_curve=true
            singular_curve%tau(2)=singular_curve%tau(1)
            call treasury_fit_identification(singular_curve,quotes(:ns),sval,rank,weak,status)
            if (status/=qf_ok.or.rank/=4.or..not.weak) error stop 'equal decay rank'
            singular_curve%beta(3)=singular_curve%beta(3)+.02_dp
            singular_curve%beta(4)=singular_curve%beta(4)-.02_dp
            if (maxval(abs(fitted_discount_day(singular_curve,final)- &
                fitted_discount_day(fitted_treasury_curve(family,ref,true%beta,[true%tau(1),true%tau(1)]),final)))>1.e-14_dp) &
                error stop 'equal decay curve invariance'
        end if
        fit=fit_treasury_curve(family,ref,quotes(:ns),guess)
        price=fitted_clean_price(fit%curve,quotes)
        if (.not.all(ieee_is_finite(price))) error stop 'nonfinite model prices'
        weighted_ql=norm2(weight(:ns)*(ql_price(:ns)-observed(:ns)))/norm2(weight(:ns))
        print '(i2,3i4,l3,4es13.5)',i,fit%status,fit%rank,fit%near_optimal_starts,fit%weak_identification, &
             fit%weighted_rmse,weighted_ql,maxval(abs(price-ql_price)),maxval(abs(price(ns+1:)-observed(ns+1:)))
        if (fit%status/=qf_ok) error stop 'treasury calibration failed'
        if (fit%rank/=2*c-2) error stop 'unexpected fit rank'
        if (fit%weighted_rmse>weighted_ql+1.e-9_dp) error stop 'does not reach reference objective'
        p_error=max(p_error,maxval(abs(price-ql_price)))
        df_error=max(df_error,maxval(abs(fitted_discount_day(fit%curve,final)-ql_df)))
        held_error=max(held_error,maxval(abs(price(ns+1:)-observed(ns+1:))))
        if (noisy==0) then
            exact_error=max(exact_error,maxval(abs(price-observed)))
            if (maxval(abs(fit%curve%tau(:c-2)-true%tau(:c-2)))>1.e-5_dp) error stop 'exact clean panel decay'
        end if
        if (i==1.or.i==5) then
            automatic=fit_treasury_curve(family,ref,quotes(:ns))
            if (automatic%status/=qf_ok.or.automatic%weighted_rmse>1.e-8_dp) error stop 'default starting points'
        end if
        deallocate(quotes,observed,weight,ql_price,ql_df,final,price)
    end do
    close(u)
    print '(a,4es14.6)','Max errors (QL price, QL DF, clean synthetic, holdout vs hidden): ', &
                         p_error,df_error,exact_error,held_error
    if (exact_error>1.e-7_dp.or.held_error>.02_dp.or.p_error>2.e-5_dp.or.df_error>2.e-7_dp) error stop 'curve parity'

    ! Published staff parameters (percentage points are converted to fractional rates).
    fed=fitted_treasury_curve(fit_svensson,iso_day('2026-11-27'), &
        .01_dp*[.00184066739950286_dp,4.62245863031902_dp,-530.258147879655_dp,541.434441153790_dp], &
        [13.0225497553946_dp,13.1923760082378_dp])
    if (abs(fitted_discount(fed,10._dp)-.607458492530291_dp)>1.e-13_dp) error stop 'Svensson Fed 10y discount'
    if (abs(fitted_zero(fed,10._dp)-.0498471431154715_dp)>1.e-13_dp) error stop 'Svensson Fed 10y zero'
    if (abs(fitted_forward(fed,10._dp)-.0553705754480771_dp)>1.e-13_dp) error stop 'Svensson Fed 10y forward'
    if (abs(fitted_par(fed,20,2)-.0500466205734613_dp)>1.e-13_dp) error stop 'Svensson Fed 10y par'
    if (abs(fitted_discount(fed,30._dp)-.193582973424925_dp)>1.e-13_dp) error stop 'Svensson Fed 30y discount'
    if (fitted_discount(fed,0._dp)/=1) error stop 'reference-date discount'
    if (fitted_forward(fed,0._dp)/=fitted_zero(fed,0._dp)) error stop 'origin forward and zero'
    fed=fitted_treasury_curve(fit_nelson_siegel,iso_day('1978-11-14'), &
        .01_dp*[8.24724525783733_dp,.573130164853246_dp,4.92176722675838_dp,0._dp], &
        [.365738539537767_dp,-999.99_dp])
    if (abs(fitted_zero(fed,1._dp)-.09806767755805_dp)>1.e-13_dp) error stop 'Nelson-Siegel Fed 1y zero'
    if (abs(fitted_zero(fed,10._dp)-.08448214832522_dp)>1.e-13_dp) error stop 'Nelson-Siegel Fed 10y zero'
    fed%family=fit_svensson
    if (ieee_is_finite(fitted_zero(fed,10._dp))) error stop 'must reject sentinel as active decay'

    ref_example=iso_day('2026-02-10')
    settle=iso_day('2026-02-12')
    bond=make_treasury_bond('2025-09-15','2026-09-15',.013_dp)
    call treasury_accrual(bond,settle,accrued,status)
    if (status/=qf_ok.or.abs(accrued-.5386740331491779_dp)>1.e-13_dp) error stop 'Treasury clean quote accrual'
    sample=treasury_fit_bond_quote(bond,settle,99._dp)
    guess=fitted_treasury_curve(fit_nelson_siegel,ref_example,[.044_dp,-.032_dp,.026_dp,0._dp],[1.65_dp,1._dp])
    if (abs(fitted_clean_price(guess,sample)-99.52852177399504_dp)>1.e-11_dp) error stop 'settlement discount and accrual'
    automatic=fit_treasury_curve(fit_nelson_siegel,ref_example,[sample])
    if (automatic%status/=qf_invalid) error stop 'not enough training quotes'
end program test_treasury_fit
