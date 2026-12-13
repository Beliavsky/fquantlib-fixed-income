program test_gsr_calibration
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_gsr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    type(gsr_calibration_result) :: fit
    type(gsr_calibration_quote), allocatable :: quotes(:)
    type(gsr_calibration_quote) :: synthetic(3),hold
    type(gsr_model) :: truth
    type(gsr_swaption_result) :: p
    real(dp), allocatable :: knots(:),kappa(:),ql_sigma(:)
    real(dp) :: err(3),premium
    integer :: u,c,ncases,n,m,i,j
    open(newunit=u,file='fixtures/gsr_calibration.txt',status='old',action='read')
    read(u,*) ncases
    err=0
    do c=1,ncases
        read(u,*) n,m
        allocate(quotes(n),knots(m),kappa(m+1),ql_sigma(n))
        read(u,*) knots
        read(u,*) kappa
        read(u,*) ql_sigma
        do i=1,n
            call read_quote(u,quotes(i))
        end do
        fit=calibrate_gsr_volatilities(knots,kappa,quotes)
        if (fit%status/=qf_ok.or.fit%fitted_count/=n.or.fit%failed_quote/=0) error stop 'iterative fit'
        err(1)=max(err(1),maxval(abs(fit%sigma-ql_sigma)))
        err(2)=max(err(2),maxval(abs(fit%residual)))
        do j=1,3
            call read_quote(u,hold)
            p=price(fit%model,hold)
            if (p%status/=qf_ok) error stop 'holdout pricing'
            err(3)=max(err(3),abs(p%price-hold%premium))
        end do
        deallocate(quotes,knots,kappa,ql_sigma)
    end do
    close(u)
    print '(i0,a,3es14.6)',ncases,' QL fits: max vol difference, native residual, held-out premium difference ',err
    if (any(err>[3.e-7_dp,5.e-12_dp,1.e-5_dp])) error stop 'QuantLib calibration parity'

    ! Independent kappa grid, including knots shared and not shared with helpers.
    knots=[1.5_dp,2._dp,2.5_dp,4._dp]
    kappa=[.04_dp,0._dp,.12_dp,.03_dp,.07_dp]
    truth=make_gsr_model([1._dp,1.5_dp,2._dp,2.5_dp,4._dp], &
                       [.04_dp,.04_dp,0._dp,.12_dp,.03_dp,.07_dp], &
                       [.011_dp,.017_dp,.017_dp,0._dp,0._dp,0._dp])
    do i=1,3
        hold%exercise=real(i,dp)
        hold%start=hold%exercise
        hold%pay_times=hold%start+[.5_dp,1._dp,1.5_dp,2._dp]
        hold%df_pay=exp(-.03_dp*hold%pay_times)
        hold%df_start=exp(-.03_dp*hold%start)
        hold%coupons=spread(100*(exp(.015_dp)-1),1,4)
        hold%nominal=100
        hold%side=merge(gsr_payer,gsr_receiver,mod(i,2)==1)
        p=price(truth,hold)
        hold%premium=p%price
        synthetic(i)=hold
    end do
    fit=calibrate_gsr_volatilities(knots,kappa,synthetic)
    if (fit%status/=qf_ok.or.fit%sigma(3)/=0) error stop 'true zero segment'
    if (maxval(abs(fit%sigma-[.011_dp,.017_dp,0._dp]))>5.e-13_dp) error stop 'merged grids'
    if (abs(gsr_loading(fit%model,1.25_dp,8._dp)-gsr_loading(truth,1.25_dp,8._dp))>1.e-14_dp) &
        error stop 'kappa grid unchanged'
    if (abs(gsr_variance(fit%model,4.5_dp)-gsr_variance(truth,4.5_dp))>1.e-14_dp) error stop 'final sigma extrapolation'

    premium=synthetic(2)%premium
    synthetic(2)%premium=.01_dp
    fit=calibrate_gsr_volatilities(knots,kappa,synthetic)
    if (fit%status/=qf_outside_bounds.or.fit%fitted_count/=1.or.fit%failed_quote/=2) &
        error stop 'premium below conditional floor'
    if (fit%floor(2)<=synthetic(2)%premium.or.ieee_is_finite(gsr_variance(fit%model,1._dp))) &
        error stop 'diagnostic floor and no partial model'
    print '(a,f12.8)','Second quote conditional floor per 100: ',fit%floor(2)
    synthetic(2)%premium=premium
    fit=calibrate_gsr_volatilities(knots,kappa,synthetic,sigma_max=.005_dp)
    if (fit%status/=qf_outside_bounds.or.fit%failed_quote/=1.or.fit%ceiling(1)>=synthetic(1)%premium) &
        error stop 'above volatility cap'
    synthetic(2)%exercise=synthetic(1)%exercise
    fit=calibrate_gsr_volatilities(knots,kappa,synthetic)
    if (fit%status/=qf_invalid.or.fit%failed_quote/=2) error stop 'duplicate expiry'
    synthetic(1)%coupons=[1._dp,-1._dp,1._dp,1._dp]
    fit=calibrate_gsr_volatilities(knots,kappa,synthetic(:1))
    if (fit%status/=qf_invalid.or.fit%failed_quote/=1) error stop 'unsupported payoff'
contains
    subroutine read_quote(u,q)
        integer, intent(in) :: u
        type(gsr_calibration_quote), intent(out) :: q
        integer :: m
        read(u,*) q%side,q%exercise,q%start,q%df_start,q%nominal,q%premium,m
        allocate(q%pay_times(m),q%df_pay(m),q%coupons(m))
        read(u,*) q%pay_times
        read(u,*) q%df_pay
        read(u,*) q%coupons
    end subroutine read_quote

    pure function price(model,q) result(p)
        type(gsr_model), intent(in) :: model
        type(gsr_calibration_quote), intent(in) :: q
        type(gsr_swaption_result) :: p
        p=gsr_swaption(model,q%side,q%exercise,q%start,q%pay_times,q%df_start,q%df_pay,q%nominal,q%coupons)
    end function price
end program test_gsr_calibration
