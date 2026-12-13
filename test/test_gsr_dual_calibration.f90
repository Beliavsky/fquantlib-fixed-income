program test_gsr_dual_calibration
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_gsr
    implicit none
    type(gsr_dual_calibration_quote), allocatable :: quotes(:)
    type(gsr_dual_calibration_quote) :: q(2),hold,lag
    type(gsr_bermudan_result) :: p
    type(gsr_calibration_result) :: fit
    type(gsr_model) :: stress
    real(dp), allocatable :: knots(:),kappa(:),ql_sigma(:)
    real(dp) :: err(3)
    integer :: u,n,m,ncases,i,j
    real(dp), parameter :: roots(2)=[.066342789040_dp,.420814084779_dp]
    open(newunit=u,file='fixtures/gsr_dual_calibration.txt',status='old',action='read')
    read(u,*) ncases
    err=0
    do i=1,ncases
        read(u,*) n,m
        allocate(quotes(n),knots(m),kappa(m+1),ql_sigma(n))
        read(u,*) knots
        read(u,*) kappa
        read(u,*) ql_sigma
        do j=1,n
            call read_quote(u,quotes(j))
        end do
        fit=calibrate_gsr_dual_volatilities(knots,kappa,quotes)
        if (fit%status/=qf_ok.or.fit%fitted_count/=n.or.fit%failed_quote/=0) error stop 'dual curve fit'
        err(1)=max(err(1),maxval(abs(fit%sigma-ql_sigma)))
        err(2)=max(err(2),maxval(abs(fit%residual)))
        do j=1,3
            call read_quote(u,hold)
            p=price(fit%model,hold,4801)
            if (p%status/=qf_ok) error stop 'held-out dual price'
            err(3)=max(err(3),abs(p%price-hold%premium))
        end do
        deallocate(quotes,knots,kappa,ql_sigma)
    end do
    close(u)
    print '(i0,a,3es14.6)',ncases,' dual-curve QuantLib fits: max sigma gap, fit residual, held-out price gap ',err
    if (any(err>[2.e-7_dp,3.e-12_dp,1.2e-5_dp])) error stop 'dual calibration QuantLib parity'

    q(1)=simple(1._dp,1.25_dp,2.25_dp,.04_dp,.364029107079_dp)
    q(2)=simple(2._dp,2.25_dp,3.25_dp,.04_dp,.721251819728_dp)
    fit=calibrate_gsr_dual_volatilities([1.5_dp],[.06_dp,.06_dp],q,grid_points=8001)
    if (fit%status/=qf_ok) error stop 'independent mean reversion grid'
    if (maxval(abs(fit%sigma-[.01_dp,.018_dp]))>8.e-8_dp) error stop 'independent implied sigma'
    hold=simple(1._dp,1.25_dp,1.75_dp,.05_dp,0._dp)
    p=price(fit%model,hold,8001)
    if (p%status/=qf_ok.or.abs(p%price-.530338288043_dp)>2.e-6_dp) error stop 'first independent holdout'
    hold=simple(2._dp,2.25_dp,3.75_dp,.055_dp,0._dp)
    p=price(fit%model,hold,8001)
    if (p%status/=qf_ok.or.abs(p%price-2.361210817159_dp)>2.e-6_dp) error stop 'second independent holdout'
    q(1)%floating%projection_start=exp(-.025_dp*1.25_dp)
    q(1)%floating%projection_end=exp(-.025_dp*2.25_dp)
    fit=calibrate_gsr_dual_volatilities([real(dp)::],[.06_dp],q)
    if (fit%status/=qf_outside_bounds.or.fit%failed_quote/=1) error stop 'wrong curve must be rejected'
    if (abs(fit%floor(1)-1.388165740180_dp)>1.e-12_dp) error stop 'wrong curve floor'

    ! A sufficiently delayed payment admits both low and high volatility fits.
    lag=simple(2._dp,2.25_dp,3.25_dp,.06_dp,2._dp)
    lag%side=gsr_payer
    lag%pay_fixed=5.25_dp
    lag%df_fixed=exp(-.025_dp*5.25_dp)
    lag%floating%payment=5.25_dp
    lag%floating%df_payment=lag%df_fixed(1)
    do i=1,2
        stress=make_gsr_model([real(dp)::],[0._dp],roots(i:i))
        p=price(stress,lag,8001)
        if (p%status/=qf_ok.or.abs(p%price-2._dp)>2.e-5_dp) error stop 'two roots of lagged price'
    end do
    fit=calibrate_gsr_dual_volatilities([real(dp)::],[0._dp],[lag],sigma_max=.50_dp)
    if (fit%status/=qf_invalid.or.fit%failed_quote/=1) error stop 'payment lag calibration scope'
contains
    subroutine read_quote(u,q)
        integer, intent(in) :: u
        type(gsr_dual_calibration_quote), intent(out) :: q
        integer :: n,m,j
        read(u,*) q%side,q%exercise,q%nominal,q%premium,n,m
        allocate(q%pay_fixed(n),q%df_fixed(n),q%fixed_cash(n),q%floating(m))
        do j=1,n
            read(u,*) q%pay_fixed(j),q%df_fixed(j),q%fixed_cash(j)
        end do
        do j=1,m
            read(u,*) q%floating(j)
        end do
    end subroutine read_quote

    pure function price(model,q,n) result(p)
        type(gsr_model), intent(in) :: model
        type(gsr_dual_calibration_quote), intent(in) :: q
        integer, intent(in) :: n
        type(gsr_bermudan_result) :: p
        p=gsr_dual_curve_swaption(model,q%side,[q%exercise],[1],[1],q%pay_fixed,q%df_fixed,q%fixed_cash,q%nominal,q%floating,n)
    end function price

    pure function simple(e,s,u,c,p) result(q)
        real(dp), intent(in) :: e,s,u,c,p
        type(gsr_dual_calibration_quote) :: q
        real(dp), parameter :: rd=.025_dp,rp=log(1.04_dp)
        q%side=gsr_receiver
        q%exercise=e
        q%nominal=100
        q%premium=p
        q%pay_fixed=[u]
        q%df_fixed=[exp(-rd*u)]
        q%fixed_cash=[q%nominal*c*(u-s)]
        q%floating=[gsr_term_coupon(s,u,u,exp(-rp*s),exp(-rp*u),q%df_fixed(1),u-s,u-s,0._dp)]
    end function simple
end program test_gsr_dual_calibration
