program analytic_capfloor
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp
    use qf_analytic_capfloor
    use qf_hw_bond, only: hw_short_rate
    use qf_g2_rates, only: g2_short_rate
    implicit none
    type(rate_optionlet) :: period
    type(rate_optionlet_result) :: out
    type(g2_short_rate) :: g2
    type(hw_short_rate) :: hw
    real(dp) :: strike,fixing
    integer :: n,i,ios,side
    character(8) :: model
    read(input_unit,*,iostat=ios) n
    if (ios/=0) error stop 'expected row count'
    if (n<1 .or. n>10000) error stop 'invalid row count'
    print '(a)','row,price,linear_pv,status'
    do i=1,n
        read(input_unit,*,iostat=ios) model,side,strike,period%reset,period%payment,period%accrual,period%nominal, &
            period%gearing,period%df_reset,period%df_payment
        if (ios/=0) error stop 'expected model side strike reset payment accrual nominal gearing df_reset df_payment'
        select case(model)
        case('hw')
            read(input_unit,*,iostat=ios) hw%mean_reversion,hw%volatility
            if (ios/=0) error stop 'expected a sigma'
            out=analytic_optionlet(hw,period,side,strike)
        case('g2')
            read(input_unit,*,iostat=ios) g2%a,g2%sigma,g2%b,g2%eta,g2%rho
            if (ios/=0) error stop 'expected a sigma b eta rho'
            out=analytic_optionlet(g2,period,side,strike)
        case('fixed')
            read(input_unit,*,iostat=ios) fixing
            if (ios/=0) error stop 'expected realized fixing'
            out=known_rate_optionlet(period,side,strike,fixing)
        case default
            error stop 'unknown model'
        end select
        print '(i0,2(a,es25.16e3),a,i0)',i,',',out%price,',',out%linear_pv,',',out%status
    end do
end program analytic_capfloor
