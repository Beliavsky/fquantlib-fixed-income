program cir_rates_demo
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp
    use qf_cir_rates
    implicit none
    integer :: i,n,side,mode,ios
    real(dp) :: e,t,k,d0,d1
    type(cir_short_rate) :: model
    type(cir_bond_option_result) :: out
    read(input_unit,*,iostat=ios) n
    if (ios/=0) error stop 'expected case count'
    if (n<1 .or. n>10000) error stop 'invalid case count'
    print '(a)','row,price,df_expiry,df_maturity,status'
    do i=1,n
        read(input_unit,*,iostat=ios) model%initial,model%theta,model%mean_reversion,model%volatility,side,e,t,k,mode
        if (ios/=0) error stop 'expected r0 theta kappa sigma side expiry maturity strike mode'
        select case(mode)
        case(0)
            out=cir_bond_option(model,side,k,e,t)
        case(1)
            read(input_unit,*,iostat=ios) d0,d1
            if (ios/=0) error stop 'expected market discounts for expiry and maturity'
            out=cir_bond_option(model,side,k,e,t,d0,d1)
        case default
            error stop 'invalid mode'
        end select
        print '(i0,3(a,es25.16e3),a,i0)',i,',',out%price,',',out%df_expiry,',',out%df_maturity,',',out%status
    end do
end program cir_rates_demo
