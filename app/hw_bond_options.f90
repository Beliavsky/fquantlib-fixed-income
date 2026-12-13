program hw_bond_options
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp
    use qf_hw_bond, only: hw_short_rate,hw_bond_option,hw_bond_option_result
    implicit none
    type(hw_short_rate) :: model
    type(hw_bond_option_result) :: out
    real(dp) :: expiry,delivery,maturity,df_delivery,df_maturity,strike
    integer :: n,side,i,ios
    read(input_unit,*,iostat=ios) n
    if (ios/=0) error stop 'expected row count'
    if (n<1 .or. n>100000) error stop 'invalid row count'
    print '(a)','row,price,total_stddev,status'
    do i=1,n
        read(input_unit,*,iostat=ios) model%mean_reversion,model%volatility,expiry,delivery,maturity, &
            df_delivery,df_maturity,side,strike
        if (ios/=0) error stop 'expected a sigma exercise delivery maturity df_delivery df_maturity side strike'
        out=hw_bond_option(model,side,strike,expiry,delivery,maturity,df_delivery,df_maturity)
        print '(i0,2(a,es25.16e3),a,i0)',i,',',out%price,',',out%total_stddev,',',out%status
    end do
end program hw_bond_options
