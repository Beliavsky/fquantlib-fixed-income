program hw_swaptions
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption
    implicit none
    type(hw_short_rate) :: model
    type(hw_swaption_result) :: out
    integer :: n,i,j,k,side,ios
    real(dp) :: expiry,start,df_start,nominal
    real(dp), allocatable :: times(:),dfs(:),coupon(:)
    read(input_unit,*,iostat=ios) n
    if (ios/=0) error stop 'expected row count'
    if (n<1 .or. n>10000) error stop 'invalid row count'
    print '(a)','row,price,payer_swap_pv,root_residual,status'
    do i=1,n
        read(input_unit,*,iostat=ios) model%mean_reversion,model%volatility,expiry,start,df_start,nominal,side,k
        if (ios/=0) error stop 'expected a sigma expiry start df_start notional side payments'
        if (k<1 .or. k>512) error stop 'invalid payment count'
        allocate(times(k),dfs(k),coupon(k))
        do j=1,k
            read(input_unit,*,iostat=ios) times(j),dfs(j),coupon(j)
            if (ios/=0) error stop 'expected pay_time discount coupon_cash'
        end do
        out=hw_jamshidian_swaption(model,side,expiry,start,times,df_start,dfs,nominal,coupon)
        print '(i0,3(a,es25.16e3),a,i0)',i,',',out%price,',',out%payer_swap_pv,',',out%root_residual,',',out%status
        deallocate(times,dfs,coupon)
    end do
end program hw_swaptions
