program hw_calibrate
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp
    use qf_hw_calibration
    implicit none
    type(hw_swaption_quote), allocatable :: train(:),holdout(:)
    type(hw_fit_result) :: fit
    integer :: n,m,i,ios
    real(dp) :: p
    read(input_unit,*,iostat=ios) n,m
    if (ios/=0) error stop 'expected training and holdout counts'
    if (n<1 .or. n>500 .or. m<0 .or. m>500) error stop 'invalid counts'
    allocate(train(n),holdout(m))
    do i=1,n
        call read_quote(train(i))
    end do
    do i=1,m
        call read_quote(holdout(i))
    end do
    fit=hw_fit_swaptions(train)
    print '(a,4(es25.16e3,a),i0,a,l1,a,i0)', 'fit,',fit%model%mean_reversion,',',fit%model%volatility,',', &
        fit%scaled_rms,',',fit%max_scaled_error,',',fit%local_rank,',',fit%at_bound,',',fit%status
    do i=1,m
        p=hw_swaption_quote_price(fit%model,holdout(i))
        print '(a,i0,a,2(es25.16e3,a),es25.16e3)', 'holdout,',i,',',holdout(i)%premium,',',p,',',p-holdout(i)%premium
    end do
contains
    subroutine read_quote(q)
        type(hw_swaption_quote), intent(out) :: q
        integer :: k,j,io
        read(input_unit,*,iostat=io) q%exercise,q%start,q%df_start,q%nominal,q%side,k,q%premium,q%scale
        if (io/=0) error stop 'expected expiry start df_start nominal side payments premium scale'
        if (k<1 .or. k>512) error stop 'invalid payment count'
        allocate(q%pay_times(k),q%df_pay(k),q%coupon_cash(k))
        do j=1,k
            read(input_unit,*,iostat=io) q%pay_times(j),q%df_pay(j),q%coupon_cash(j)
            if (io/=0) error stop 'expected pay_time discount coupon_cash'
        end do
    end subroutine read_quote
end program hw_calibrate
