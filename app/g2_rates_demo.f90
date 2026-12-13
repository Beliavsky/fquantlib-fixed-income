program g2_rates_demo
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp
    use qf_g2_rates
    use qf_hw_bond, only: hw_bond_option_result
    implicit none
    type(g2_short_rate) :: model
    type(hw_bond_option_result) :: b
    type(g2_swaption_result) :: s
    integer :: i,j,n,k,side,ios
    character(16) :: kind
    real(dp) :: e,u,df_u,nominal,strike,df_e
    real(dp), allocatable :: t(:),d(:),c(:)
    read(input_unit,*,iostat=ios) n
    if (ios/=0) error stop 'expected case count'
    if (n<1 .or. n>10000) error stop 'invalid case count'
    print '(a)','row,kind,price,aux,error,status'
    do i=1,n
        read(input_unit,*,iostat=ios) kind,model%a,model%sigma,model%b,model%eta,model%rho,side
        if (ios/=0) error stop 'expected kind a sigma b eta rho side'
        select case(kind)
        case('bond')
            read(input_unit,*,iostat=ios) e,u,df_e,df_u,strike
            if (ios/=0) error stop 'expected exercise maturity df_exercise df_maturity strike'
            b=g2_bond_option(model,side,strike,e,u,df_e,df_u)
            print '(i0,a,3(es25.16e3,a),i0)',i,',bond,',b%price,',',b%total_stddev,',',0.0_dp,',',b%status
        case('swaption')
            read(input_unit,*,iostat=ios) e,u,df_u,nominal,k
            if (ios/=0) error stop 'expected exercise start df_start nominal payments'
            if (k<1 .or. k>512) error stop 'invalid payment count'
            allocate(t(k),d(k),c(k))
            do j=1,k
                read(input_unit,*,iostat=ios) t(j),d(j),c(j)
                if (ios/=0) error stop 'expected pay_time discount coupon_cash'
            end do
            s=g2_swaption(model,side,e,u,t,df_u,d,nominal,c)
            print '(i0,a,3(es25.16e3,a),i0)',i,',swaption,',s%price,',',s%payer_swap_pv,',',s%integration_error,',',s%status
            deallocate(t,d,c)
        case default
            error stop 'unknown case kind'
        end select
    end do
end program g2_rates_demo
