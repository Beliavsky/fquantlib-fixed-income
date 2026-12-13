program treasury_bonds
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp
    use qf_dates, only: iso_day
    use qf_treasury_bond
    implicit none
    type(treasury_bond) :: bond
    type(treasury_bond_result) :: out
    character(32) :: dated, maturity, settlement, mode
    real(dp) :: coupon,value
    integer :: i,n,convention,ios
    read(input_unit,*,iostat=ios) n
    if (ios /= 0) error stop 'expected row count'
    if (n < 1 .or. n > 100000) error stop 'invalid row count'
    print '(a)', 'row,clean,dirty,accrued,yield,modified_duration,convexity,dv01,status'
    do i = 1,n
        read(input_unit,*,iostat=ios) dated,maturity,settlement,coupon,convention,mode,value
        if (ios /= 0) error stop 'expected dated maturity settlement coupon convention mode value'
        bond = make_treasury_bond(trim(dated),trim(maturity),coupon)
        select case (mode)
        case ('yield')
            out = treasury_price(bond,iso_day(trim(settlement)),value,convention)
        case ('clean')
            out = treasury_yield(bond,iso_day(trim(settlement)),value,convention)
        case default
            error stop 'mode must be yield or clean'
        end select
        print '(i0,7(a,es24.16),a,i0)', i,',',out%clean,',',out%dirty,',',out%accrued,',',out%yield, &
            ',',out%modified_duration,',',out%convexity,',',out%dv01,',',out%status
    end do
end program treasury_bonds
