program treasury_curve
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp, qf_ok
    use qf_dates, only: iso_day
    use qf_treasury_bond, only: treasury_bond, make_treasury_bond
    use qf_treasury_curve
    implicit none
    type(treasury_curve_quote), allocatable :: quotes(:)
    type(treasury_discount_curve) :: curve
    type(treasury_curve_report) :: report
    type(treasury_zspread_result) :: z
    type(treasury_bond) :: bond
    integer, allocatable :: dates(:)
    real(dp), allocatable :: dfs(:)
    integer :: n,nquery,i,settlement,maturity,ios,day
    real(dp) :: rate,price
    character(32) :: today,dated,last,tag
    character(512) :: row
    read(input_unit,*,iostat=ios) today,n,nquery
    if (ios/=0) error stop 'expected settlement quote_count query_count'
    settlement=iso_day(trim(today))
    if (n<1 .or. n>2048 .or. nquery<0 .or. nquery>10000) error stop 'invalid row counts'
    allocate(quotes(n))
    do i=1,n
        read(input_unit,'(a)',iostat=ios) row
        if (ios/=0) error stop 'missing quote row'
        read(row,*,iostat=ios) tag
        if (ios/=0) error stop 'missing quote type'
        select case (tag)
        case ('bill','discount')
            read(row,*,iostat=ios) tag,last,price
            if (ios/=0) error stop 'expected bill or discount, maturity and quote'
            maturity=iso_day(trim(last))
            if (tag=='discount') price=treasury_bill_discount_price(settlement,maturity,price)
            quotes(i)=treasury_bill_quote(settlement,maturity,price)
        case ('bond')
            read(row,*,iostat=ios) tag,dated,last,rate,price
            if (ios/=0) error stop 'expected bond, dated date, maturity, annual coupon and clean price'
            bond=make_treasury_bond(trim(dated),trim(last),rate)
            quotes(i)=treasury_coupon_quote(bond,settlement,price)
        case default
            error stop 'unknown quote type'
        end select
    end do
    call bootstrap_treasury_curve(settlement,quotes,curve,report)
    print '(a,3(i0,a),es24.16)', 'fit,',report%status,',',report%failed_input,',',report%rising_discount_segments,',', &
        report%max_abs_repricing_error
    if (report%status/=qf_ok) error stop 'curve bootstrap failed'
    call treasury_curve_nodes(curve,dates,dfs)
    do i=1,size(dates)
        print '(a,i0,a,es24.16)', 'pillar,',dates(i),',',dfs(i)
    end do
    do i=1,n
        print '(a,i0,2(a,es24.16))', 'quote,',i,',',treasury_curve_dirty(curve,quotes(i)),',', &
            treasury_quote_residual(curve,quotes(i))
    end do
    do i=1,nquery
        read(input_unit,'(a)',iostat=ios) row
        if (ios/=0) error stop 'expected query row'
        read(row,*,iostat=ios) tag
        if (ios/=0) error stop 'expected query date or zspread'
        if (tag=='zspread') then
            read(row,*,iostat=ios) tag,dated,last,rate,price
            if (ios/=0) error stop 'expected zspread, dated date, maturity, annual coupon and clean price'
            bond=make_treasury_bond(trim(dated),trim(last),rate)
            z=treasury_zspread(curve,treasury_coupon_quote(bond,settlement,price))
            print '(a,a,8(a,es24.16),a,i0)', 'zspread,',trim(last),',',z%spread,',',1.0e4_dp*z%spread, &
                ',',z%base_dirty,',',z%target_dirty,',',z%fitted_dirty,',',z%price_residual, &
                ',',z%spread_duration,',',z%spread_dv01,',',z%status
        else
            day=iso_day(trim(tag))
            print '(a,a,2(a,es24.16))', 'query,',trim(tag),',',treasury_curve_df(curve,day),',',treasury_curve_zero(curve,day)
        end if
    end do
end program treasury_curve
