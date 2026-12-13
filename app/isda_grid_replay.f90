program isda_grid_replay
    use iso_fortran_env, only: input_unit
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: make_ois_curve,ois_discount_curve
    use qf_cds_conversion, only: convert_isda_cds_quote,cds_from_spread,cds_from_upfront,cds_conversion_result
    implicit none
    integer :: nc,nr,i,j,n,step,settle,days,worst_cash_row
    integer, allocatable :: knots(:),a(:),p(:)
    real(dp), allocatable :: dfs(:)
    real(dp) :: c,s,r,u,cash,price,ac_days,acc,err(6),mx(6),worst_cash,ref_cash
    real(dp), parameter :: tolerance(6)=[1.e-9_dp,.01_dp,1.e-7_dp,1.e-8_dp,1.e-6_dp,1.e-5_dp]
    type(ois_discount_curve) :: curve
    type(cds_conversion_result) :: fwd,rev
    character(10) :: datum,step_text,settle_text
    character(10), allocatable :: dates(:)
    read(input_unit,*) nc,nr
    if (nc<2.or.nr<1) error stop 'Empty discount curve or grid'
    allocate(knots(nc),dfs(nc))
    do i=1,nc
        read(input_unit,*) datum,dfs(i)
        knots(i)=iso_day(datum)
    end do
    curve=make_ois_curve(knots,dfs)
    mx=0
    worst_cash_row=0
    do i=1,nr
        read(input_unit,*) n,step_text,settle_text,c,s,r,u,cash,price,ac_days,acc,days
        step=iso_day(step_text)
        settle=iso_day(settle_text)
        if (n<1) error stop 'Empty CDS schedule'
        allocate(dates(n+1),a(n+1),p(n))
        read(input_unit,*) dates
        a=[(iso_day(dates(j)),j=1,n+1)]
        read(input_unit,*) dates(:n)
        p=[(iso_day(dates(j)),j=1,n)]
        fwd=convert_isda_cds_quote(cds_from_spread,s,step,a,p,settle,1.e7_dp,c,r,days/360._dp,curve, &
                                   last_day_inclusive=.true.)
        rev=convert_isda_cds_quote(cds_from_upfront,u,step,a,p,settle,1.e7_dp,c,r,days/360._dp,curve, &
                                   last_day_inclusive=.true.)
        if (fwd%status/=qf_ok.or.rev%status/=qf_ok) then
            print *,i,fwd%status,rev%status
            error stop 'CDS grid conversion failed'
        end if
        err=abs([fwd%clean_upfront-u,fwd%settlement_cash-cash,fwd%clean_price-price, &
                 days-ac_days,fwd%accrued_premium-acc,10000*(rev%conventional_spread-s)])
        if (.not.all(ieee_is_finite(err))) error stop 'Non-finite grid residual'
        if (i==1) print '(a,f16.6)', 'First case: buyer-paid settlement cash = ',fwd%settlement_cash
        if (i==1.or.err(2)>mx(2)) then
            worst_cash_row=i
            worst_cash=fwd%settlement_cash
            ref_cash=cash
        end if
        mx=max(mx,err)
        deallocate(dates,a,p)
    end do
    print '(a,i0)', 'Cases checked: ',nr
    print '(a,es14.5)', 'Max clean upfront error (fraction): ',mx(1)
    print '(a,es14.5)', 'Max buyer-paid settlement error ($): ',mx(2)
    print '(a,es14.5)', 'Max clean price error (per 100):      ',mx(3)
    print '(a,es14.5)', 'Max accrued day count error:          ',mx(4)
    print '(a,es14.5)', 'Max accrued premium error ($):       ',mx(5)
    print '(a,es14.5)', 'Max reverse quote spread error (bp):  ',mx(6)
    print '(a,i0,a,2f20.8)', 'Worst cash row ',worst_cash_row,' (Fortran, grid): ',worst_cash,ref_cash
    if (any(mx>tolerance)) error stop 'Historical grid tolerance exceeded'
end program isda_grid_replay
