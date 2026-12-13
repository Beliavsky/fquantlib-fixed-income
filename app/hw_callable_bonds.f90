program hw_callable_bonds
    use, intrinsic :: iso_fortran_env, only: input_unit
    use qf_equity, only: dp
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_callable, only: hw_tree_cashflows,hw_callable_result,hw_oas_cashflows,hw_oas_result, &
                              bk_short_rate,bk_tree_cashflows,bk_oas_cashflows
    implicit none
    type(hw_short_rate) :: model
    type(hw_callable_result) :: value
    type(hw_oas_result) :: oas
    character(16) :: mode
    logical :: invert,bk
    type(bk_short_rate) :: bk_model
    real(dp), allocatable :: curve(:),dfs(:),events(:),cash(:),cap(:)
    integer :: n,i,j,k,l,ios,steps
    real(dp) :: spread
    call get_command_argument(1,mode)
    invert=mode=='--oas' .or. mode=='--bk-oas'
    bk=mode=='--bk' .or. mode=='--bk-oas'
    if (mode/='' .and. .not. invert .and. .not. bk) error stop 'supported options: --oas --bk --bk-oas' 
    read(input_unit,*,iostat=ios) n
    if (ios/=0) error stop 'expected case count'
    if (n<1 .or. n>10000) error stop 'invalid case count'
    if (invert) then
        print '(a)','row,oas,dirty_target,dirty_model,straight_dirty,residual,duration,convexity,evaluations,status'
    else
        print '(a)','row,callable_dirty,straight_dirty,max_df_error,steps,largest_slice,status'
    end if
    do i=1,n
        read(input_unit,*,iostat=ios) model%mean_reversion,model%volatility,steps,spread,k,l
        if (ios/=0) error stop 'expected a sigma steps spread curve_count event_count'
        if (k<2 .or. k>4096 .or. l<1 .or. l>1000) error stop 'invalid row counts'
        allocate(curve(k),dfs(k),events(l),cash(l),cap(l))
        do j=1,k
            read(input_unit,*,iostat=ios) curve(j),dfs(j)
            if (ios/=0) error stop 'expected curve time and discount'
        end do
        do j=1,l
            read(input_unit,*,iostat=ios) events(j),cash(j),cap(j)
            if (ios/=0) error stop 'expected event time, cash, and call cap'
        end do
        bk_model=bk_short_rate(model%mean_reversion,model%volatility)
        if (invert) then
            if (bk) then
                oas=bk_oas_cashflows(bk_model,curve,dfs,events,cash,cap,steps,spread)
            else
                oas=hw_oas_cashflows(model,curve,dfs,events,cash,cap,steps,spread)
            end if
            print '(i0,7(a,es25.16e3),2(a,i0))',i,',',oas%spread,',',oas%target_dirty,',',oas%fitted_dirty, &
               ',',oas%straight_dirty,',',oas%price_residual,',',oas%effective_duration,',',oas%effective_convexity, &
               ',',oas%evaluations,',',oas%status
        else
            if (bk) then
                value=bk_tree_cashflows(bk_model,curve,dfs,events,cash,cap,steps,spread)
            else
                value=hw_tree_cashflows(model,curve,dfs,events,cash,cap,steps,spread)
            end if
            print '(i0,3(a,es25.16e3),3(a,i0))',i,',',value%price,',',value%straight_price,',',value%curve_fit_error, &
                ',',value%steps,',',value%largest_slice,',',value%status
        end if
        deallocate(curve,dfs,events,cash,cap)
    end do
end program hw_callable_bonds
