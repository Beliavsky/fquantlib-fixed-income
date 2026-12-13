program test_hw_bermudan
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_callable, only: hw_bermudan_swaption,hw_bermudan_result,bk_bermudan_swaption,bk_short_rate
    use qf_hw_swaption, only: hw_jamshidian_swaption,hw_swaption_result
    implicit none
    type(hw_bermudan_result) :: berm,euro
    type(hw_swaption_result) :: analytic
    real(dp), allocatable :: curve(:),dfs(:),events(:),cash(:)
    integer, allocatable :: rights(:)
    logical, allocatable :: one(:)
    real(dp) :: a,sigma,expect,only_first,err(0:1),ee(0:1),fine(5),rates(3),discounts(5)
    integer :: u,n,i,m,k,side,steps,bk
    open(newunit=u,file="fixtures/hw_bermudan.txt",status="old",action="read")
    read(u,*)
    read(u,*) n
    err=0.0_dp
    ee=0.0_dp
    do i=1,n
        read(u,*) m,k,side,steps,bk,a,sigma,expect,only_first
        allocate(curve(m),dfs(m),events(k),cash(k),rights(k),one(k))
        read(u,*) curve
        read(u,*) dfs
        read(u,*) events
        read(u,*) cash
        read(u,*) rights
        one=.false.
        one(findloc(rights,1,dim=1))=.true.
        if (bk==1) then
            berm=bk_bermudan_swaption(bk_short_rate(a,sigma),side,curve,dfs,events,cash,rights==1,steps)
            euro=bk_bermudan_swaption(bk_short_rate(a,sigma),side,curve,dfs,events,cash,one,steps)
        else
            berm=hw_bermudan_swaption(hw_short_rate(a,sigma),side,curve,dfs,events,cash,rights==1,steps)
            euro=hw_bermudan_swaption(hw_short_rate(a,sigma),side,curve,dfs,events,cash,one,steps)
        end if
        if (berm%status/=qf_ok.or.euro%status/=qf_ok) error stop "tree status"
        if (berm%price<euro%price-5e-14_dp) error stop "exercise rights decreased price"
        if (berm%curve_fit_error>2e-12_dp) error stop "curve fit"
        if (max(abs(berm%price-expect),abs(euro%price-only_first))>2e-9_dp) then
            print *,i,berm%price,expect,euro%price,only_first
            error stop "QuantLib mismatch"
        end if
        err(bk)=max(err(bk),abs(berm%price-expect))
        ee(bk)=max(ee(bk),abs(euro%price-only_first))
        deallocate(curve,dfs,events,cash,rights,one)
    end do
    close(u)
    print '(a,i0,2(a,2es12.4))', "Matched QuantLib exercise cases ",n, &
        ", max Bermudan difference HW/BK ",err,", max European difference HW/BK ",ee

    fine=[0.0_dp,1.0_dp,2.0_dp,3.0_dp,4.0_dp]
    discounts=exp(-0.03_dp*fine)
    analytic=hw_jamshidian_swaption(hw_short_rate(0.07_dp,0.013_dp),qf_put,1.0_dp,1.0_dp, &
             fine(3:),discounts(2),discounts(3:),1.0_dp,[.034_dp,.034_dp,.034_dp])
    euro=hw_bermudan_swaption(hw_short_rate(0.07_dp,0.013_dp),qf_put,fine,discounts, &
             fine(2:),[0.0_dp,.034_dp,.034_dp,.034_dp],[.true.,.false.,.false.,.false.],750)
    if (euro%status/=qf_ok.or.analytic%status/=qf_ok) error stop "Jamshidian status"
    if (abs(euro%price-analytic%price)>1.0e-5_dp) error stop "Jamshidian convergence"
    print '(a,es12.4)',"Fine tree vs analytic Jamshidian price difference ",abs(euro%price-analytic%price)

    berm=hw_bermudan_swaption(hw_short_rate(0.07_dp,0.0_dp),qf_call,fine,discounts, &
             fine(2:),[9.0_dp,0.02_dp,0.02_dp,0.02_dp],[.true.,.true.,.true.,.false.],32)
    rates(1:3)=discounts(2:4)-discounts(5)-0.02_dp*[sum(discounts(3:)),sum(discounts(4:)),discounts(5)]
    if (berm%status/=qf_ok) error stop "deterministic status"
    if (abs(berm%price-max(0.0_dp,maxval(rates(:3))))>1.0e-14_dp) error stop "deterministic limit"
    berm=hw_bermudan_swaption(hw_short_rate(0.07_dp,0.01_dp),qf_call,fine,discounts, &
             fine(2:),[0.0_dp,0.02_dp,0.02_dp,0.02_dp],[.true.,.true.,.true.,.true.],32)
    if (berm%status/=qf_invalid) error stop "exercise on maturity accepted"
end program test_hw_bermudan
