program test_rate_basis
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_ois, only: ois_discount_curve,make_ois_schedule,make_ois_curve,ois_df,ois_curve_reference_day
    use qf_rate_basis
    implicit none
    type(ois_discount_curve) :: overnight,discount,term,anchor
    type(basis_bootstrap_report) :: report
    type(basis_swap_result) :: val
    type(basis_swap_terms), allocatable :: swaps(:)
    type(basis_swap_terms) :: h,checks(2),coext
    real(dp), allocatable :: quotes(:),dfs(:)
    integer, allocatable :: legs(:),pillars(:)
    real(dp) :: rate,disc,err(3),expected(6),computed(6)
    integer :: u,n,i,j,ref,np,nh,m,k,total,ext

    open(newunit=u,file='fixtures/rate_basis.txt',status='old',action='read')
    read(u,*) n
    err=0
    total=0
    ext=0
    do i=1,n
        read(u,*) ref,rate,disc,np,nh
        overnight=make_ois_curve(ref+[0,2500],[1._dp,exp(-rate*2500/365)])
        discount=make_ois_curve(ref+[0,2500],[1._dp,exp(-disc*2500/365)])
        allocate(swaps(np),quotes(np),dfs(np),legs(np),pillars(np))
        do j=1,np
            read(u,*) legs(j),quotes(j),pillars(j),dfs(j),m,k
            swaps(j)=read_swap(u,m,k,ext)
            if (basis_swap_pillar(swaps(j))/=pillars(j)) error stop 'QuantLib basis helper pillar mismatch'
        end do
        call bootstrap_term_basis_curve(swaps,quotes,legs,overnight,discount,term,report)
        if (report%status/=qf_ok) then
            print *,i,report%status,report%failed_input
            error stop 'QuantLib basis panel failed'
        end if
        err(1)=max(err(1),maxval(abs(ois_df(term,pillars)-dfs)))
        err(2)=max(err(2),report%max_abs_repricing_error)
        do j=1,nh
            read(u,*) expected,m,k
            h=read_swap(u,m,k)
            val=price_rate_basis_swap(h,overnight,term,discount,0._dp,basis_on_overnight)
            if (val%status/=qf_ok) error stop 'held-out basis swap failed'
            computed=[val%fair_on_overnight,val%fair_on_term,val%overnight_pv,val%term_pv, &
                      val%overnight_annuity,val%term_annuity]
            err(3)=max(err(3),maxval(abs(computed-expected)))
            total=total+1
        end do
        deallocate(swaps,quotes,dfs,legs,pillars)
    end do
    close(u)
    print '(i0,a,i0,a,i0,a)',n,' QuantLib fitted curves, ',total,' held-out swaps, ',ext,' pillars set by fixing end'
    print '(a,3es13.5)','Maximum errors (QuantLib DF, calibration, holdout): ',err
    if (any(err>[2.e-11_dp,1.e-12_dp,2.e-11_dp])) error stop 'basis swap parity'
    if (total==0.or.ext==0) error stop 'missing holdouts or extended pillars'

    ! Independent two-curve fixture, actual 90- and 180-day ACT/360 periods.
    overnight=make_ois_curve(ref+[0,90,180],[1._dp,.991_dp,.980_dp])
    discount=make_ois_curve(ref+[0,90,180],[1._dp,.991_dp,.979_dp])
    checks(1)=make_basis_swap_terms(make_ois_schedule(ref+[0,90],ref+[90],[.25_dp]), &
                                   ref+[0,90],ref+[90],ref+[0],ref+[90],[.25_dp],[.25_dp])
    checks(2)=make_basis_swap_terms(make_ois_schedule(ref+[0,180],ref+[180],[.5_dp]), &
                                   ref+[0,90,180],ref+[90,180],ref+[0,90],ref+[90,180],[.25_dp,.25_dp],[.25_dp,.25_dp])
    call bootstrap_term_basis_curve(checks,[.0040770979216997_dp,.0052087655955955_dp], &
                                    [basis_on_overnight,basis_on_overnight],overnight,discount,term,report)
    if (report%status/=qf_ok) error stop 'independent basis curve'
    if (any(abs(ois_df(term,ref+[90,180])-[.990_dp,.9775_dp])>1.e-13_dp)) error stop 'independent DFs'
    val=price_rate_basis_swap(checks(2),overnight,term,discount,-.0051770370742010_dp,basis_on_term)
    if (val%status/=qf_ok) error stop 'basis term pricing'
    if (abs(val%npv)>1.e-13_dp.or.abs(val%fair_on_term+.0051770370742010_dp)>1.e-13_dp) error stop 'term basis sign'
    if (abs(val%fair_on_term+val%fair_on_overnight)<3.e-5_dp) error stop 'different basis annuities matter'
    val=price_rate_basis_swap(checks(2),overnight,term,term,.0052087655955955_dp,basis_on_overnight)
    if (val%status/=qf_ok.or.abs(1.e6_dp*val%npv-5.236223_dp)>1.e-6_dp) error stop 'self-discounting changes NPV'

    anchor=make_ois_curve(ref+[0,90],[1._dp,.990_dp])
    call bootstrap_term_basis_curve(checks(2:),[-.0051770370742010_dp],[basis_on_term], &
                                    overnight,discount,term,report,anchor)
    if (report%status/=qf_ok) error stop 'term curve anchor'
    if (abs(ois_df(term,ref+90)-.990_dp)>1.e-15_dp) error stop 'anchor preserved'
    if (abs(ois_df(term,ref+180)-.9775_dp)>1.e-13_dp) error stop 'anchor suffix fit'

    call bootstrap_term_basis_curve(checks,[.001_dp,.002_dp],[basis_on_term,basis_on_term], &
                                    overnight,discount,term,report,anchor)
    if (report%status/=qf_invalid.or.report%failed_input/=1) error stop 'overlapping term pillars rejected'
    if (ois_curve_reference_day(term)/=0) error stop 'do not return partial basis curve'

    ! No discount coverage for the final payment; do not substitute term pseudo-discounts.
    discount=make_ois_curve(ref+[0,90],[1._dp,.991_dp])
    call bootstrap_term_basis_curve(checks(2:),[.002_dp],[basis_on_term],overnight,discount,term,report,anchor)
    if (report%status/=qf_outside_bounds.or.report%failed_input/=1) error stop 'must supply payment discounts'
    if (ois_curve_reference_day(term)/=0) error stop 'do not return partial basis curve'

    ! Unattainable negative basis on a single long-term simple coupon.
    overnight=make_ois_curve(ref+[0,1825],[1._dp,exp(-.04_dp*5)])
    discount=make_ois_curve(ref+[0,1825],[1._dp,exp(-.035_dp*5)])
    coext=make_basis_swap_terms(make_ois_schedule(ref+[0,1825],ref+[1825],[5._dp]), &
                                ref+[0,1825],ref+[1825],ref+[0],ref+[1825],[5._dp],[5._dp])
    call bootstrap_term_basis_curve([coext],[-.50_dp],[basis_on_overnight],overnight,discount,term,report)
    if (report%status/=qf_outside_bounds.or.report%failed_input/=1) error stop 'unattainable basis quote'
    if (report%bracket_low<=-.50_dp.or.ois_curve_reference_day(term)/=0) error stop 'report unattainable bracket'
contains
    function read_swap(u,m,k,extensions) result(s)
        integer, intent(in) :: u,m,k
        integer, optional, intent(inout) :: extensions
        type(basis_swap_terms) :: s
        integer :: oa(m+1),op(m),ta(k+1),tp(k),ts(k),te(k)
        real(dp) :: oy(m),ty(k),iy(k)
        read(u,*) oa
        read(u,*) op
        read(u,*) oy
        read(u,*) ta
        read(u,*) tp
        read(u,*) ts
        read(u,*) te
        read(u,*) ty
        read(u,*) iy
        s=make_basis_swap_terms(make_ois_schedule(oa,op,oy),ta,tp,ts,te,ty,iy)
        if (present(extensions)) then
            if (maxval(te)>max(maxval(op),maxval(tp))) extensions=extensions+1
        end if
    end function read_swap
end program test_rate_basis
