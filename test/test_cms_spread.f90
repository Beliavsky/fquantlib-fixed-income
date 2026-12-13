program test_cms_spread
    use qf_equity, only: dp, qf_ok, qf_invalid
    use qf_cms_spread, only: price_cms_spread, cms_spread_result, capfloor_black, capfloor_normal
    implicit none
    type(cms_spread_result) :: c, p, collar, pair(2)
    real(dp) :: a,b,g1,g2,v1,v2,rho,t,n,ac,df,g,s,k,d1,d2,raw,qc,qp,oc,op,err
    integer :: j,rows,model,u
    open(newunit=u,file="fixtures/cms_spread.txt",action="read",status="old")
    read(u,*) rows
    err=0
    do j=1,rows
        read(u,*) a,b,g1,g2,v1,v2,rho,t,model,n,ac,df,g,s,k,d1,d2,raw,qc,qp,oc,op
        c=price_cms_spread(a,b,g1,g2,v1,v2,rho,t,model,n,ac,df,g,s,cap=k,shift1=d1,shift2=d2)
        p=price_cms_spread(a,b,g1,g2,v1,v2,rho,t,model,n,ac,df,g,s,floor=k,shift1=d1,shift2=d2)
        collar=price_cms_spread(a,b,g1,g2,v1,v2,rho,t,model,n,ac,df,g,s,cap=k,floor=k,shift1=d1,shift2=d2)
        if (any([c%status,p%status,collar%status]/=qf_ok)) error stop 'fixture status'
        if (min(c%caplet_rate,p%floorlet_rate)<0) error stop 'negative optionlet'
        if (max(abs(c%caplet_rate-oc),abs(p%floorlet_rate-op))>4.e-13_dp) error stop 'SciPy independent'
        if (max(abs(c%uncapped_rate-raw),abs(collar%rate-k))>2.e-14_dp) error stop 'parity'
        if (abs(c%pv-(raw-c%caplet_rate)*n*ac*df)>1.e-10_dp) error stop 'PV'
        if (j<rows) then
            err=max(err,abs(c%caplet_rate-qc),abs(p%floorlet_rate-qp))
        else
            if (qp>=0.or.p%floorlet_rate<=0) error stop 'unequal shift negative-strike regression'
        end if
    end do
    close(u)
    if (err>4.e-13_dp) error stop 'QuantLib agreement'
    print '(a,i0,a,es12.4)', 'CMS spread: ', 2*(rows-1), ' QuantLib optionlets, max rate error ',err

    ! Exact shifted exchange, with negative raw strike and distinct displacements.
    c=price_cms_spread(.030_dp,.025_dp,1._dp,-1._dp,.30_dp,.20_dp,.50_dp,1._dp,capfloor_black, &
        1.e6_dp,.50_dp,.98_dp,1._dp,0._dp,cap=-.010_dp,floor=-.010_dp,shift1=.020_dp,shift2=.010_dp)
    if (c%status/=qf_ok.or.c%pv_error_estimate/=0) error stop 'exact exchange status'
    if (abs(c%caplet_rate*490000-7571.3528474_dp)>2.e-7_dp .or. &
        abs(c%floorlet_rate*490000-221.3528474_dp)>2.e-7_dp) error stop 'exact exchange'
    ! Equal vol and perfect correlation make a normal ATM spread deterministic.
    c=price_cms_spread(.024_dp,.024_dp,1._dp,-1._dp,.009_dp,.009_dp,1._dp,1._dp,capfloor_normal, &
        1.e6_dp,.5_dp,.98_dp,1._dp,0._dp,cap=0._dp,floor=0._dp)
    if (c%status/=qf_ok.or.c%caplet_rate/=0.or.c%floorlet_rate/=0) error stop 'normal lockstep'
    ! Perfect negative correlation: the normal standard deviations add.
    c=price_cms_spread(.024_dp,.024_dp,1._dp,-1._dp,.009_dp,.009_dp,-1._dp,1._dp,capfloor_normal, &
        1.e6_dp,.5_dp,.98_dp,1._dp,0._dp,cap=0._dp)
    if (c%status/=qf_ok.or.abs(c%caplet_rate-.018_dp/sqrt(2*acos(-1._dp)))>1.e-15_dp) error stop 'normal anticorrelation'
    ! Positive raw strike can still imply negative shifted strike; equal shocks use a Black reduction.
    c=price_cms_spread(.030_dp,.025_dp,1._dp,-1._dp,.20_dp,.20_dp,1._dp,1._dp,capfloor_black, &
        1.e6_dp,.5_dp,.98_dp,1._dp,0._dp,cap=.001_dp,shift1=.01_dp,shift2=.02_dp)
    p=price_cms_spread(.04_dp-.005_dp,.045_dp-.005_dp,1._dp,-1._dp,.20_dp,.20_dp,1._dp,1._dp,capfloor_black, &
        1.e6_dp,.5_dp,.98_dp,1._dp,0._dp,cap=-.009_dp,shift1=.005_dp,shift2=.005_dp)
    if (c%status/=qf_ok.or.p%status/=qf_ok) error stop 'shift equivalence status'
    if (abs(c%caplet_rate-p%caplet_rate)>1.e-14_dp) error stop 'shift equivalence'
    ! Known fixing bypasses model inputs, but respects both coupon-level strikes.
    pair=price_cms_spread(0._dp,0._dp,1._dp,-1._dp,0._dp,0._dp,0._dp,0._dp,0, &
        1000._dp,.25_dp,1._dp,20._dp,0._dp,cap=.20_dp,floor=0._dp,fixing_rate=[-.002_dp,.012_dp])
    if (any(pair%status/=qf_ok).or.abs(pair(1)%pv)>1.e-14_dp.or.abs(pair(2)%pv-50)>1.e-13_dp) error stop 'fixed'
    c=price_cms_spread(.030_dp,.025_dp,1._dp,-1._dp,.3_dp,.2_dp,1.001_dp,1._dp,capfloor_black, &
        1.e6_dp,.5_dp,.98_dp,1._dp,0._dp,cap=.001_dp)
    if (c%status/=qf_invalid) error stop 'invalid correlation'
end program test_cms_spread
