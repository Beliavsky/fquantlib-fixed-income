program test_cms_tsr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_cms_tsr
    implicit none
    type(ois_discount_curve) :: curve,cup
    type(cms_tsr_result) :: raw,col
    integer :: a,b,s,p,n,l,u,i,j,model,days(10)
    real(dp) :: vol,shift,low,hi,f,mr,t,nom,acc,gear,spread,cap,floor,ds,dc,ref(5),err(5),tau(10),expect(5)
    real(dp), parameter :: no_grid(0)=[real(dp)::]
    character(10) :: av,bv,sv,pv,dv
    open(newunit=u,file="fixtures/cms_tsr.txt",action="read",status="old")
    read(u,*) n,av,bv
    if (n/=128) error stop "CMS fixture count"
    a=iso_day(av)
    b=iso_day(bv)
    err=0
    do i=1,n
        read(u,*) model,l,sv,pv,vol,shift,low,hi,f,mr,t,nom,acc,gear,spread,cap,floor,ds,dc,ref
        s=iso_day(sv)
        p=iso_day(pv)
        curve=make_ois_curve([a,b],[1._dp,ds])
        cup=make_ois_curve([a,b],[1._dp,dc])
        do j=1,l
            read(u,*) dv,tau(j)
            days(j)=iso_day(dv)
        end do
        raw=price_cms_tsr(s,p,nom,acc,gear,spread,f,days(:l),tau(:l),curve,mr,t,model,no_grid,[vol],low,hi, &
                          shift,cup)
        col=price_cms_tsr(s,p,nom,acc,gear,spread,f,days(:l),tau(:l),curve,mr,t,model,no_grid,[vol],low,hi, &
                          shift,cup,cap=cap,floor=floor)
        if (raw%status/=qf_ok.or.col%status/=qf_ok) then
            print *,i,raw%status,col%status
            error stop "CMS pricing failed"
        end if
        expect=[raw%rate,col%rate,col%pv,col%caplet_rate,col%floorlet_rate]
        if (.not.all(ieee_is_finite(expect))) error stop "nonfinite price"
        err=max(err,abs(expect-ref))
    end do
    close(u)
    print '(i0,a,5es12.4)',n," QuantLib CMS cases; max raw/collared rate, PV, caplet/floorlet rate errors: ",err
    if (any(err>[2.e-9_dp,2.e-9_dp,.002_dp,2.e-9_dp,2.e-9_dp])) error stop "CMS QuantLib parity"

    s=a+730
    p=a+int(2.5_dp*365)
    ! Use fractionally interpolated coupon discount only through whole dates;
    ! reference below uses 912/365 years for the coupon payment.
    curve=make_ois_curve([a,a+20*365],[1._dp,exp(-.027_dp*20)])
    days=[(a+(j+2)*365,j=1,10)]
    tau=1
    raw=price_cms_tsr(s,p,1.e6_dp,.5_dp,1._dp,0._dp,.031_dp,days,tau,curve,.03_dp,2._dp, &
        capfloor_normal,no_grid,[.01_dp],-.15_dp,.16_dp)
    if (raw%status/=qf_ok) error stop "analytic normal case"
    call near(raw%convexity,raw%linear_slope*.01_dp**2*2)
    col=price_cms_tsr(s,p,1.e6_dp,.5_dp,1._dp,0._dp,.031_dp,days,tau,curve,.03_dp,2._dp, &
        capfloor_normal,[-.10_dp,.01_dp,.031_dp,.05_dp,.16_dp],[.020_dp,.014_dp,.010_dp,.011_dp,.018_dp], &
        -.10_dp,.16_dp,cap=.043_dp,floor=.018_dp)
    if (col%status/=qf_ok) error stop "smile case"
    open(newunit=u,file="fixtures/cms_tsr_smile.txt",action="read",status="old")
    read(u,*) ref
    close(u)
    expect=[col%linear_slope,col%convexity,col%caplet_rate,col%floorlet_rate,col%rate]
    do j=1,5
        call near(expect(j),ref(j))
    end do
    col=price_cms_tsr(s,p,1.e6_dp,.5_dp,1._dp,0._dp,.031_dp,days,tau,curve,.03_dp,2._dp, &
        capfloor_normal,no_grid,[.01_dp],-.15_dp,.16_dp,cap=.04_dp,floor=.04_dp)
    call near(col%rate,.04_dp)
    col=price_cms_tsr(a-3,a+2,1.e6_dp,.5_dp,1.2_dp,.001_dp,0._dp,days(:0),tau(:0),curve,0._dp,0._dp, &
        capfloor_black,no_grid,no_grid,0._dp,0._dp,fixing_rate=-.02_dp,floor=-.018_dp)
    if (col%status/=qf_ok) error stop "realized negative fixing"
    call near(col%rate,-.018_dp)
    call near(col%convexity,0._dp)
    col=price_cms_tsr(a,a+2,1.e6_dp,.5_dp,1._dp,0._dp,0._dp,days(:0),tau(:0),curve,0._dp,0._dp, &
        capfloor_normal,no_grid,no_grid,0._dp,0._dp)
    if (col%status/=qf_invalid) error stop "today missing fixing"
contains
    subroutine near(x,y)
        real(dp), intent(in) :: x,y
        if (.not.ieee_is_finite(x)) error stop "nonfinite benchmark"
        if (abs(x-y)>2.e-11_dp) then
            print *,x,y
            error stop "CMS benchmark mismatch"
        end if
    end subroutine near
end program test_cms_tsr
