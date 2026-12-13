program test_bond_forward
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds,qf_expired
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_treasury_bond, only: treasury_bond,make_treasury_bond
    use qf_bond_forward, only: bond_forward_result,price_bond_forward
    implicit none
    type(treasury_bond) :: bond
    type(ois_discount_curve) :: funding,income
    type(bond_forward_result) :: out
    integer :: s,t,a,c,m,i,n,u,sgn
    character(10) :: ss,tt
    real(dp) :: coupon,spot,strike,dti,dmi,ref(4),err(4)
    real(dp), parameter :: tol=1.0e-11_dp, ds=.9995_dp, cdf=.985_dp, tdf=.98_dp, mdf=.96_dp
    m=iso_day("2029-10-14")
    open(newunit=u,file="fixtures/bond_forward.txt",action="read",status="old")
    read(u,*) n
    if (n/=168) error stop "bad fixture count"
    err=0
    do i=1,n
        read(u,*) ss,tt,coupon,sgn,spot,strike,dti,dmi,ref
        s=iso_day(ss)
        t=iso_day(tt)
        bond=make_treasury_bond("2026-10-14","2029-10-14",coupon)
        funding=make_ois_curve([s,t],[1.0_dp,dti])
        income=make_ois_curve([s,m],[1.0_dp,dmi])
        out=price_bond_forward(bond,s,t,spot,strike,real(sgn,dp)*100,funding,income)
        if (out%status/=qf_ok) error stop "QuantLib parity input"
        err=max(err,abs([out%dirty,out%clean,out%coupon_pv,out%npv]-ref))
    end do
    close(u)
    if (any(err>tol)) then
        print *,err
        error stop "QuantLib parity errors"
    end if
    print '(i0,a,4es12.4)',n," QuantLib cases; max dirty/clean/coupon PV/NPV errors: ",err

    a=iso_day("2027-01-04")
    s=iso_day("2027-01-06")
    c=iso_day("2027-04-14")
    t=iso_day("2027-05-14")
    m=iso_day("2027-10-14")
    bond=make_treasury_bond("2026-10-14","2027-10-14",.05_dp)
    spot=(2.5_dp*cdf+102.5_dp*mdf)/ds
    funding=make_ois_curve([a,s,c,t,m],[1.0_dp,ds,cdf,tdf,mdf])
    out=price_bond_forward(bond,s,t,spot,100.0_dp,100000.0_dp,funding)
    if (out%status/=qf_ok) error stop "settlement lag"
    call near(out%dirty,100.40816326530611_dp)
    call near(out%clean,99.99832719973234_dp)
    call near(out%npv,400.0_dp,1.0e-8_dp)
    out=price_bond_forward(bond,s,t,spot,100.0_dp,-100.0_dp,funding)
    call near(out%dirty,100.40816326530611_dp)
    call near(out%npv,-.4_dp)
    income=make_ois_curve([a,c],[1.0_dp,.990_dp])
    out=price_bond_forward(bond,s,t,spot,100.0_dp,100.0_dp,funding,income)
    call near(out%dirty,100.39540816326532_dp)
    out=price_bond_forward(bond,s,c,spot,100.0_dp,100.0_dp,funding)
    call near(out%dirty,99.8984771573604_dp)
    call near(out%delivery_accrued,0.0_dp)
    out=price_bond_forward(bond,c,t,102.5_dp*mdf/cdf,100.0_dp,0.0_dp,funding)
    call near(out%dirty,100.40816326530611_dp)
    call near(out%coupon_pv,0.0_dp)
    call near(out%npv,0.0_dp)
    out=price_bond_forward(bond,s,m,spot,100.0_dp,100.0_dp,funding)
    if (out%status/=qf_expired) error stop "maturity delivery accepted"
    income=make_ois_curve([s,c],[1.0_dp,.990_dp])
    out=price_bond_forward(bond,s,t,spot,100.0_dp,100.0_dp,funding,income)
    if (out%status/=qf_invalid) error stop "different origin accepted"
    income=make_ois_curve([a,s],[1.0_dp,ds])
    out=price_bond_forward(bond,s,t,spot,100.0_dp,100.0_dp,funding,income)
    if (out%status/=qf_outside_bounds) error stop "income extrapolated"
contains
    subroutine near(x,y,tolerance)
        real(dp), intent(in) :: x,y
        real(dp), intent(in), optional :: tolerance
        real(dp) :: limit
        limit=tol
        if (present(tolerance)) limit=tolerance
        if (.not.ieee_is_finite(x)) error stop "nonfinite forward result"
        if (abs(x-y)>limit) then
            print *,x,y
            error stop "independent forward regression"
        end if
    end subroutine near
end program test_bond_forward
