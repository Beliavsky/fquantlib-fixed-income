program test_market_capfloor
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_is_finite
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_market_capfloor
    implicit none
    type(ois_discount_curve) :: curve
    type(optionlet_terms) :: terms(5),one
    type(market_optionlet_result) :: result,up,down,put
    type(market_optionlet_result), allocatable :: rows(:)
    character(10) :: ad,ed,fs,ps
    real(dp) :: df,v,shift,price,vega,p0,v0,caps(5),floors(5),err(6),check(4,5),nan
    integer :: unit,np,i,j,a,b,model,kind,status,failed
    open(newunit=unit,file="fixtures/market_capfloor.txt",status="old",action="read")
    read(unit,*) np,ad,ed
    if (np/=33) error stop "fixture count"
    a=iso_day(ad)
    b=iso_day(ed)
    err=0
    do i=1,np
        read(unit,*) model,kind,shift,v,df,p0,v0
        curve=make_ois_curve([a,b],[1._dp,df])
        do j=1,5
            read(unit,*) fs,ps,terms(j)%notional,terms(j)%accrual,terms(j)%gearing,terms(j)%spread, &
                terms(j)%index_rate,terms(j)%expiry_time,caps(j),floors(j),check(:,j)
            terms(j)%fixing_day=iso_day(fs)
            terms(j)%payment_day=iso_day(ps)
            terms(j)%fixed=terms(j)%fixing_day<=a
        end do
        select case(kind)
        case(1)
            call price_market_capfloor(terms,curve,qf_call,caps,spread(v,1,5),model,rows,price,vega,status,failed,shift)
        case(2)
            call price_market_capfloor(terms,curve,qf_put,floors,spread(v,1,5),model,rows,price,vega,status,failed,shift)
        case(3)
            call price_market_capfloor(terms,curve,qf_call,caps,spread(v,1,5),model, &
                rows,price,vega,status,failed,shift,floors,spread(v,1,5))
        end select
        if (status/=qf_ok.or.failed/=0) error stop "strip rejected"
        if (.not.all(ieee_is_finite([price,vega,rows%price,rows%vega,rows%forward_delta,rows%discount]))) &
            error stop "nonfinite result"
        err(:2)=max(err(:2),abs([price-p0,vega-v0]))
        do j=1,5
            err(3:)=max(err(3:),abs([rows(j)%price,rows(j)%vega,rows(j)%forward_delta,rows(j)%discount]-check(:,j)))
        end do
    end do
    close(unit)
    print '(i0,a,6es12.4)',np," cap/floor/collar cases; max errors: ",err
    if (any(err>1.e-8_dp)) error stop "QuantLib parity"

    nan=ieee_value(0._dp,ieee_quiet_nan)
    one=optionlet_terms(a-5,a+3,1.e6_dp,.25_dp,1.2_dp,.002_dp,-.015_dp,0._dp,.true.)
    result=price_market_optionlet(one,curve,qf_put,-.01_dp,nan,capfloor_black)
    if (result%status/=qf_ok.or.result%vega/=0.or.result%forward_delta/=0) error stop "known fixing"
    call near(result%price,1500._dp*result%discount,1.e-10_dp)
    one%fixed=.false.
    result=price_market_optionlet(one,curve,qf_put,-.01_dp,.01_dp,capfloor_normal)
    if (result%status/=qf_invalid) error stop "missing known fixing"
    one%payment_day=a
    result=price_market_optionlet(one,curve,qf_put,-.01_dp,nan,capfloor_normal)
    if (result%status/=qf_ok.or.result%price/=0.0_dp) error stop "same-day payment must be omitted"
    one%fixing_day=a+15
    one%payment_day=b+1
    one%expiry_time=15._dp/365
    result=price_market_optionlet(one,curve,qf_put,-.01_dp,.01_dp,capfloor_normal)
    if (result%status/=qf_outside_bounds) error stop "extrapolated discount"
    one%payment_day=a+110
    do model=1,2
        shift=merge(.05_dp,0._dp,model==1)
        v=merge(.3_dp,.01_dp,model==1)
        result=price_market_optionlet(one,curve,qf_call,-.02_dp,v,model,shift)
        put=price_market_optionlet(one,curve,qf_put,-.02_dp,v,model,shift)
        call near(result%price-put%price,result%discount*one%notional*one%accrual*(.02_dp+.002_dp-1.2_dp*.015_dp),1.e-9_dp)
        up=price_market_optionlet(one,curve,qf_call,-.02_dp,v+1.e-6_dp,model,shift)
        down=price_market_optionlet(one,curve,qf_call,-.02_dp,v-1.e-6_dp,model,shift)
        call near((up%price-down%price)/2.e-6_dp,result%vega,1.e-3_dp)
        result=price_market_optionlet(one,curve,qf_call,-.02_dp,0._dp,model,shift)
        call near(result%price,result%discount*1000._dp,1.e-9_dp)
    end do
    call price_market_capfloor([one,one],curve,qf_call,[-.02_dp,-.02_dp],[.01_dp,-.01_dp], &
        capfloor_normal,rows,price,vega,status,failed)
    if (status/=qf_invalid.or.failed/=2.or.allocated(rows)) error stop "partial strip output"
contains
    subroutine near(x,y,tol)
        real(dp), intent(in) :: x,y,tol
        if (.not.ieee_is_finite(x)) error stop "nonfinite regression result"
        if (abs(x-y)>tol) then
            print *,x,y,tol
            error stop "edge regression failure"
        end if
    end subroutine near
end program test_market_capfloor
