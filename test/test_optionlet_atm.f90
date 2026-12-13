program test_optionlet_atm
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_is_nan
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_market_capfloor, only: optionlet_terms,capfloor_normal
    use qf_optionlet_atm
    implicit none
    type(optionlet_terms) :: terms(7),sample(2)
    type(ois_discount_curve) :: curve
    type(atm_optionlet_surface) :: surface
    type(atm_fit_report) :: report
    real(dp) :: base(7,5),x(5),tgt(3),cut(3),spr(3),prem(3),df(4),shift,errors(5),local(2,2),v
    real(dp) :: xq(8,7),vq(8,7)
    real(dp), allocatable :: outx(:),outv(:)
    integer :: u,np,n,m,h,nd,dates(4),cnt(3),p,model,i,j,k,a
    character(10) :: td,pd
    open(newunit=u,file="fixtures/optionlet_atm.txt",action="read",status="old")
    read(u,*) np,n,m,h,nd
    if (np/=4.or.n/=7.or.m/=5.or.h/=3.or.nd/=4) error stop "ATM fixture dimensions"
    errors=0
    do p=1,np
        read(u,*) model,shift
        do i=1,nd
            read(u,*) td,df(i)
            dates(i)=iso_day(td)
        end do
        curve=make_ois_curve(dates,df)
        read(u,*) x
        do i=1,h
            read(u,*) cnt(i),tgt(i),cut(i),spr(i),prem(i)
        end do
        ! Load both the base and adjusted QuantLib nodes.
        do i=1,n
            read(u,*) td,pd,terms(i)%accrual,terms(i)%index_rate,terms(i)%expiry_time
            terms(i)%fixing_day=iso_day(td)
            terms(i)%payment_day=iso_day(pd)
            terms(i)%notional=1.0_dp
            read(u,*) base(i,:)
            read(u,*) j
            do k=1,j
                read(u,*) xq(k,i),vq(k,i)
            end do
        end do
        call fit_atm_optionlet_surface(terms,curve,x,base,cnt,tgt,model,surface,report,shift)
        if (report%status/=qf_ok) then
            print *,p,report%status,report%failed_quote,report%failed_row
            error stop "ATM fit failed"
        end if
        errors(:4)=max(errors(:4),[maxval(abs(report%strikes-cut)),maxval(abs(report%spreads-spr)), &
            maxval(abs(report%target_price-prem)),maxval(abs(report%repricing_error))])
        do i=1,n
            call atm_optionlet_nodes(surface,i,outx,outv)
            if (size(outx)/=m+count(cnt>=i).or.any(outx(2:)<=outx(:size(outx)-1))) error stop "misassembled grid"
            if (maxval(abs(outx-xq(:size(outx),i)))>1.e-12_dp) error stop "reference strikes"
            errors(5)=max(errors(5),maxval(abs(outv-vq(:size(outx),i))))
            do j=1,m
                v=atm_optionlet_vol(surface,terms(i)%expiry_time,x(j))
                call near(v,base(i,j),1.e-13_dp)
            end do
            do j=1,h
                if (cnt(j)<i) cycle
                v=atm_optionlet_vol(surface,terms(i)%expiry_time,cut(j))
                errors(5)=max(errors(5),abs(v-linear(x,base(i,:),cut(j))-spr(j)))
            end do
        end do
    end do
    close(u)
    print '(a,5es12.4)',"12 QuantLib ATM caps: max strike/spread/price/reprice/node-vol errors ",errors
    if (any(errors>[1.e-12_dp,8.e-7_dp,1.e-12_dp,1.e-12_dp,8.e-7_dp])) error stop "ATM parity"
    a=iso_day("2027-01-15")
    curve=make_ois_curve([a,a+1000],[1._dp,1._dp])
    sample(1)=optionlet_terms(a+365,a+450,490000._dp,1._dp,1._dp,0._dp,.02_dp,1._dp,.false.)
    sample(2)=optionlet_terms(a+730,a+820,490000._dp,1._dp,1._dp,0._dp,.02_dp,2._dp,.false.)
    local(1,:)=.006_dp
    local(2,:)=.008_dp
    call fit_atm_optionlet_surface(sample,curve,[.01_dp,.03_dp],local,[1,2],[.007_dp,.010_dp], &
                                  capfloor_normal,surface,report)
    if (report%status/=atm_conflicting_node.or.report%failed_quote/=2.or.report%failed_row/=1) &
        error stop "conflicting ATM nodes not caught"
    call near(report%existing_vol,.007_dp,1.e-12_dp)
    call near(report%requested_vol,.008828427124746_dp,1.e-12_dp)
    if (.not.ieee_is_nan(atm_optionlet_vol(surface,1._dp,.02_dp))) error stop "partial surface leaked"
    call fit_atm_optionlet_surface(sample,curve,[.02_dp,.03_dp],local,[1],[.007_dp],capfloor_normal,surface,report)
    if (report%status/=atm_conflicting_node.or.report%failed_quote/=1) error stop "base node conflict not caught"
    call fit_atm_optionlet_surface(sample,curve,[.01_dp,.03_dp],local,[1,2], &
        [.007_dp,(.007_dp+.009_dp*sqrt(2._dp))/(1+sqrt(2._dp))],capfloor_normal,surface,report)
    if (report%status/=qf_ok) error stop "compatible repeated strike not coalesced"
    call atm_optionlet_nodes(surface,1,outx,outv)
    if (size(outx)/=3) error stop "same ATM strike duplicated"
    call near(atm_optionlet_vol(surface,1.5_dp,.02_dp),.008_dp,1.e-12_dp)
    if (.not.ieee_is_nan(atm_optionlet_vol(surface,1.5_dp,.04_dp))) error stop "unexpected extrapolation"
    local=.006_dp
    call fit_atm_optionlet_surface(sample,curve,[.0175_dp,.0225_dp],local,[1],[.009_dp],capfloor_normal,surface,report)
    if (report%status/=qf_ok.or..not.report%butterfly_violation(1).or.report%decreasing_violation(1)) &
        error stop "negative butterfly missed"
    call near(report%target_price(1),490000._dp*.009_dp/sqrt(2*acos(-1._dp)),1.e-9_dp)
contains
    subroutine near(value,target,tol)
        real(dp), intent(in) :: value,target,tol
        if (.not.ieee_is_finite(value)) error stop "nonfinite result"
        if (abs(value-target)>tol) then
            print *,value,target,tol
            error stop "value differs"
        end if
    end subroutine near
    pure real(dp) function linear(x,y,z) result(out)
        real(dp), intent(in) :: x(:),y(:),z
        integer :: i
        i=1
        do while (i<size(x)-1)
            if (z<=x(i+1)) exit
            i=i+1
        end do
        out=y(i)+(y(i+1)-y(i))*(z-x(i))/(x(i+1)-x(i))
    end function linear
end program test_optionlet_atm
