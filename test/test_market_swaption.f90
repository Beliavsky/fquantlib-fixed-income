program test_market_swaption
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use qf_equity, only: dp, qf_call, qf_put, qf_ok, qf_invalid, qf_expired, qf_at_lower, qf_ill_conditioned, iv_result
    use qf_market_swaption
    implicit none
    type(swaption_terms) :: terms
    type(market_swaption_result) :: out,other
    type(iv_result) :: iv
    real(dp), allocatable :: ft(:),fd(:),ct(:),fl(:),ds(:),fw(:)
    real(dp) :: strike,t,vol,shift,spread,start,price,delta,vega,forward,k,ann,err(6),iv_error
    integer :: u,n,i,nf,nl,side,model,settlement,nis
    open(newunit=u,file="fixtures/market_swaption.txt",action="read",status="old")
    read(u,*)
    read(u,*) n
    err=0.0_dp
    iv_error=0.0_dp
    nis=0
    do i=1,n
        read(u,*) nf,nl,side,model,settlement,strike,t,vol,shift,spread,start,price,delta,vega,forward,k,ann
        allocate(ft(nf),fd(nf),ct(nf),fl(nl),ds(nl),fw(nl))
        read(u,*) ft
        read(u,*) fd
        read(u,*) ct
        read(u,*) fl
        read(u,*) ds
        read(u,*) fw
        if (settlement==1) then
            terms=make_swaption_terms(ft,fd,fl,ds,fw,spread,ct,start,1)
        else
            terms=make_swaption_terms(ft,fd,fl,ds,fw,spread)
        end if
        out=market_swaption(terms,side,strike,t,vol,model,shift)
        if (out%status/=qf_ok) error stop "swaption status"
        call compare(out%price,price,err(1),3e-13_dp)
        call compare(out%forward_delta,delta,err(2),3e-11_dp)
        call compare(out%vega,vega,err(3),3e-12_dp)
        call compare(out%forward,forward,err(4),3e-15_dp)
        call compare(out%effective_strike,k,err(5),3e-15_dp)
        call compare(out%annuity,ann,err(6),5e-13_dp)
        if (out%vega>1e-5_dp) then
            iv=market_swaption_iv(terms,side,strike,t,price,model,shift)
            if (iv%status/=qf_ok) error stop "implied vol status"
            call compare(iv%vol,vol,iv_error,5e-10_dp)
            nis=nis+1
        end if
        deallocate(ft,fd,ct,fl,ds,fw)
    end do
    close(u)
    print '(a,i0,a,6es12.4)', "QuantLib swaptions: ",n,", max price/delta/vega/forward/strike/annuity errors ",err
    print '(a,i0,a,es12.4)', "Implied-volatility inversions: ",nis,", max error ",iv_error

    terms=make_swaption_terms([1.0_dp],[1.0_dp],[1.0_dp],[1.0_dp],[-0.02_dp],0.0_dp)
    out=market_swaption(terms,qf_call,-0.03_dp,1.0_dp,0.2_dp,swaption_black,0.03_dp)
    if (out%status/=qf_ok) error stop "zero shifted strike"
    call compare(out%price,0.01_dp,err(1),1e-16_dp)
    iv=market_swaption_iv(terms,qf_call,-0.03_dp,1.0_dp,out%price,swaption_black,0.03_dp)
    if (iv%status/=qf_ill_conditioned) error stop "vol not identified at zero shifted strike"
    out=market_swaption(terms,qf_call,-0.025_dp,1.0_dp,0.2_dp,swaption_black)
    if (out%status/=qf_invalid) error stop "negative unshifted strike"
    out=market_swaption(terms,qf_call,-0.01_dp,1.0_dp,0.0_dp,swaption_normal)
    if (out%status/=qf_ok) error stop "zero vol"
    iv=market_swaption_iv(terms,qf_call,-0.01_dp,1.0_dp,out%price,swaption_normal)
    if (iv%status/=qf_at_lower) error stop "zero implied vol"
    other=market_swaption(terms,qf_put,-0.01_dp,0.0_dp,0.01_dp,swaption_normal)
    if (other%status/=qf_expired) error stop "expired status"
    call compare(other%price,0.01_dp,err(1),1e-16_dp)
contains
    subroutine compare(x,y,e,tol)
        real(dp), intent(in) :: x,y,tol
        real(dp), intent(inout) :: e
        if (.not.ieee_is_finite(x)) error stop "nonfinite"
        if (abs(x-y)>tol) then
            print *, i,x,y,tol
            error stop "reference mismatch"
        end if
        e=max(e,abs(x-y))
    end subroutine compare
end program test_market_swaption
