! QuantLib 1.44 OvernightIndexFuture and SofrFutureRateHelper adaptation.
! See licenses/quantlib-sofr-futures.txt for attribution.
module qf_sofr_futures
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_no_convergence,qf_outside_bounds
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_df,make_ois_curve,overnight_coupon,ois_coupon_result,ois_bootstrap_report
    implicit none
    private
    integer, parameter, public :: sofr_sr1=1,sofr_sr3=3
    integer, parameter :: max_helpers=2048
    real(dp), parameter :: price_tol=2.e-10_dp
    type, public :: sofr_future
        private
        integer :: kind=0,start=0,finish=0
        integer, allocatable :: fixing_dates(:)
        real(dp), allocatable :: known(:)
        real(dp) :: convexity=0
    end type sofr_future
    type, public :: sofr_future_result
        real(dp) :: rate,imm_price,rounded_final
        integer :: status
        logical :: fully_fixed
    end type sofr_future_result
    public :: make_sofr_future,sofr_future_price,bootstrap_sofr_futures,sofr_future_pillar
contains
    pure elemental function nan() result(x)
        real(dp) :: x
        x=ieee_value(0.0_dp,ieee_quiet_nan)
    end function nan

    ! fixing_dates are full, consecutive overnight value-date boundaries, not publication dates.
    ! known supplies only the realized prefix; a valuation-date fixing may be known or forecast.
    pure function make_sofr_future(kind,start,finish,fixing_dates,known,convexity) result(fut)
        integer, intent(in) :: kind,start,finish,fixing_dates(:)
        real(dp), intent(in) :: known(:),convexity
        type(sofr_future) :: fut
        integer :: n
        n=size(fixing_dates)-1
        if (kind/=sofr_sr1.and.kind/=sofr_sr3) return
        if (.not.valid_day(start).or..not.valid_day(finish)) return
        if (finish<=start.or.finish-start>366.or.n<1.or.n>366.or.size(known)>n) return
        if (.not.all(valid_day(fixing_dates)).or.any(fixing_dates(2:)<=fixing_dates(:n))) return
        if (fixing_dates(1)>start.or.fixing_dates(2)<=start) return
        if (fixing_dates(n)>=finish.or.fixing_dates(n+1)<finish) return
        if (.not.all(ieee_is_finite(known)).or..not.ieee_is_finite(convexity)) return
        if (any(abs(known)>1.0_dp).or.abs(convexity)>1.0_dp) return
        fut=sofr_future(kind,start,finish,fixing_dates,known,convexity)
    end function make_sofr_future

    pure elemental integer function sofr_future_pillar(fut) result(day)
        type(sofr_future), intent(in) :: fut
        day=0
        if (.not.allocated(fut%fixing_dates)) return
        day=fut%finish
        if (fut%kind==sofr_sr1.and.size(fut%known)<size(fut%fixing_dates)-1) then
            day=fut%fixing_dates(size(fut%fixing_dates))
        end if
    end function sofr_future_pillar

    pure elemental function sofr_future_price(fut,asof,curve) result(out)
        type(sofr_future), intent(in) :: fut
        integer, intent(in) :: asof
        type(ois_discount_curve), intent(in), optional :: curve
        type(sofr_future_result) :: out
        type(ois_coupon_result) :: coupon
        integer :: i,m,n,a,b,weight,digits
        real(dp) :: total,rate,d1,d2,scale
        out=sofr_future_result(nan(),nan(),nan(),qf_invalid,.false.)
        if (.not.allocated(fut%fixing_dates).or..not.valid_day(asof)) return
        n=size(fut%fixing_dates)-1
        m=size(fut%known)
        if (m>0) then
            if (fut%fixing_dates(m)>asof) return
        end if
        if (m<n) then
            if (.not.present(curve).or.fut%fixing_dates(m+1)<asof) return
        end if
        if (fut%kind==sofr_sr3) then
            coupon=overnight_coupon(max(asof,fut%start),&
                [fut%start,fut%fixing_dates(2:n),fut%finish],fut%known,curve)
            out%status=coupon%status
            if (out%status/=qf_ok) return
            total=coupon%rate
        else
            total=0.0_dp
            do i=1,n
                a=fut%fixing_dates(i)
                b=fut%fixing_dates(i+1)
                weight=min(fut%finish,b)-max(fut%start,a)
                if (i<=m) then
                    rate=fut%known(i)
                else
                    d1=ois_df(curve,a)
                    d2=ois_df(curve,b)
                    if (.not.ieee_is_finite(d1).or..not.ieee_is_finite(d2)) then
                        out%status=qf_outside_bounds
                        return
                    end if
                    rate=(d1-d2)/d2*360.0_dp/real(b-a,dp)
                end if
                total=total+rate*weight
            end do
            total=total/real(fut%finish-fut%start,dp)
        end if
        out%status=qf_ok
        out%rate=total
        out%imm_price=100.0_dp*(1-total-fut%convexity)
        out%fully_fixed=(m==n)
        if (out%fully_fixed) then
            digits=merge(3,4,fut%kind==sofr_sr1)
            scale=10.0_dp**digits
            ! Round the realized percentage RATE, then subtract from 100.
            out%rounded_final=100.0_dp-anint(total*100.0_dp*scale)/scale
        end if
    end function sofr_future_price

    pure subroutine bootstrap_sofr_futures(asof,futures,prices,curve,report)
        integer, intent(in) :: asof
        type(sofr_future), intent(in) :: futures(:)
        real(dp), intent(in) :: prices(:)
        type(ois_discount_curve), intent(out) :: curve
        type(ois_bootstrap_report), intent(out) :: report
        integer :: n,i,j,k,s,key,order(size(futures)),pillars(size(futures))
        integer, allocatable :: dates(:)
        real(dp), allocatable :: dfs(:)
        type(ois_discount_curve) :: trial
        type(sofr_future_result) :: value
        real(dp) :: lo,hi,fl,fh,mid,f,err
        report=ois_bootstrap_report(nan(),qf_invalid,0)
        n=size(futures)
        if (.not.valid_day(asof).or.n<1.or.n>max_helpers.or.size(prices)/=n) return
        if (.not.all(ieee_is_finite(prices))) return
        if (any(prices<0.0_dp).or.any(prices>200.0_dp)) return
        do i=1,n
            report%failed_input=i
            if (.not.allocated(futures(i)%fixing_dates)) return
            if (size(futures(i)%known)==size(futures(i)%fixing_dates)-1) return
            order(i)=i
            pillars(i)=sofr_future_pillar(futures(i))
            if (pillars(i)<=asof) return
        end do
        do i=2,n
            key=order(i)
            j=i-1
            do while (j>=1)
                if (pillars(order(j))<=pillars(key)) exit
                order(j+1)=order(j)
                j=j-1
            end do
            order(j+1)=key
        end do
        dates=[asof]
        dfs=[1.0_dp]
        do k=1,n
            i=order(k)
            report%failed_input=i
            report%status=qf_invalid
            if (pillars(i)<=dates(k)) return
            dates=[dates,pillars(i)]
            dfs=[dfs,1.0_dp]
            report%status=qf_no_convergence
            ! Bracket around the preceding node with generous but finite forward rates.
            lo=max(-39.0_dp,log(dfs(k))-3.0_dp)
            hi=min(39.0_dp,log(dfs(k))+3.0_dp)
            dfs(k+1)=exp(lo)
            trial=make_ois_curve(dates,dfs)
            value=sofr_future_price(futures(i),asof,trial)
            if (value%status/=qf_ok) then
                report%status=value%status
                return
            end if
            fl=value%imm_price-prices(i)
            dfs(k+1)=exp(hi)
            trial=make_ois_curve(dates,dfs)
            value=sofr_future_price(futures(i),asof,trial)
            if (value%status/=qf_ok) then
                report%status=value%status
                return
            end if
            fh=value%imm_price-prices(i)
            if (sign(1.0_dp,fl)==sign(1.0_dp,fh)) return
            do s=1,90
                mid=lo+(hi-lo)/2
                dfs(k+1)=exp(mid)
                trial=make_ois_curve(dates,dfs)
                value=sofr_future_price(futures(i),asof,trial)
                if (value%status/=qf_ok) return
                f=value%imm_price-prices(i)
                if (abs(f)<0.02_dp*price_tol) exit
                if (sign(1.0_dp,f)==sign(1.0_dp,fl)) then
                    lo=mid
                    fl=f
                else
                    hi=mid
                end if
            end do
            if (abs(f)>price_tol) return
        end do
        err=0.0_dp
        do i=1,n
            report%failed_input=i
            value=sofr_future_price(futures(i),asof,trial)
            if (value%status/=qf_ok) return
            err=max(err,abs(value%imm_price-prices(i)))
        end do
        if (err>price_tol) return
        curve=trial
        report=ois_bootstrap_report(err,qf_ok,0)
    end subroutine bootstrap_sofr_futures
end module qf_sofr_futures
