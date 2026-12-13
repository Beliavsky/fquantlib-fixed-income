! Targeted adaptation of QuantLib 1.44 LinearTsrPricer, explicit rate bounds.
module qf_cms_tsr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds,qf_no_convergence,black_price
    use qf_bachelier, only: normal_price,normal_result
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_curve_reference_day,ois_df
    use qf_market_capfloor, only: capfloor_black,capfloor_normal
    implicit none
    private
    public :: capfloor_black,capfloor_normal
    real(dp), parameter :: gx(4)=[.1834346424956498_dp,.5255324099163290_dp,.7966664774136267_dp,.9602898564975362_dp]
    real(dp), parameter :: gw(4)=[.3626837833783620_dp,.3137066458778873_dp,.2223810344533745_dp,.1012285362903763_dp]
    type, public :: cms_tsr_result
        real(dp) :: rate,pv,adjusted_index_rate,convexity,caplet_rate,floorlet_rate,linear_slope
        integer :: status
    end type cms_tsr_result
    public :: price_cms_tsr
contains
    ! Coupon strikes include gearing and spread. Bounds are raw index strikes, already shifted if applicable.
    ! For normal and Black data, provide one scalar volatility (flat) or a covering strike grid.
    pure function price_cms_tsr(fixing,payment,notional,accrual,gearing,spread,forward,swap_dates,swap_tau,swap_discount, &
                               mean_reversion,expiry_time,model,smile_strikes,vols,lower,upper, &
                               shift,coupon_discount,fixing_rate,cap,floor) result(out)
        integer, intent(in) :: fixing,payment,swap_dates(:),model
        real(dp), intent(in) :: notional,accrual,gearing,spread,forward,swap_tau(:),mean_reversion,expiry_time
        real(dp), intent(in) :: smile_strikes(:),vols(:),lower,upper
        type(ois_discount_curve), intent(in) :: swap_discount
        real(dp), optional, intent(in) :: shift,fixing_rate,cap,floor
        type(ois_discount_curve), optional, intent(in) :: coupon_discount
        type(cms_tsr_result) :: out
        real(dp) :: na,dcp,dpay,discount,annuity,gbar,g_end,denom,lambda,adj,cp,fp,raw,s,w,put_mass,call_mass
        real(dp) :: atm_width,scale,kc,kf
        integer :: n,i,asof
        logical :: ok
        na=ieee_value(0._dp,ieee_quiet_nan)
        out=cms_tsr_result(na,na,na,na,na,na,na,qf_invalid)
        asof=ois_curve_reference_day(swap_discount)
        if (asof==0.or..not.valid_day(fixing).or..not.valid_day(payment).or.payment<fixing) return
        if (.not.all(ieee_is_finite([notional,accrual,gearing,spread]))) return
        if (notional<0.or.notional>1.e20_dp.or.accrual<=0.or.accrual>100.or.gearing<=0.or.gearing>100) return
        if (abs(spread)>100) return
        if (present(cap)) then
            if (.not.ieee_is_finite(cap)) return
            if (abs(cap)>100) return
        end if
        if (present(floor)) then
            if (.not.ieee_is_finite(floor)) return
            if (abs(floor)>100) return
            if (present(cap)) then
                if (floor>cap) return
            end if
        end if
        if (present(coupon_discount)) then
            if (ois_curve_reference_day(coupon_discount)/=asof) return
        end if
        if (payment<=asof) then
            out=cms_tsr_result(0._dp,0._dp,0._dp,0._dp,0._dp,0._dp,0._dp,qf_ok)
            return
        end if
        out%status=qf_outside_bounds
        dpay=ois_df(swap_discount,payment)
        dcp=dpay
        if (present(coupon_discount)) dcp=ois_df(coupon_discount,payment)
        if (.not.all(ieee_is_finite([dcp,dpay]))) return
        out%status=qf_invalid
        scale=notional*accrual*dcp
        cp=0
        fp=0
        adj=0
        lambda=0
        if (fixing<=asof) then
            if (.not.present(fixing_rate)) return
            if (.not.ieee_is_finite(fixing_rate)) return
            if (abs(fixing_rate)>100) return
            raw=gearing*fixing_rate+spread
            if (present(cap)) cp=max(0._dp,raw-cap)
            if (present(floor)) fp=max(0._dp,floor-raw)
            out=cms_tsr_result(raw-cp+fp,scale*(raw-cp+fp),fixing_rate,0._dp,cp,fp,0._dp,qf_ok)
            return
        end if
        if (present(fixing_rate)) return
        n=size(swap_dates)
        if (n<1.or.size(swap_tau)/=n) return
        if (any(swap_dates<=fixing).or.any(swap_dates(2:)<=swap_dates(:n-1))) return
        if (.not.all(valid_day(swap_dates)).or..not.all(ieee_is_finite(swap_tau))) return
        if (any(swap_tau<=0).or.any(swap_tau>100)) return
        if (model/=capfloor_black.and.model/=capfloor_normal) return
        if (.not.all(ieee_is_finite([forward,expiry_time,mean_reversion,lower,upper]))) return
        if (expiry_time<1.e-24_dp.or.expiry_time>100.or.mean_reversion<0.or.mean_reversion>10) return
        if (abs(forward)>5.or.abs(lower)>5.or.abs(upper)>5.or.lower>=forward.or.forward>=upper) return
        s=0
        if (present(shift)) s=shift
        if (.not.ieee_is_finite(s)) return
        if (s<0.or.s>5.or.(model==capfloor_normal.and.s/=0)) return
        if (model==capfloor_black.and.lower+s<0) return
        if (size(vols)<1.or..not.all(ieee_is_finite(vols))) return
        if (any(vols<0).or.any(vols>5)) return
        if (model==capfloor_black.and.maxval(vols)*sqrt(expiry_time)>32) return
        if (size(vols)>1) then
            if (size(smile_strikes)/=size(vols)) return
            if (.not.all(ieee_is_finite(smile_strikes))) return
            if (any(abs(smile_strikes)>5)) return
            if (any(smile_strikes(2:)-smile_strikes(:size(vols)-1)<1.e-12_dp)) return
            if (smile_strikes(1)>lower.or.smile_strikes(size(vols))<upper) return
        end if
        kc=forward
        kf=forward
        if (present(cap)) then
            if (gearing<1.e-12_dp) return
            kc=(cap-spread)/gearing
            if (kc<lower.or.kc>=upper) return
        end if
        if (present(floor)) then
            if (gearing<1.e-12_dp) return
            kf=(floor-spread)/gearing
            if (kf<=lower.or.kf>upper) return
        end if

        annuity=0
        gbar=0
        do i=1,n
            discount=ois_df(swap_discount,swap_dates(i))
            if (.not.ieee_is_finite(discount)) then
                out%status=qf_outside_bounds
                return
            end if
            w=swap_tau(i)*discount
            annuity=annuity+w
            gbar=gbar+w*g(swap_dates(i))
        end do
        g_end=g(swap_dates(n))
        denom=discount*g_end+forward*gbar
        if (denom<=max(1.e-20_dp,1.e-12_dp*discount*g_end)) return
        lambda=(gbar-annuity*g(payment))/denom
        atm_width=vol_at(forward)*sqrt(expiry_time)
        if (model==capfloor_black) atm_width=atm_width*(forward+s)
        call area(lower,forward,put_mass,ok)
        if (ok) call area(forward,upper,call_mass,ok)
        if (ok) adj=2*lambda*(put_mass+call_mass)
        if (ok.and.present(cap)) call option_rate(qf_call,kc,cp,ok)
        if (ok.and.present(floor)) call option_rate(qf_put,kf,fp,ok)
        if (.not.ok) then
            out%status=qf_no_convergence
            return
        end if
        cp=gearing*cp
        fp=gearing*fp
        raw=gearing*(forward+adj)+spread
        out=cms_tsr_result(raw-cp+fp,scale*(raw-cp+fp),forward+adj,adj,cp,fp,lambda,qf_ok)
    contains
        pure real(dp) function g(day) result(value)
            integer, intent(in) :: day
            real(dp) :: y
            y=(day-fixing)/365._dp
            if (mean_reversion<1.e-4_dp) then
                value=y
            else
                value=(1-exp(-mean_reversion*y))/mean_reversion
            end if
        end function g

        pure real(dp) function vol_at(k) result(v)
            real(dp), intent(in) :: k
            integer :: lo,hi,mid
            v=vols(1)
            if (size(vols)==1) return
            lo=1
            hi=size(vols)
            do while (hi-lo>1)
                mid=(hi+lo)/2
                if (k>=smile_strikes(mid)) then
                    lo=mid
                else
                    hi=mid
                end if
            end do
            v=vols(lo)+(vols(hi)-vols(lo))*(k-smile_strikes(lo))/(smile_strikes(hi)-smile_strikes(lo))
        end function vol_at

        pure real(dp) function otm(k) result(v)
            real(dp), intent(in) :: k
            type(normal_result) :: nr
            real(dp) :: vol
            integer :: side
            side=merge(qf_put,qf_call,k<forward)
            vol=vol_at(k)
            if (model==capfloor_normal) then
                nr=normal_price(side,forward,k,expiry_time,1._dp,vol)
                v=nr%price
            else if (k+s==0) then
                v=0
            else
                v=black_price(side,forward+s,k+s,1._dp,vol*sqrt(expiry_time))
            end if
        end function otm

        pure real(dp) function gauss(a,b) result(v)
            real(dp), intent(in) :: a,b
            real(dp) :: c,h
            integer :: j
            h=(b-a)/2
            c=a+h
            v=0
            do j=1,4
                v=v+gw(j)*(otm(c-h*gx(j))+otm(c+h*gx(j)))
            end do
            v=v*h
        end function gauss

        pure recursive subroutine adapt(a,b,v0,tol,depth,v,success)
            real(dp), intent(in) :: a,b,v0,tol
            integer, intent(in) :: depth
            real(dp), intent(out) :: v
            logical, intent(out) :: success
            real(dp) :: c,vl,vr,left,right
            logical :: ok1,ok2
            c=a+(b-a)/2
            vl=gauss(a,c)
            vr=gauss(c,b)
            v=vl+vr
            success=.false.
            if (.not.all(ieee_is_finite([v,v0]))) return
            if (abs(v-v0)<=tol.or.c==a.or.c==b) then
                success=.true.
            else if (depth>0) then
                call adapt(a,c,vl,tol/2,depth-1,left,ok1)
                call adapt(c,b,vr,tol/2,depth-1,right,ok2)
                success=ok1.and.ok2
                v=left+right
            end if
        end subroutine adapt

        pure subroutine area(a,b,v,success)
            real(dp), intent(in) :: a,b
            real(dp), intent(out) :: v
            logical, intent(out) :: success
            real(dp) :: x,y,part
            real(dp) :: around(7)
            integer :: j
            around=forward+atm_width*[-12._dp,-4._dp,-1._dp,0._dp,1._dp,4._dp,12._dp]
            v=0
            x=a
            success=.true.
            do while (x<b)
                y=b
                do j=1,size(around)
                    if (around(j)>x) y=min(y,around(j))
                end do
                if (size(vols)>1) then
                    do j=1,size(smile_strikes)
                        if (smile_strikes(j)>x) then
                            y=min(y,smile_strikes(j))
                            exit
                        end if
                    end do
                end if
                call adapt(x,y,gauss(x,y),2.e-15_dp,18,part,success)
                if (.not.success) return
                v=v+part
                x=y
            end do
        end subroutine area

        pure subroutine option_rate(side,k,value,success)
            integer, intent(in) :: side
            real(dp), intent(in) :: k
            real(dp), intent(out) :: value
            logical, intent(out) :: success
            real(dp) :: integral
            if (side==qf_call) then
                call area(k,upper,integral,success)
            else
                call area(lower,k,integral,success)
            end if
            value=max(0._dp,side*(forward-k))+(1+lambda*(k-forward))*otm(k)+side*2*lambda*integral
        end subroutine option_rate
    end function price_cms_tsr
end module qf_cms_tsr
