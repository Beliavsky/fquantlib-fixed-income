! QuantLib 1.44 BlackStyleSwaptionEngine adaptation. See licenses/quantlib-market-swaption.txt.
module qf_market_swaption
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
    use qf_equity, only: dp, qf_call, qf_put, qf_ok, qf_invalid, qf_expired, qf_at_lower, &
        qf_outside_bounds, qf_ill_conditioned, &
        iv_result, black_price, bsm_implied_vol
    use qf_bachelier, only: normal_result, normal_iv_result, normal_price, normal_iv
    implicit none
    private
    integer, parameter, public :: swaption_black=1, swaption_normal=2
    real(dp), parameter :: phi0=1.0_dp/sqrt(2.0_dp*acos(-1.0_dp)), invsqrt2=1.0_dp/sqrt(2.0_dp)
    type, public :: swaption_terms
        private
        real(dp) :: forward=0.0_dp, annuity=0.0_dp, correction=0.0_dp
    end type swaption_terms

    type, public :: market_swaption_result
        real(dp) :: price, forward_delta, vega, forward, effective_strike, annuity, spread_correction
        integer :: status
    end type market_swaption_result

    public :: make_swaption_terms, market_swaption, market_swaption_iv
contains
    ! All inputs are per unit notional. The floating forwards exclude the contractual spread.
    ! Par-yield cash settlement: pass all three cash inputs (time in the fixed-leg day count).
    pure function make_swaption_terms(fixed_tau,fixed_discount,float_tau,float_discount,float_forward,spread, &
                                      cash_time,cash_start_discount,cash_frequency) result(terms)
        real(dp), intent(in) :: fixed_tau(:),fixed_discount(:),float_tau(:),float_discount(:),float_forward(:),spread
        real(dp), intent(in), optional :: cash_time(:),cash_start_discount
        integer, intent(in), optional :: cash_frequency
        type(swaption_terms) :: terms
        real(dp) :: fa,fl,forward,annuity,frequency,base,correction
        real(dp), allocatable :: power(:)
        integer :: n,m
        n=size(fixed_tau)
        m=size(float_tau)
        if (n<1 .or. m<1 .or. size(fixed_discount)/=n .or. size(float_discount)/=m .or. size(float_forward)/=m) return
        if (.not.all(ieee_is_finite(fixed_tau)) .or. .not.all(ieee_is_finite(fixed_discount))) return
        if (.not.all(ieee_is_finite(float_tau)) .or. .not.all(ieee_is_finite(float_discount))) return
        if (.not.all(ieee_is_finite(float_forward)) .or. .not.ieee_is_finite(spread)) return
        if (any(fixed_tau<=0.0_dp) .or. any(float_tau<=0.0_dp) .or. any(fixed_discount<=0.0_dp) .or. &
            any(float_discount<=0.0_dp)) return
        if (max(maxval(fixed_tau),maxval(float_tau),maxval(fixed_discount),maxval(float_discount), &
                maxval(abs(float_forward)),abs(spread))>100.0_dp) return
        fa=sum(fixed_tau*fixed_discount)
        fl=sum(float_tau*float_discount)
        if (fa<1.0e-20_dp) return
        forward=sum(float_tau*float_discount*float_forward)/fa
        correction=spread*fl/fa
        if (max(abs(forward),abs(correction))>100.0_dp) return
        annuity=fa
        if (present(cash_time).or.present(cash_start_discount).or.present(cash_frequency)) then
            if (.not.present(cash_time).or..not.present(cash_start_discount).or..not.present(cash_frequency)) return
            if (size(cash_time)/=n.or..not.all(ieee_is_finite(cash_time))) return
            if (cash_frequency<1.or.cash_frequency>365) return
            if (.not.ieee_is_finite(cash_start_discount)) return
            if (cash_start_discount<=0.0_dp.or.cash_start_discount>100.0_dp) return
            if (any(cash_time<0.0_dp).or.any(cash_time>100.0_dp).or.any(cash_time(2:)<=cash_time(:n-1))) return
            frequency=real(cash_frequency,dp)
            base=1.0_dp+forward/frequency
            if (base<=0.0_dp) return
            power=-frequency*cash_time*log(base)
            if (any(abs(power)>100.0_dp)) return
            annuity=cash_start_discount*sum(fixed_tau*exp(power))
        end if
        if (annuity<1.0e-20_dp.or.annuity>1.0e20_dp) return
        terms=swaption_terms(forward,annuity,correction)
    end function make_swaption_terms

    pure elemental function market_swaption(terms,side,strike,t,vol,model,shift) result(out)
        type(swaption_terms), intent(in) :: terms
        integer, intent(in) :: side,model
        real(dp), intent(in) :: strike,t,vol
        real(dp), intent(in), optional :: shift
        type(market_swaption_result) :: out
        type(normal_result) :: g
        real(dp) :: na,f,k,s,w,d,root_t,la,a,z
        na=ieee_value(0.0_dp,ieee_quiet_nan)
        out=market_swaption_result(na,na,na,na,na,na,na,qf_invalid)
        if (terms%annuity<=0.0_dp .or. (side/=qf_put .and. side/=qf_call)) return
        if (.not.all(ieee_is_finite([strike,t,vol]))) return
        if (abs(strike)>100.0_dp.or.t<0.0_dp.or.t>100.0_dp.or.vol<0.0_dp.or.vol>100.0_dp) return
        s=0.0_dp
        if (present(shift)) s=shift
        if (.not.ieee_is_finite(s)) return
        if (s<0.0_dp.or.s>100.0_dp) return
        f=terms%forward
        k=strike-terms%correction
        a=terms%annuity
        root_t=sqrt(t)
        w=vol*root_t
        if (model==swaption_normal) then
            if (s/=0.0_dp) return
            g=normal_price(side,f,k,t,a,vol)
            if (g%status/=qf_ok.and.g%status/=qf_expired) return
            out=market_swaption_result(g%price,g%delta,g%vega,f,k,a,terms%correction,g%status)
        else if (model==swaption_black) then
            if (f+s<=0.0_dp.or.k+s<0.0_dp.or.w>32.0_dp) return
            if (k+s==0.0_dp) then
                out%price=a*merge(f+s,0.0_dp,side==qf_call)
                out%forward_delta=merge(a,0.0_dp,side==qf_call)
                out%vega=0.0_dp
            else
                out%price=black_price(side,f+s,k+s,a,w)
                if (.not.ieee_is_finite(out%price)) return
                if (w>0.0_dp) then
                    z=((f+s)-(k+s))/max(f+s,k+s)
                    if (abs(z)<1.0e-4_dp) then
                        la=z*(1+abs(z)*(0.5_dp+abs(z)*(1.0_dp/3.0_dp+abs(z)*0.25_dp)))
                    else
                        la=log(f+s)-log(k+s)
                    end if
                    ! Beyond +/-40 standard deviations the density is negligible.
                    d=sign(40.0_dp,la)+w/2
                    if (abs(la)<40.0_dp*w) d=la/w+w/2
                    out%forward_delta=side*a*0.5_dp*erfc(-side*d*invsqrt2)
                    out%vega=a*(f+s)*root_t*phi0*exp(-0.5_dp*d*d)
                end if
            end if
            out%status=qf_ok
            if (t==0.0_dp) out%status=qf_expired
            out%forward=f
            out%effective_strike=k
            out%annuity=a
            out%spread_correction=terms%correction
        else
            return
        end if
        if (w==0.0_dp.and..not.(model==swaption_black.and.k+s==0.0_dp)) then
            out%vega=0.0_dp
            if (f/=k) then
                out%forward_delta=merge(side*a,0.0_dp,side*(f-k)>0.0_dp)
            else
                out%vega=a*root_t*phi0
                if (model==swaption_black) out%vega=out%vega*(f+s)
            end if
        end if
    end function market_swaption

    pure elemental function market_swaption_iv(terms,side,strike,t,premium,model,shift) result(iv)
        type(swaption_terms), intent(in) :: terms
        integer, intent(in) :: side,model
        real(dp), intent(in) :: strike,t,premium
        real(dp), intent(in), optional :: shift
        type(iv_result) :: iv
        type(normal_iv_result) :: ni
        type(market_swaption_result) :: zero,out
        real(dp) :: n,f,k,a,s
        n=ieee_value(0.0_dp,ieee_quiet_nan)
        iv=iv_result(n,n,n,qf_invalid)
        if (.not.ieee_is_finite(premium)) return
        if (abs(premium)>1.0e80_dp) return
        zero=market_swaption(terms,side,strike,t,0.0_dp,model,shift)
        if (zero%status/=qf_ok.and.zero%status/=qf_expired) return
        f=zero%forward
        k=zero%effective_strike
        a=zero%annuity
        iv%status=qf_outside_bounds
        if (premium<zero%price) return
        if (zero%status==qf_expired) then
            if (premium==zero%price) iv%status=qf_expired
            return
        end if
        if (model==swaption_black) then
            s=0.0_dp
            if (present(shift)) s=shift
            if (k+s==0.0_dp) then
                if (premium==zero%price) iv%status=qf_ill_conditioned
                return
            end if
        end if
        if (premium==zero%price) then
            iv=iv_result(0.0_dp,0.0_dp,n,qf_at_lower)
            return
        end if
        if (model==swaption_normal) then
            ni=normal_iv(side,f,k,t,a,premium)
            iv=iv_result(ni%vol,ni%reprice_error,n,ni%status)
        else
            iv=bsm_implied_vol(side,f+s,k+s,t,0.0_dp,0.0_dp,premium/a)
            if (ieee_is_finite(iv%price_error)) iv%price_error=iv%price_error*a
        end if
        if (iv%status==qf_ok.or.iv%status==qf_at_lower) then
            out=market_swaption(terms,side,strike,t,iv%vol,model,shift)
            if (out%status/=qf_ok) then
                iv=iv_result(n,n,n,out%status)
            else
                iv%price_error=out%price-premium
            end if
        end if
    end function market_swaption_iv
end module qf_market_swaption
