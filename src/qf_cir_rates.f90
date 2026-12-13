! Adapted from QuantLib 1.44 CoxIngersollRoss and ExtendedCoxIngersollRoss.
! See licenses/quantlib-cir-rates.txt.
module qf_cir_rates
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_is_finite
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds
    use qf_cev, only: poisson_gamma
    implicit none
    private
    type, public :: cir_short_rate
        real(dp) :: initial,theta,mean_reversion,volatility
    end type cir_short_rate
    type, public :: cir_bond_option_result
        real(dp) :: price,df_expiry,df_maturity
        integer :: status
    end type cir_bond_option_result
    public :: cir_zero_bond,cir_bond_option
contains
    pure elemental logical function valid(m) result(ok)
        type(cir_short_rate), intent(in) :: m
        ok=.false.
        if (.not. all(ieee_is_finite([m%initial,m%theta,m%mean_reversion,m%volatility]))) return
        ok=min(m%initial,m%volatility)>=0 .and. m%theta>0 .and. m%mean_reversion>=1.e-12_dp .and. &
           max(m%initial,m%theta,m%mean_reversion,m%volatility)<=100
    end function valid

    pure elemental function one_minus_phi(x) result(v)
        real(dp), intent(in) :: x
        real(dp) :: v,a
        integer :: j
        if (x<.125_dp) then
            a=1._dp
            do j=12,3,-1
                a=1-x*a/j
            end do
            v=x*a/2
        else
            v=1-(1-exp(-x))/x
        end if
    end function one_minus_phi

    ! [-log(1-z)-z]/z^2, with stable small-z limit.
    pure elemental function log_remainder(z) result(v)
        real(dp), intent(in) :: z
        real(dp) :: v
        integer :: j
        if (z<.125_dp) then
            v=0
            do j=22,2,-1
                v=1._dp/j+z*v
            end do
        else
            v=(-log(1-z)-z)/(z*z)
        end if
    end function log_remainder

    pure elemental subroutine affine(m,t,la,b)
        type(cir_short_rate), intent(in) :: m
        real(dp), intent(in) :: t
        real(dp), intent(out) :: la,b
        real(dp) :: k,h,d,u,w,z,correction

        k=m%mean_reversion
        h=sqrt(k*k+2*m%volatility*m%volatility)
        d=2*m%volatility*m%volatility/(h+k)
        u=h*t
        w=u*(1-one_minus_phi(u))
        if (u>=.125_dp) w=1-exp(-u)
        z=d*w/(2*h)
        correction=w*w*d*log_remainder(z)/(2*h*h)
        la=2*k*m%theta/(h+k)*(-t*one_minus_phi(u)+correction)
        b=(w/h)/(1-z)
    end subroutine affine

    pure elemental function cir_zero_bond(model,tenor,short_rate) result(df)
        type(cir_short_rate), intent(in) :: model
        real(dp), intent(in) :: tenor
        real(dp), intent(in), optional :: short_rate
        real(dp) :: df,r,la,b

        df=ieee_value(0.0_dp,ieee_quiet_nan)
        if (.not. valid(model) .or. .not. ieee_is_finite(tenor)) return
        if (tenor<0 .or. tenor>200) return
        r=model%initial
        if (present(short_rate)) r=short_rate
        if (.not. ieee_is_finite(r)) return
        if (r<0 .or. r>100) return
        call affine(model,tenor,la,b)
        df=exp(la-b*r)
    end function cir_zero_bond

    pure elemental function cir_bond_option(model,side,strike,expiry,maturity,market_expiry,market_maturity) result(out)
        type(cir_short_rate), intent(in) :: model
        integer, intent(in) :: side
        real(dp), intent(in) :: strike,expiry,maturity
        real(dp), intent(in), optional :: market_expiry,market_maturity
        type(cir_bond_option_result) :: out
        real(dp) :: nan,l0,l1,la,b,b0,b1,d0,d1,z,para,psi,base,rho,mu0,mu1,x0,x1,h,var,k,p0,p1,q0,q1,value

        nan=ieee_value(0.0_dp,ieee_quiet_nan)
        out=cir_bond_option_result(nan,nan,nan,qf_invalid)
        if (.not. valid(model) .or. (side/=qf_call .and. side/=qf_put)) return
        if (.not. all(ieee_is_finite([strike,expiry,maturity]))) return
        if (expiry<0 .or. maturity<expiry .or. maturity>200 .or. strike<0 .or. strike>1.e30_dp) return
        if (present(market_expiry).neqv.present(market_maturity)) return
        call affine(model,expiry,l0,b0)
        call affine(model,maturity,l1,b1)
        l0=l0-b0*model%initial
        l1=l1-b1*model%initial
        d0=exp(l0)
        d1=exp(l1)
        if (present(market_expiry)) then
            d0=market_expiry
            d1=market_maturity
            if (.not. all(ieee_is_finite([d0,d1]))) return
            if (min(d0,d1)<1.e-40_dp .or. max(d0,d1)>1.e40_dp) return
            if (expiry==0.0_dp .and. d0/=1.0_dp) return
            if (expiry==maturity .and. d0/=d1) return
        end if
        k=strike*d0
        if (strike==0 .or. expiry==0 .or. expiry==maturity .or. model%volatility==0) then
            out=cir_bond_option_result(max(0.0_dp,side*(d1-k)),d0,d1,qf_ok)
            return
        end if
        out%status=qf_outside_bounds
        if (model%volatility<1.e-12_dp .or. expiry<1.e-12_dp) return
        call affine(model,maturity-expiry,la,b)
        if (b<1.e-12_dp) return
        z=la-log(strike)
        if (present(market_expiry)) z=z+log(d1)-log(d0)+l0-l1
        z=z/b
        if (z<=0) then
            out=cir_bond_option_result(merge(0.0_dp,max(0.0_dp,k-d1),side==qf_call),d0,d1,qf_ok)
            return
        end if
        var=model%volatility**2
        h=sqrt(model%mean_reversion**2+2*var)
        base=2/(var*expiry*(1-one_minus_phi(h*expiry)))
        if (h*expiry>=.125_dp) base=2*h/(var*(1-exp(-h*expiry)))
        rho=base*exp(-h*expiry)
        psi=(model%mean_reversion+h)/var
        para=2*model%mean_reversion*model%theta/var
        mu0=base*(rho/(rho+psi))*model%initial
        mu1=base*(rho/(rho+psi+b))*model%initial
        if (min(para,para+mu0)<1.e-10_dp .or. max(para+mu0,para+mu1)>2.e5_dp) return
        x0=z*(rho+psi)
        x1=z*(rho+psi+b)
        call poisson_gamma(para,mu0,x0,p0,q0)
        call poisson_gamma(para,mu1,x1,p1,q1)
        if (d1<=k) then
            value=max(0.0_dp,d1*p1-k*p0)
            if (side==qf_put) value=value+k-d1
        else
            value=max(0.0_dp,k*q0-d1*q1)
            if (side==qf_call) value=value+d1-k
        end if
        out=cir_bond_option_result(value,d0,d1,qf_ok)
    end function cir_bond_option
end module qf_cir_rates
