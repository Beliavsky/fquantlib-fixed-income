! Targeted QuantLib 1.44 InterpolatedSwaptionVolatilityCube adaptation.
module qf_swaption_cube
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_market_swaption, only: swaption_black,swaption_normal
    use qf_sabr, only: sabr_parameters
    use qf_sabr_smile, only: fit_sabr_smile,sabr_fit_result,sabr_lognormal_vol
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_is_finite
    implicit none
    private
    type, public :: swaption_vol_cube
        private
        integer :: status=qf_invalid,model=0
        real(dp), allocatable :: atm_expiry(:),atm_tenor(:),expiry(:),tenor(:),offset(:)
        real(dp), allocatable :: atm(:,:),shift(:,:),spread(:,:,:)
    end type swaption_vol_cube
    type, public :: swaption_cube_result
        real(dp) :: volatility,atm_volatility,volatility_spread,shift
        integer :: model,status
    end type swaption_cube_result
    type, public :: swaption_sabr_cube
        private
        type(swaption_vol_cube) :: quotes
        integer :: status=qf_invalid,bad_expiry=0,bad_tenor=0
        real(dp) :: beta=0
        real(dp), allocatable :: fits(:,:,:)
    end type swaption_sabr_cube
    type, public :: swaption_sabr_result
        type(sabr_parameters) :: parameters
        real(dp) :: volatility,forward,shift
        integer :: status
    end type swaption_sabr_result
    public :: make_swaption_sabr_cube,swaption_sabr_cube_status,swaption_sabr_vol,swaption_sabr_node_error
    public :: swaption_sabr_bad_node
    public :: make_swaption_vol_cube,swaption_cube_status,swaption_cube_vol
contains
    pure elemental integer function swaption_cube_status(cube) result(status)
        type(swaption_vol_cube), intent(in) :: cube
        status=cube%status
    end function swaption_cube_status

    pure logical function axis_ok(x,lo,hi) result(ok)
        real(dp), intent(in) :: x(:),lo,hi
        integer :: n
        n=size(x)
        ok=.false.
        if (n<2.or.n>128) return
        if (.not.all(ieee_is_finite(x))) return
        if (x(1)<lo.or.x(n)>hi) return
        ok=all(x(2:)-x(:n-1)>1.e-10_dp)
    end function axis_ok

    pure subroutine loc(x,v,i,w)
        real(dp), intent(in) :: x(:),v
        integer, intent(out) :: i
        real(dp), intent(out) :: w
        integer :: hi,mid
        i=1
        hi=size(x)
        do while (hi-i>1)
            mid=(hi+i)/2
            if (v<x(mid)) then
                hi=mid
            else
                i=mid
            end if
        end do
        w=(v-x(i))/(x(i+1)-x(i))
    end subroutine loc

    pure real(dp) function bilinear(a,i,j,u,v) result(f)
        real(dp), intent(in) :: a(:,:),u,v
        integer,intent(in) :: i,j
        f=(1-v)*((1-u)*a(i,j)+u*a(i+1,j))+v*((1-u)*a(i,j+1)+u*a(i+1,j+1))
    end function bilinear

    pure function make_swaption_vol_cube(model,atm_expiry,atm_tenor,atm,expiry,tenor,offset,spread,shift) result(cube)
        integer, intent(in) :: model
        real(dp), intent(in) :: atm_expiry(:),atm_tenor(:),atm(:,:),expiry(:),tenor(:),offset(:),spread(:,:,:)
        real(dp), intent(in), optional :: shift(:,:)
        type(swaption_vol_cube) :: cube
        integer :: n,m,nx,ny,nk,i,j,e,t,z
        real(dp) :: x,y,vol
        if (model/=swaption_black.and.model/=swaption_normal) return
        if (.not.axis_ok(atm_expiry,1.e-8_dp,100._dp).or..not.axis_ok(atm_tenor,1.e-8_dp,100._dp)) return
        n=size(atm_expiry);m=size(atm_tenor)
        if (.not.axis_ok(expiry,atm_expiry(1),atm_expiry(n)).or..not.axis_ok(tenor,atm_tenor(1),atm_tenor(m))) return
        if (.not.axis_ok(offset,-10._dp,10._dp)) return
        nx=size(expiry);ny=size(tenor);nk=size(offset)
        if (any(shape(atm)/=[n,m]).or.any(shape(spread)/=[nx,ny,nk])) return
        if (.not.all(ieee_is_finite(atm)).or..not.all(ieee_is_finite(spread))) return
        if (any(atm<0).or.any(atm>10).or.any(abs(spread)>10)) return
        if (present(shift)) then
            if (any(shape(shift)/=[n,m])) return
            if (.not.all(ieee_is_finite(shift))) return
            if (any(shift<0).or.any(shift>10)) return
            if (model==swaption_normal.and.any(shift/=0)) return
        end if
        ! Validate across the union of ATM and smile knots; between adjacent
        ! union knots local trilinear interpolation stays in their convex hull.
        do j=1,m+ny
            if (j<=m) then
                y=atm_tenor(j)
            else
                y=tenor(j-m)
            end if
            if (y<tenor(1).or.y>tenor(ny)) cycle
            call loc(atm_tenor,y,t,vol)
            call loc(tenor,y,e,x)
            block
                real(dp) :: y_atm,y_vol,x_atm,x_vol
                integer :: j_atm,j_vol
                j_atm=t
                j_vol=e
                y_atm=vol
                y_vol=x
                do i=1,n+nx
                    if (i<=n) then
                        x=atm_expiry(i)
                    else
                        x=expiry(i-n)
                    end if
                    if (x<expiry(1).or.x>expiry(nx)) cycle
                    call loc(atm_expiry,x,t,x_atm)
                    call loc(expiry,x,e,x_vol)
                    vol=bilinear(atm,t,j_atm,x_atm,y_atm)
                    do z=1,nk
                        if (vol+bilinear(spread(:,:,z),e,j_vol,x_vol,y_vol)<0) return
                    end do
                end do
            end block
        end do
        cube%atm_expiry=atm_expiry
        cube%atm_tenor=atm_tenor
        cube%expiry=expiry
        cube%tenor=tenor
        cube%offset=offset
        cube%atm=atm
        cube%spread=spread
        allocate(cube%shift(n,m))
        cube%shift=0
        if (present(shift)) cube%shift=shift
        cube%model=model
        cube%status=qf_ok
    end function make_swaption_vol_cube

    pure elemental function swaption_cube_vol(cube,expiry,tenor,forward,strike) result(out)
        type(swaption_vol_cube), intent(in) :: cube
        real(dp), intent(in) :: expiry,tenor,forward,strike
        type(swaption_cube_result) :: out
        real(dp) :: qnan,k,x,y,z,v0,v1,atm,shift
        integer :: i,j,l
        qnan=ieee_value(0._dp,ieee_quiet_nan)
        out=swaption_cube_result(qnan,qnan,qnan,qnan,cube%model,qf_invalid)
        if (cube%status/=qf_ok.or..not.all(ieee_is_finite([expiry,tenor,forward,strike]))) return
        if (max(abs(forward),abs(strike))>100) return
        out%status=qf_outside_bounds
        k=strike-forward
        if (expiry<cube%expiry(1).or.expiry>cube%expiry(size(cube%expiry))) return
        if (tenor<cube%tenor(1).or.tenor>cube%tenor(size(cube%tenor))) return
        if (k<cube%offset(1)-4*epsilon(k).or.k>cube%offset(size(cube%offset))+4*epsilon(k)) return
        k=max(cube%offset(1),min(cube%offset(size(cube%offset)),k))
        call loc(cube%atm_expiry,expiry,i,x)
        call loc(cube%atm_tenor,tenor,j,y)
        atm=bilinear(cube%atm,i,j,x,y)
        shift=bilinear(cube%shift,i,j,x,y)
        if (cube%model==swaption_black.and.(forward+shift<=0.or.strike+shift<0)) return
        call loc(cube%expiry,expiry,i,x)
        call loc(cube%tenor,tenor,j,y)
        call loc(cube%offset,k,l,z)
        v0=bilinear(cube%spread(:,:,l),i,j,x,y)
        v1=bilinear(cube%spread(:,:,l+1),i,j,x,y)
        out=swaption_cube_result(max(0._dp,atm+(1-z)*v0+z*v1),atm,(1-z)*v0+z*v1,shift,cube%model,qf_ok)
    end function swaption_cube_vol
    ! Sparse fixed-beta fit: preserve the shift from the ATM grid, fit
    ! alpha/nu/rho per smile, then interpolate parameters and forwards.
    pure function make_swaption_sabr_cube(quotes,forwards,beta,vega_weighted,error_limit) result(cube)
        type(swaption_vol_cube), intent(in) :: quotes
        real(dp), intent(in) :: forwards(:,:),beta
        logical, intent(in), optional :: vega_weighted
        real(dp), intent(in), optional :: error_limit
        type(swaption_sabr_cube) :: cube
        type(sabr_fit_result) :: fit
        type(swaption_cube_result) :: node
        real(dp), allocatable :: strikes(:),vols(:)
        real(dp) :: sh,tol,f
        integer :: n,m,nk,i,j,k
        logical :: weighted
        if (quotes%status/=qf_ok.or.quotes%model/=swaption_black) return
        if (.not.ieee_is_finite(beta).or..not.all(ieee_is_finite(forwards))) return
        if (beta<0.or.beta>1.or.any(abs(forwards)>100)) return
        n=size(quotes%expiry)
        m=size(quotes%tenor)
        nk=size(quotes%offset)
        if (size(forwards,1)/=n.or.size(forwards,2)/=m.or.nk<3) return
        tol=5.e-4_dp
        if (present(error_limit)) tol=error_limit
        if (.not.ieee_is_finite(tol)) return
        if (tol<=0.or.tol>1) return
        weighted=.false.
        if (present(vega_weighted)) weighted=vega_weighted
        allocate(cube%fits(n,m,5),strikes(nk),vols(nk))
        do j=1,m
            do i=1,n
                cube%bad_expiry=i
                cube%bad_tenor=j
                f=forwards(i,j)
                do k=1,nk
                    node=swaption_cube_vol(quotes,quotes%expiry(i),quotes%tenor(j),f,f+quotes%offset(k))
                    if (node%status/=qf_ok) return
                    vols(k)=node%volatility
                end do
                sh=node%shift
                strikes=(f+sh)+quotes%offset
                fit=fit_sabr_smile(f+sh,quotes%expiry(i),beta,strikes,vols,weighted)
                cube%status=fit%status
                if (fit%status/=qf_ok) return
                cube%status=qf_outside_bounds
                if (fit%max_error>tol) return
                cube%fits(i,j,:)=[fit%model%alpha,fit%model%nu,fit%model%rho,f,fit%max_error]
            end do
        end do
        cube%quotes=quotes
        cube%beta=beta
        cube%bad_expiry=0
        cube%bad_tenor=0
        cube%status=qf_ok
    end function make_swaption_sabr_cube

    pure elemental integer function swaption_sabr_cube_status(cube) result(status)
        type(swaption_sabr_cube), intent(in) :: cube
        status=cube%status
    end function swaption_sabr_cube_status

    pure subroutine swaption_sabr_bad_node(cube,bad_expiry,bad_tenor)
        type(swaption_sabr_cube), intent(in) :: cube
        integer, intent(out) :: bad_expiry,bad_tenor
        bad_expiry=cube%bad_expiry
        bad_tenor=cube%bad_tenor
    end subroutine swaption_sabr_bad_node

    pure elemental real(dp) function swaption_sabr_node_error(cube,i,j) result(v)
        type(swaption_sabr_cube), intent(in) :: cube
        integer, intent(in) :: i,j
        v=ieee_value(0._dp,ieee_quiet_nan)
        if (cube%status/=qf_ok) return
        if (i<1.or.i>size(cube%fits,1).or.j<1.or.j>size(cube%fits,2)) return
        v=cube%fits(i,j,5)
    end function swaption_sabr_node_error

    pure elemental function swaption_sabr_vol(cube,expiry,tenor,strike) result(out)
        type(swaption_sabr_cube), intent(in) :: cube
        real(dp), intent(in) :: expiry,tenor,strike
        type(swaption_sabr_result) :: out
        type(sabr_parameters) :: model
        real(dp) :: qnan,x,y,f,shift,v,k
        integer :: i,j,nk
        qnan=ieee_value(0._dp,ieee_quiet_nan)
        out=swaption_sabr_result(sabr_parameters(qnan,qnan,qnan,qnan),qnan,qnan,qnan,qf_invalid)
        if (cube%status/=qf_ok.or..not.all(ieee_is_finite([expiry,tenor,strike]))) return
        if (abs(strike)>100) return
        out%status=qf_outside_bounds
        associate(q=>cube%quotes)
            if (expiry<q%expiry(1).or.expiry>q%expiry(size(q%expiry))) return
            if (tenor<q%tenor(1).or.tenor>q%tenor(size(q%tenor))) return
            call loc(q%expiry,expiry,i,x)
            call loc(q%tenor,tenor,j,y)
            f=bilinear(cube%fits(:,:,4),i,j,x,y)
            nk=size(q%offset)
            k=strike-f
            if (k<q%offset(1)-4*epsilon(k).or.k>q%offset(nk)+4*epsilon(k)) return
            model=sabr_parameters(bilinear(cube%fits(:,:,1),i,j,x,y),cube%beta, &
                bilinear(cube%fits(:,:,2),i,j,x,y),bilinear(cube%fits(:,:,3),i,j,x,y))
            call loc(q%atm_expiry,expiry,i,x)
            call loc(q%atm_tenor,tenor,j,y)
            shift=bilinear(q%shift,i,j,x,y)
        end associate
        v=sabr_lognormal_vol(f+shift,strike+shift,expiry,model)
        if (.not.ieee_is_finite(v)) return
        out=swaption_sabr_result(model,v,f,shift,qf_ok)
    end function swaption_sabr_vol
end module qf_swaption_cube
