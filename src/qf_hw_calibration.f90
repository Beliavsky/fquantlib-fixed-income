! Premium-based calibration with QuantLib-style price-error objective.
! The bounded optimizer is native qf-fixedincome code, not a QuantLib optimizer port.
module qf_hw_calibration
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_no_convergence
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption, only: hw_swaption_result,hw_jamshidian_swaption
    implicit none
    private
    real(dp), parameter :: lo(2)=[log(1.e-5_dp),log(1.e-6_dp)],hi(2)=[log(3._dp),log(.3_dp)]
    type, public :: hw_swaption_quote
        real(dp) :: exercise,start,df_start,nominal,premium,scale
        integer :: side
        real(dp), allocatable :: pay_times(:),df_pay(:),coupon_cash(:)
    end type hw_swaption_quote
    type, public :: hw_fit_result
        type(hw_short_rate) :: model
        real(dp) :: scaled_rms,max_scaled_error
        integer :: local_rank,status
        logical :: at_bound
    end type hw_fit_result
    public :: hw_fit_swaptions,hw_swaption_quote_price
contains
    pure elemental function hw_swaption_quote_price(model,quote) result(price)
        type(hw_short_rate), intent(in) :: model
        type(hw_swaption_quote), intent(in) :: quote
        real(dp) :: price
        type(hw_swaption_result) :: p
        price=ieee_value(0._dp,ieee_quiet_nan)
        if (.not. allocated(quote%pay_times) .or. .not. allocated(quote%df_pay) .or. &
            .not. allocated(quote%coupon_cash)) return
        p=hw_jamshidian_swaption(model,quote%side,quote%exercise,quote%start,quote%pay_times, &
                               quote%df_start,quote%df_pay,quote%nominal,quote%coupon_cash)
        if (p%status==qf_ok) price=p%price
    end function hw_swaption_quote_price

    pure subroutine residual(x,quotes,r,ok)
        real(dp), intent(in) :: x(2)
        type(hw_swaption_quote), intent(in) :: quotes(:)
        real(dp), intent(out) :: r(:)
        logical, intent(out) :: ok
        real(dp) :: prices(size(quotes))
        prices=hw_swaption_quote_price(hw_short_rate(exp(x(1)),exp(x(2))),quotes)
        ok=all(ieee_is_finite(prices))
        if (ok) r=(prices-quotes%premium)/quotes%scale
    end subroutine residual

    pure subroutine jacobian(x,quotes,j,ok)
        real(dp), intent(in) :: x(2)
        type(hw_swaption_quote), intent(in) :: quotes(:)
        real(dp), intent(out) :: j(:,:)
        logical, intent(out) :: ok
        real(dp) :: p(2),q(2),r1(size(quotes)),r2(size(quotes))
        integer :: k
        do k=1,2
            p=x
            q=x
            p(k)=max(lo(k),x(k)-1.e-5_dp)
            q(k)=min(hi(k),x(k)+1.e-5_dp)
            call residual(p,quotes,r1,ok)
            if (.not. ok) return
            call residual(q,quotes,r2,ok)
            if (.not. ok) return
            j(:,k)=(r2-r1)/(q(k)-p(k))
        end do
    end subroutine jacobian

    pure function rank2(j) result(rank)
        real(dp), intent(in) :: j(:,:)
        real(dp) :: norms(2),big,projection(size(j,1))
        integer :: rank,k
        norms=norm2(j,dim=1)
        k=maxloc(norms,dim=1)
        big=norms(k)
        rank=0
        if (big<=1.e-10_dp) return
        rank=1
        projection=j(:,k)/big
        if (norm2(j(:,3-k)-projection*dot_product(projection,j(:,3-k)))>1.e-6_dp*big) rank=2
    end function rank2

    pure function hw_fit_swaptions(quotes) result(out)
        type(hw_swaption_quote), intent(in) :: quotes(:)
        type(hw_fit_result) :: out
        real(dp), parameter :: starts(2,6)=reshape([.025_dp,.008_dp,.15_dp,.008_dp,.70_dp,.012_dp, &
                                      .025_dp,.035_dp,.15_dp,.035_dp,.70_dp,.055_dp],[2,6])
        real(dp), allocatable :: r(:),trial(:),j(:,:)
        real(dp) :: x(2),y(2),g(2),h(2,2),loss,candidate,best,scale,lambda,a11,a22,a12,det,step(2),nan,proj
        integer :: n,s,k
        logical :: ok,converged

        nan=ieee_value(0._dp,ieee_quiet_nan)
        out=hw_fit_result(hw_short_rate(nan,nan),nan,nan,0,qf_invalid,.false.)
        n=size(quotes)
        if (n<1 .or. n>500) return
        if (.not. all(ieee_is_finite(quotes%premium)) .or. .not. all(ieee_is_finite(quotes%scale))) return
        if (any(quotes%premium<0) .or. any(quotes%premium>1.e12_dp)) return
        if (any(quotes%scale<1.e-10_dp) .or. any(quotes%scale>1.e12_dp)) return
        allocate(r(n),trial(n),j(n,2))
        best=huge(1._dp)

        do s=1,size(starts,2)
            x=log(starts(:,s))
            call residual(x,quotes,r,ok)
            if (.not. ok) cycle
            loss=dot_product(r,r)/n
            lambda=.01_dp
            converged=.false.
            do k=1,200
                if (loss<1.e-18_dp) then
                    converged=.true.
                    exit
                end if
                call jacobian(x,quotes,j,ok)
                if (.not. ok) exit
                h=matmul(transpose(j),j)/n
                g=matmul(r,j)/n
                scale=max(1._dp,maxval(abs(h)))
                h=h/scale
                g=g/scale
                proj=maxval(abs(x-max(lo,min(hi,x-g))))
                if (proj<1.e-11_dp) then
                    converged=.true.
                    exit
                end if
                a11=h(1,1)+lambda
                a22=h(2,2)+lambda
                a12=h(1,2)
                det=a11*a22-a12*a12
                if (det<=0._dp) exit
                step=[a12*g(2)-a22*g(1),a12*g(1)-a11*g(2)]/det
                step=step/max(1._dp,maxval(abs(step)))
                y=max(lo,min(hi,x+step))
                call residual(y,quotes,trial,ok)
                if (ok) then
                    candidate=dot_product(trial,trial)/n
                    if (candidate<loss) then
                        x=y
                        r=trial
                        loss=candidate
                        lambda=max(1.e-10_dp,lambda/4)
                        cycle
                    end if
                end if
                lambda=lambda*8
                if (lambda>1.e10_dp) then
                    converged=proj<1.e-8_dp
                    exit
                end if
            end do
            if (loss>best) then
                if (.not. converged .or. out%status==qf_ok .or. loss-best>1.e-12_dp*best) cycle
            else if (.not. converged .and. out%status==qf_ok) then
                if (best-loss<=1.e-12_dp*loss) cycle
            end if
            best=loss
            out%model=hw_short_rate(exp(x(1)),exp(x(2)))
            out%scaled_rms=sqrt(loss)
            out%max_scaled_error=maxval(abs(r))
            out%at_bound=any(x-lo<1.e-6_dp .or. hi-x<1.e-6_dp)
            out%status=merge(qf_ok,qf_no_convergence,converged)
            call jacobian(x,quotes,j,ok)
            out%local_rank=0
            if (ok) out%local_rank=rank2(j)
            if (loss<1.e-18_dp .and. out%local_rank==2) exit
        end do
    end function hw_fit_swaptions
end module qf_hw_calibration
