! QuantLib BlackKarasinski + TreeSwaptionEngine calibration workflow.
! Native bounded Nelder-Mead search with premium errors and local rank.
module qf_bk_calibration
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_no_convergence,qf_outside_bounds
    use qf_hw_callable, only: bk_short_rate,bk_bermudan_swaption,hw_bermudan_result
    use qf_fit_linalg, only: jacobian_rank
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    implicit none
    private
    real(dp), parameter :: lo(2)=log([.002_dp,.01_dp]),hi(2)=log([2._dp,.90_dp])
    type, public :: bk_swaption_quote
        real(dp), allocatable :: times(:),coupons(:)
        logical, allocatable :: exercise(:)
        integer :: side=0
        real(dp) :: premium=0,scale=1
    end type bk_swaption_quote
    type, public :: bk_fit_result
        type(bk_short_rate) :: model
        real(dp) :: scaled_rms,max_scaled_error
        integer :: rank,status,evaluations
        logical :: at_bound
    end type bk_fit_result
    public :: bk_swaption_quote_price,bk_fit_swaptions
contains
    pure function bk_swaption_quote_price(model,curve_times,discounts,quote,steps) result(p)
        type(bk_short_rate), intent(in) :: model
        real(dp), intent(in) :: curve_times(:),discounts(:)
        type(bk_swaption_quote), intent(in) :: quote
        integer,intent(in) :: steps
        real(dp) :: p
        type(hw_bermudan_result) :: opt
        p=ieee_value(0._dp,ieee_quiet_nan)
        if (.not.allocated(quote%times).or..not.allocated(quote%coupons).or..not.allocated(quote%exercise)) return
        opt=bk_bermudan_swaption(model,quote%side,curve_times,discounts,quote%times,quote%coupons,quote%exercise,steps)
        if (opt%status==qf_ok) p=opt%price
    end function bk_swaption_quote_price

    pure subroutine evaluate(x,t,d,quotes,steps,r,loss)
        real(dp), intent(in) :: x(2),t(:),d(:)
        type(bk_swaption_quote), intent(in) :: quotes(:)
        integer, intent(in) :: steps
        real(dp), intent(out) :: r(:),loss
        type(bk_short_rate) :: model
        real(dp) :: p
        integer :: i
        loss=huge(1._dp)
        model=bk_short_rate(exp(x(1)),exp(x(2)))
        do i=1,size(quotes)
            p=bk_swaption_quote_price(model,t,d,quotes(i),steps)
            if (.not.ieee_is_finite(p)) return
            r(i)=(p-quotes(i)%premium)/quotes(i)%scale
        end do
        loss=dot_product(r,r)/size(quotes)
    end subroutine evaluate

    pure function bk_fit_swaptions(times,discount,quotes,steps) result(out)
        real(dp), intent(in) :: times(:),discount(:)
        type(bk_swaption_quote), intent(in) :: quotes(:)
        integer, intent(in) :: steps
        type(bk_fit_result) :: out
        real(dp), parameter :: starts(2,4)=reshape([.055_dp,.18_dp,.24_dp,.27_dp,.55_dp,.46_dp,.08_dp,.44_dp],[2,4])
        real(dp) :: x(2,3),cost(3),mid(2),trial(2),x2(2),bestx(2),q(2),s(2),nan
        real(dp) :: r(size(quotes)),r0(size(quotes)),rp(size(quotes)),jac(size(quotes),2)
        real(dp) :: loss,l2,best,tmp,lv
        integer :: n,i,j,k,it,start,ev
        logical :: done,best_done
        nan=ieee_value(0._dp,ieee_quiet_nan)
        out=bk_fit_result(bk_short_rate(nan,nan),nan,nan,0,qf_invalid,0,.false.)
        n=size(quotes)
        if (n<2.or.n>128.or.size(times)<2.or.size(times)/=size(discount).or.steps<8.or.steps>800) return
        if (.not.all(ieee_is_finite([times,discount,quotes%premium,quotes%scale]))) return
        if (times(1)/=0.or.discount(1)/=1.or.any(times(2:)<=times(:size(times)-1))) return
        if (any(discount<=0).or.any(quotes%premium<0).or.any(quotes%premium>1000)) return
        if (any(quotes%scale<1.e-10_dp).or.any(quotes%scale>1.e10_dp)) return
        if (any(discount(2:)>=discount(:size(discount)-1))) then
            out%status=qf_outside_bounds
            return
        end if
        do i=1,n
            if (.not.allocated(quotes(i)%exercise).or..not.allocated(quotes(i)%coupons).or. &
                .not.allocated(quotes(i)%times)) return
        end do
        best=huge(1._dp)
        bestx=0
        ev=0
        best_done=.false.
        do start=1,size(starts,2)
            x(:,1)=log(starts(:,start))
            x(:,2)=x(:,1)+[.3_dp,0._dp]
            x(:,3)=x(:,1)+[0._dp,.25_dp]
            do j=1,3
                call evaluate(x(:,j),times,discount,quotes,steps,r,cost(j))
            end do
            ev=ev+3
            if (any(cost==huge(1._dp))) cycle
            done=.false.
            do it=1,180
                do i=1,2
                    j=i+minloc(cost(i:),dim=1)-1
                    q=x(:,i); x(:,i)=x(:,j); x(:,j)=q
                    tmp=cost(i); cost(i)=cost(j); cost(j)=tmp
                end do
                if (cost(1)<1.e-23_dp.or.maxval(abs(x(:,2:)-spread(x(:,1),2,2)))<2.e-7_dp) then
                    done=.true.
                    exit
                end if
                mid=(x(:,1)+x(:,2))/2
                trial=max(lo,min(hi,2*mid-x(:,3)))
                call evaluate(trial,times,discount,quotes,steps,r,loss)
                ev=ev+1
                if (loss<cost(1)) then
                    x2=max(lo,min(hi,mid+2*(trial-mid)))
                    call evaluate(x2,times,discount,quotes,steps,r,l2)
                    ev=ev+1
                    if (l2<loss) then
                        trial=x2
                        loss=l2
                    end if
                else if (loss>=cost(2)) then
                    x2=(mid+x(:,3))/2
                    if (loss<cost(3)) x2=(mid+trial)/2
                    call evaluate(x2,times,discount,quotes,steps,r,l2)
                    ev=ev+1
                    if (l2<min(loss,cost(3))) then
                        trial=x2
                        loss=l2
                    else
                        do j=2,3
                            x(:,j)=(x(:,j)+x(:,1))/2
                            call evaluate(x(:,j),times,discount,quotes,steps,r,cost(j))
                        end do
                        ev=ev+2
                        cycle
                    end if
                end if
                x(:,3)=trial
                cost(3)=loss
            end do
            k=minloc(cost,dim=1)
            if (cost(k)<best) then
                bestx=x(:,k)
                best=cost(k)
                best_done=done
            end if
            if (best<1.e-23_dp) exit
        end do
        out%evaluations=ev
        out%status=qf_no_convergence
        if (best==huge(1._dp)) return
        call evaluate(bestx,times,discount,quotes,steps,r0,lv)
        do i=1,2
            q=bestx
            s=bestx
            q(i)=max(lo(i),q(i)-1.e-4_dp)
            s(i)=min(hi(i),s(i)+1.e-4_dp)
            call evaluate(q,times,discount,quotes,steps,r,loss)
            call evaluate(s,times,discount,quotes,steps,rp,l2)
            if (max(loss,l2)==huge(1._dp)) return
            jac(:,i)=(rp-r)/(s(i)-q(i))
        end do
        out%model=bk_short_rate(exp(bestx(1)),exp(bestx(2)))
        out%scaled_rms=sqrt(best)
        out%max_scaled_error=maxval(abs(r0))
        out%rank=jacobian_rank(jac)
        out%at_bound=any(min(bestx-lo,hi-bestx)<1.e-5_dp)
        out%evaluations=ev+5
        if (best_done) out%status=qf_ok
    end function bk_fit_swaptions
end module qf_bk_calibration
