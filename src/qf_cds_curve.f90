! Adapted from QuantLib 1.44 CDS midpoint and ISDA helpers and piecewise hazard curves.
module qf_cds_curve
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds,qf_no_convergence,qf_ill_conditioned
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_curve_reference_day
    use qf_risky_bond, only: bond_survival_curve,make_bond_survival_curve
    use qf_midpoint_cds, only: cds_cash_settlement,midpoint_cds_result,price_midpoint_cds,cds_buyer
    use qf_isda_cds, only: price_isda_cds
    implicit none
    private

    integer, parameter, public :: cds_quote_running=1,cds_quote_upfront=2
    real(dp), parameter :: quote_tol=2.e-14_dp, max_log_loss=39._dp
    type, public :: cds_curve_quote
        integer :: kind=cds_quote_running
        integer :: protection_start=0,pillar=0,day_basis=360
        integer, allocatable :: accrual(:),payment(:)
        real(dp) :: quote=0,running_coupon=0
        type(cds_cash_settlement) :: cash
        logical :: settles_accrual=.true.,pays_at_default=.true.,last_day_inclusive=.false.
    end type cds_curve_quote

    type, public :: cds_curve_result
        type(bond_survival_curve) :: curve
        integer :: status=qf_invalid,failed_quote=0
        real(dp) :: zero_hazard_quote,upper_hazard_quote
        integer, allocatable :: dates(:)
        real(dp), allocatable :: hazard(:),survival(:),model_quote(:),residual(:)
    end type cds_curve_result

    public :: bootstrap_cds_curve, implied_cds_quote
    public :: bootstrap_isda_cds_curve, implied_isda_cds_quote
contains
    pure subroutine implied_cds_quote(instrument,discount,curve,recovery,value,status)
        type(cds_curve_quote), intent(in) :: instrument
        type(ois_discount_curve), intent(in) :: discount
        type(bond_survival_curve), intent(in) :: curve
        real(dp), intent(in) :: recovery
        real(dp), intent(out) :: value
        integer, intent(out) :: status
        call model_quote(instrument,discount,curve,recovery,.false.,value,status)
    end subroutine implied_cds_quote

    pure subroutine implied_isda_cds_quote(instrument,discount,curve,recovery,value,status)
        type(cds_curve_quote), intent(in) :: instrument
        type(ois_discount_curve), intent(in) :: discount
        type(bond_survival_curve), intent(in) :: curve
        real(dp), intent(in) :: recovery
        real(dp), intent(out) :: value
        integer, intent(out) :: status
        call model_quote(instrument,discount,curve,recovery,.true.,value,status)
    end subroutine implied_isda_cds_quote

    pure subroutine model_quote(instrument,discount,curve,recovery,isda,value,status)
        type(cds_curve_quote), intent(in) :: instrument
        type(ois_discount_curve), intent(in) :: discount
        type(bond_survival_curve), intent(in) :: curve
        real(dp), intent(in) :: recovery
        real(dp), intent(out) :: value
        integer, intent(out) :: status
        logical, intent(in) :: isda
        type(cds_cash_settlement) :: cash
        type(midpoint_cds_result) :: price
        integer :: ref
        logical :: upfront

        ref=ois_curve_reference_day(discount)
        value=ieee_value(0._dp,ieee_quiet_nan)
        status=qf_invalid
        if (.not.allocated(instrument%accrual).or..not.allocated(instrument%payment)) return
        if (instrument%kind/=cds_quote_running.and.instrument%kind/=cds_quote_upfront) return
        upfront=instrument%kind==cds_quote_upfront
        cash=instrument%cash
        ! Upfront is solved for, not subtracted as an input cash flow.
        cash%upfront_fraction=0
        if (upfront.and.cash%upfront_day<ref) return
        if (.not.upfront) cash%upfront_day=0
        if (isda) then
            if (.not.instrument%settles_accrual.or..not.instrument%pays_at_default) return
            price=price_isda_cds(instrument%protection_start,instrument%accrual,instrument%payment, &
                                 1._dp,merge(instrument%running_coupon,.01_dp,upfront),recovery,discount,curve, &
                                 cds_buyer,instrument%day_basis,instrument%last_day_inclusive,cash=cash, &
                                 include_cutoff_cash=upfront)
        else
            price=price_midpoint_cds(ref,instrument%protection_start,instrument%accrual,instrument%payment, &
                                 1._dp,merge(instrument%running_coupon,.01_dp,upfront),recovery,discount,curve, &
                                 cds_buyer,instrument%settles_accrual,instrument%pays_at_default, &
                                 instrument%day_basis,instrument%last_day_inclusive,upfront,cash)
        end if
        status=price%status
        if (status/=qf_ok) return
        value=merge(price%fair_upfront,price%fair_spread,upfront)
        if (.not.ieee_is_finite(value)) status=qf_ill_conditioned
    end subroutine model_quote

    pure function bootstrap_cds_curve(quotes,discount,recovery) result(out)
        type(cds_curve_quote), intent(in) :: quotes(:)
        type(ois_discount_curve), intent(in) :: discount
        real(dp), intent(in) :: recovery
        type(cds_curve_result) :: out
        out=bootstrap_curve(quotes,discount,recovery,.false.)
    end function bootstrap_cds_curve

    pure function bootstrap_isda_cds_curve(quotes,discount,recovery) result(out)
        type(cds_curve_quote), intent(in) :: quotes(:)
        type(ois_discount_curve), intent(in) :: discount
        real(dp), intent(in) :: recovery
        type(cds_curve_result) :: out
        out=bootstrap_curve(quotes,discount,recovery,.true.)
    end function bootstrap_isda_cds_curve

    pure function bootstrap_curve(quotes,discount,recovery,isda) result(out)
        type(cds_curve_quote), intent(in) :: quotes(:)
        type(ois_discount_curve), intent(in) :: discount
        real(dp), intent(in) :: recovery
        type(cds_curve_result) :: out
        logical, intent(in) :: isda
        type(bond_survival_curve) :: trial
        integer :: ref,n,i,j,need,code,step,default_pillar
        real(dp) :: nan,log_loss,lo,hi,mid,v,v0,v1,target,err,low_err,high_err,root_tol
        logical :: solved

        nan=ieee_value(0._dp,ieee_quiet_nan)
        out%zero_hazard_quote=nan
        out%upper_hazard_quote=nan
        ref=ois_curve_reference_day(discount)
        n=size(quotes)
        if (ref==0.or.n<1.or..not.ieee_is_finite(recovery)) return
        if (recovery<0.or.recovery>=1) return
        allocate(out%dates(n+1),out%survival(n+1),out%hazard(n),out%model_quote(n),out%residual(n))
        out%dates=0
        out%dates(1)=ref
        out%survival=nan
        out%survival(1)=1
        out%hazard=nan
        out%model_quote=nan
        out%residual=nan
        log_loss=0
        ! A tight interior ISDA fit prevents an early quote's residual from
        ! pushing a later exact zero-hazard quote outside its attainable bracket.
        root_tol=merge(2.e-15_dp,quote_tol,isda)
        do i=1,n
            j=i+1
            out%failed_quote=i
            out%status=qf_invalid
            out%zero_hazard_quote=nan
            out%upper_hazard_quote=nan
            if (.not.allocated(quotes(i)%accrual).or..not.allocated(quotes(i)%payment)) return
            if (size(quotes(i)%payment)<1.or.size(quotes(i)%accrual)/=size(quotes(i)%payment)+1) return
            need=max(maxval(quotes(i)%payment),maxval(quotes(i)%accrual))
            default_pillar=need
            if (isda) then
                if (.not.all(valid_day(quotes(i)%payment)).or..not.all(valid_day(quotes(i)%accrual))) return
                ! Match QuantLib's adjusted last payment plus one calendar day.
                ! The integration horizon is distinct from that node's date.
                default_pillar=max(maxval(quotes(i)%payment)+1,maxval(quotes(i)%accrual))
                need=max(maxval(quotes(i)%payment)-1,maxval(quotes(i)%accrual))
            end if
            out%dates(j)=quotes(i)%pillar
            if (out%dates(j)==0) out%dates(j)=default_pillar
            if (.not.valid_day(out%dates(j)).or.out%dates(j)<=out%dates(i).or.out%dates(j)<need) return
            ! Each helper must depend on the new interval; a redundant pillar is not a fit.
            if (need<=out%dates(i)) return
            target=quotes(i)%quote
            if (.not.ieee_is_finite(target)) return
            if (abs(target)>10.or.(quotes(i)%kind==cds_quote_running.and.target<0)) return
            lo=0
            hi=max_log_loss-log_loss
            call quote_at_loss(quotes(i),discount,recovery,out%dates(:j),out%survival(:j),log_loss,lo,isda,v0,code)
            out%status=code
            if (code/=qf_ok) return
            out%zero_hazard_quote=v0
            call quote_at_loss(quotes(i),discount,recovery,out%dates(:j),out%survival(:j),log_loss,hi,isda,v1,code)
            out%status=code
            if (code/=qf_ok) return
            out%upper_hazard_quote=v1
            low_err=v0-target
            high_err=v1-target
            if (abs(v0-v1)<=quote_tol) then
                out%status=qf_ill_conditioned
                return
            end if
            mid=0
            v=v0
            solved=abs(low_err)<=quote_tol
            if (.not.solved.and.abs(high_err)<=quote_tol) then
                mid=hi
                v=v1
                solved=.true.
            end if
            if (.not.solved) then
                if ((low_err>0).eqv.(high_err>0)) then
                    out%status=qf_outside_bounds
                    return
                end if
                do step=1,100
                    mid=lo+(hi-lo)/2
                    call quote_at_loss(quotes(i),discount,recovery,out%dates(:j),out%survival(:j),log_loss,mid,isda,v,code)
                    out%status=code
                    if (code/=qf_ok) return
                    err=v-target
                    solved=abs(err)<=root_tol
                    if (mid==lo.or.mid==hi) then
                        solved=abs(err)<=quote_tol
                        exit
                    end if
                    if (solved) exit
                    if ((err>0).eqv.(low_err>0)) then
                        lo=mid
                        low_err=err
                    else
                        hi=mid
                    end if
                end do
            end if
            if (.not.solved) then
                out%status=qf_no_convergence
                return
            end if
            log_loss=log_loss+mid
            out%hazard(i)=mid*365/(out%dates(j)-out%dates(i))
            out%survival(j)=exp(-log_loss)
        end do

        trial=make_bond_survival_curve(out%dates,out%survival)
        do i=1,n
            out%failed_quote=i
            call model_quote(quotes(i),discount,trial,recovery,isda,v,out%status)
            if (out%status/=qf_ok) return
            out%model_quote(i)=v
            out%residual(i)=v-quotes(i)%quote
            if (abs(out%residual(i))>4*quote_tol) then
                out%status=qf_no_convergence
                return
            end if
        end do
        out%curve=trial
        out%failed_quote=0
        out%zero_hazard_quote=nan
        out%upper_hazard_quote=nan
    end function bootstrap_curve

    pure subroutine quote_at_loss(instrument,discount,recovery,dates,survival,base,loss,isda,v,code)
        type(cds_curve_quote), intent(in) :: instrument
        type(ois_discount_curve), intent(in) :: discount
        real(dp), intent(in) :: recovery,survival(:),base,loss
        integer, intent(in) :: dates(:)
        real(dp), intent(out) :: v
        logical, intent(in) :: isda
        integer, intent(out) :: code
        type(bond_survival_curve) :: trial
        trial=make_bond_survival_curve(dates,[survival(:size(survival)-1),exp(-(base+loss))])
        call model_quote(instrument,discount,trial,recovery,isda,v,code)
    end subroutine quote_at_loss
end module qf_cds_curve
