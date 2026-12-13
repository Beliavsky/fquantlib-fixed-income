! QuantLib 1.44 OvernightIborBasisSwapRateHelper adaptation; see licenses/quantlib-rate-basis.txt.
module qf_rate_basis
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite,ieee_value,ieee_quiet_nan
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds,qf_no_convergence
    use qf_dates, only: valid_day
    use qf_ois, only: ois_discount_curve,ois_schedule,ois_swap_result,ois_swap,ois_schedule_dates, &
                      ois_curve_reference_day,ois_curve_nodes,make_ois_curve,ois_df
    implicit none
    private
    integer, parameter, public :: basis_on_overnight=1,basis_on_term=2
    integer, parameter :: max_count=2048
    real(dp), parameter :: root_tol=1.e-14_dp,quote_tol=1.e-12_dp,log_limit=39._dp
    type, public :: basis_swap_terms
        private
        type(ois_schedule) :: overnight
        integer :: pillar=0,term_end=0,reference_min=0
        integer, allocatable :: value_start(:),value_end(:),payment(:)
        real(dp), allocatable :: accrual(:),index_tau(:)
    end type basis_swap_terms
    type, public :: basis_swap_result
        real(dp) :: overnight_pv,term_pv,overnight_annuity,term_annuity
        real(dp) :: fair_on_overnight,fair_on_term,npv
        integer :: status
    end type basis_swap_result
    type, public :: basis_bootstrap_report
        real(dp) :: max_abs_repricing_error,bracket_low,bracket_high
        integer :: status,failed_input
        integer, allocatable :: pillars(:)
        real(dp), allocatable :: repricing_error(:)
    end type basis_bootstrap_report
    public :: make_basis_swap_terms,basis_swap_pillar,price_rate_basis_swap,bootstrap_term_basis_curve
contains
    pure elemental real(dp) function nan()
        nan=ieee_value(0._dp,ieee_quiet_nan)
    end function nan

    pure function make_basis_swap_terms(overnight,term_boundaries,payment,value_start,value_end,accrual,index_tau) result(swap)
        type(ois_schedule), intent(in) :: overnight
        integer, intent(in) :: term_boundaries(:),payment(:),value_start(:),value_end(:)
        real(dp), intent(in) :: accrual(:),index_tau(:)
        type(basis_swap_terms) :: swap
        integer :: n,start,finish,pay,periods
        n=size(payment)
        if (n<1.or.n>max_count.or.size(term_boundaries)/=n+1) return
        if (size(value_start)/=n.or.size(value_end)/=n.or.size(accrual)/=n.or.size(index_tau)/=n) return
        if (.not.all(valid_day(term_boundaries)).or..not.all(valid_day(payment))) return
        if (.not.all(valid_day(value_start)).or..not.all(valid_day(value_end))) return
        if (any(term_boundaries(2:)<=term_boundaries(:n)).or.any(payment(2:)<=payment(:n-1))) return
        if (any(payment<term_boundaries(2:)).or.any(value_end<=value_start)) return
        if (.not.all(ieee_is_finite(accrual)).or..not.all(ieee_is_finite(index_tau))) return
        if (any(accrual<1.e-8_dp).or.any(accrual>100).or.any(index_tau<1.e-8_dp).or.any(index_tau>100)) return
        call ois_schedule_dates(overnight,start,finish,pay,periods)
        if (periods<1.or.periods>max_count) return
        if (term_boundaries(1)/=start.or.term_boundaries(n+1)/=finish) return
        swap%overnight=overnight
        swap%term_end=maxval(value_end)
        swap%pillar=max(finish,pay,maxval(payment),swap%term_end)
        swap%reference_min=min(start,minval(value_start))
        swap%value_start=value_start
        swap%value_end=value_end
        swap%payment=payment
        swap%accrual=accrual
        swap%index_tau=index_tau
    end function make_basis_swap_terms

    pure elemental integer function basis_swap_pillar(swap) result(day)
        type(basis_swap_terms), intent(in) :: swap
        day=swap%pillar
    end function basis_swap_pillar

    pure elemental function price_rate_basis_swap(swap,overnight_forecast,term_forecast,discount,basis,basis_leg) result(out)
        type(basis_swap_terms), intent(in) :: swap
        type(ois_discount_curve), intent(in) :: overnight_forecast,term_forecast,discount
        real(dp), intent(in) :: basis
        integer, intent(in) :: basis_leg
        type(basis_swap_result) :: out
        type(ois_swap_result) :: overnight
        real(dp) :: a,b,d,pv,ann,difference,value
        integer :: ref,j
        out=basis_swap_result(nan(),nan(),nan(),nan(),nan(),nan(),nan(),qf_invalid)
        if (swap%pillar==0) return
        if (basis_leg/=basis_on_overnight.and.basis_leg/=basis_on_term) return
        if (.not.ieee_is_finite(basis)) return
        if (abs(basis)>1) return
        ref=ois_curve_reference_day(discount)
        if (ref==0.or.ref>swap%reference_min) return
        if (ois_curve_reference_day(overnight_forecast)/=ref.or.ois_curve_reference_day(term_forecast)/=ref) return
        overnight=ois_swap(swap%overnight,overnight_forecast,0._dp,discount)
        out%status=overnight%status
        if (out%status/=qf_ok) return
        out%status=qf_outside_bounds
        pv=0
        ann=0
        do j=1,size(swap%payment)
            a=ois_df(term_forecast,swap%value_start(j))
            b=ois_df(term_forecast,swap%value_end(j))
            d=ois_df(discount,swap%payment(j))
            if (.not.all(ieee_is_finite([a,b,d]))) return
            ann=ann+d*swap%accrual(j)
            pv=pv+d*swap%accrual(j)*((a-b)/b)/swap%index_tau(j)
        end do
        difference=pv-overnight%floating_pv
        value=difference
        if (basis_leg==basis_on_overnight) then
            value=value-basis*overnight%fixed_annuity
        else
            value=value+basis*ann
        end if
        out=basis_swap_result(overnight%floating_pv,pv,overnight%fixed_annuity,ann, &
                              difference/overnight%fixed_annuity,-difference/ann,value,qf_ok)
    end function price_rate_basis_swap

    pure elemental function model_quote(p,basis_leg) result(v)
        type(basis_swap_result), intent(in) :: p
        integer, intent(in) :: basis_leg
        real(dp) :: v
        v=merge(p%fair_on_overnight,p%fair_on_term,basis_leg==basis_on_overnight)
    end function model_quote

    pure subroutine bootstrap_term_basis_curve(swaps,quotes,basis_legs,overnight,discount,curve,report,initial_curve)
        type(basis_swap_terms), intent(in) :: swaps(:)
        real(dp), intent(in) :: quotes(:)
        integer, intent(in) :: basis_legs(:)
        type(ois_discount_curve), intent(in) :: overnight,discount
        type(ois_discount_curve), intent(out) :: curve
        type(basis_bootstrap_report), intent(out) :: report
        type(ois_discount_curve), optional, intent(in) :: initial_curve
        type(ois_discount_curve) :: trial
        integer, allocatable :: days(:),seed_days(:)
        real(dp), allocatable :: dfs(:),seed_dfs(:)
        type(basis_swap_result) :: p
        integer :: i,j,k,n,ref,offset,step
        real(dp) :: center,lo,hi,mid,l,h,value
        report%status=qf_invalid
        report%failed_input=0
        report%max_abs_repricing_error=nan()
        report%bracket_low=nan()
        report%bracket_high=nan()
        n=size(swaps)
        if (n<1.or.n>max_count.or.size(quotes)/=n.or.size(basis_legs)/=n) return
        ref=ois_curve_reference_day(discount)
        if (ref==0.or.ois_curve_reference_day(overnight)/=ref) return
        seed_days=[ref]
        seed_dfs=[1._dp]
        if (present(initial_curve)) then
            if (ois_curve_reference_day(initial_curve)/=ref) return
            call ois_curve_nodes(initial_curve,seed_days,seed_dfs)
        end if
        offset=size(seed_days)
        allocate(days(offset+n),dfs(offset+n))
        days(:offset)=seed_days
        dfs(:offset)=seed_dfs
        dfs(offset+1:)=1
        days(offset+1:)=swaps%pillar
        allocate(report%pillars(n),source=swaps%pillar)
        allocate(report%repricing_error(n),source=nan())
        do i=1,n
            j=offset+i
            report%failed_input=i
            report%status=qf_invalid
            report%bracket_low=nan()
            report%bracket_high=nan()
            if (.not.ieee_is_finite(quotes(i))) return
            if (abs(quotes(i))>1.or.days(j)<=days(j-1).or.swaps(i)%term_end<=days(j-1)) return
            if (basis_legs(i)/=basis_on_overnight.and.basis_legs(i)/=basis_on_term) return
            center=log(dfs(j-1))
            lo=max(-log_limit,center-.01_dp)
            hi=min(log_limit,center+.01_dp)
            ! Permit a prefix curve at the edge of the underlying curve type's log domain.
            if (lo>=hi) then
                lo=-log_limit
                hi=log_limit
            end if
            do k=1,15
                call trial_quote(swaps(i),basis_legs(i),days(:j),dfs(:j),lo,l,report%status)
                if (report%status/=qf_ok) return
                call trial_quote(swaps(i),basis_legs(i),days(:j),dfs(:j),hi,h,report%status)
                if (report%status/=qf_ok) return
                report%bracket_low=min(l,h)
                report%bracket_high=max(l,h)
                l=l-quotes(i)
                h=h-quotes(i)
                if ((l>0).neqv.(h>0)) exit
                if (min(abs(l),abs(h))<=root_tol.or.(lo==-log_limit.and.hi==log_limit)) exit
                lo=max(-log_limit,center-(.01_dp*2**k))
                hi=min(log_limit,center+(.01_dp*2**k))
            end do
            if (abs(l)<=root_tol) then
                dfs(j)=exp(lo)
                cycle
            end if
            if (abs(h)<=root_tol) cycle     ! dfs(j) already contains exp(hi)
            if ((l>0).eqv.(h>0)) then
                report%status=qf_outside_bounds
                return
            end if
            do step=1,100
                mid=lo+(hi-lo)/2
                call trial_quote(swaps(i),basis_legs(i),days(:j),dfs(:j),mid,value,report%status)
                if (report%status/=qf_ok) return
                value=value-quotes(i)
                if (abs(value)<=root_tol.or.mid==lo.or.mid==hi) exit
                if ((value>0).eqv.(l>0)) then
                    lo=mid
                    l=value
                else
                    hi=mid
                end if
            end do
            if (abs(value)>quote_tol) then
                report%status=qf_no_convergence
                return
            end if
        end do
        trial=make_ois_curve(days,dfs)
        do i=1,n
            report%failed_input=i
            p=price_rate_basis_swap(swaps(i),overnight,trial,discount,0._dp,basis_legs(i))
            report%status=p%status
            if (p%status/=qf_ok) return
            report%repricing_error(i)=model_quote(p,basis_legs(i))-quotes(i)
            if (abs(report%repricing_error(i))>quote_tol) then
                report%status=qf_no_convergence
                return
            end if
        end do
        curve=trial
        report%failed_input=0
        report%max_abs_repricing_error=maxval(abs(report%repricing_error))
        report%bracket_low=nan()
        report%bracket_high=nan()
    contains
        ! Intent(out) fields of the enclosing PURE routine must not be changed by a
        ! contained PURE procedure except through its own dummy arguments.
        pure subroutine trial_quote(s,basis_leg,days,dfs,logdf,value,status)
            type(basis_swap_terms), intent(in) :: s
            integer, intent(in) :: basis_leg,days(:)
            real(dp), intent(inout) :: dfs(:)
            real(dp), intent(in) :: logdf
            real(dp), intent(out) :: value
            integer, intent(out) :: status
            type(basis_swap_result) :: a
            dfs(size(dfs))=exp(logdf)
            a=price_rate_basis_swap(s,overnight,make_ois_curve(days,dfs),discount,0._dp,basis_leg)
            status=a%status
            value=model_quote(a,basis_leg)
        end subroutine trial_quote
    end subroutine bootstrap_term_basis_curve
end module qf_rate_basis
