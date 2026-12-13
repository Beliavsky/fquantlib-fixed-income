program hw_bermudan_demo
    use qf_equity, only: dp,qf_put,qf_call,qf_ok
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_callable, only: hw_bermudan_swaption,hw_bermudan_result,bk_bermudan_swaption,bk_short_rate
    implicit none
    real(dp), parameter :: times(7)=[0.0_dp,1.0_dp,2.0_dp,3.0_dp,4.0_dp,5.0_dp,6.0_dp]
    real(dp), parameter :: coupon(6)=[0.0_dp,0.033_dp,0.033_dp,0.033_dp,0.033_dp,0.033_dp]
    logical, parameter :: first(6)=[.true.,.false.,.false.,.false.,.false.,.false.]
    logical, parameter :: many(6)=[.true.,.true.,.true.,.true.,.true.,.false.]
    real(dp) :: discount(7)
    type(hw_bermudan_result) :: european,bermudan
    integer :: side

    discount=exp(-.03_dp*times)
    print '(a)',"Synthetic swaption values per 100 notional"
    print '(a)',"model          side     exercise at 1Y    exercise at 1Y-5Y"
    do side=qf_put,qf_call,2
        european=hw_bermudan_swaption(hw_short_rate(.08_dp,.01_dp),side,times,discount,times(2:),coupon,first,240)
        bermudan=hw_bermudan_swaption(hw_short_rate(.08_dp,.01_dp),side,times,discount,times(2:),coupon,many,240)
        call show("Hull-White",side,european,bermudan)
        european=bk_bermudan_swaption(bk_short_rate(.08_dp,.30_dp),side,times,discount,times(2:),coupon,first,240)
        bermudan=bk_bermudan_swaption(bk_short_rate(.08_dp,.30_dp),side,times,discount,times(2:),coupon,many,240)
        call show("Black-Karasinski",side,european,bermudan)
    end do

contains
    subroutine show(label,side,e,b)
        character(*), intent(in) :: label
        integer, intent(in) :: side
        type(hw_bermudan_result), intent(in) :: e,b
        if (e%status/=qf_ok.or.b%status/=qf_ok) error stop "swaption demo failed"
        print '(a16,1x,a8,2f17.8)',label,merge("payer   ","receiver",side==qf_call),100.0_dp*e%price,100.0_dp*b%price
    end subroutine show
end program hw_bermudan_demo
