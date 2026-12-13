program fd_g2_swaption_demo
    use qf_equity, only: dp,qf_ok
    use qf_g2_rates, only: g2_short_rate
    use qf_hw_swaption, only: hw_payer
    use qf_fd_hw_swaption, only: hw_fd_swaption_result
    use qf_fd_g2_swaption
    implicit none
    real(dp), parameter :: dates(5)=[1._dp,2._dp,3._dp,4._dp,5._dp],accrual(4)=1
    type(g2_short_rate) :: model
    type(hw_fd_swaption_result) :: eur,berm
    real(dp) :: d(5)
    integer :: i
    d=exp(-.027_dp*dates)
    print '(a)','Correlation    European / 100    Bermudan / 100'
    do i=-1,1
        model=g2_short_rate(.08_dp,.013_dp,.31_dp,.018_dp,.6_dp*i)
        eur=g2_fd_swaption(model,hw_payer,dates,d,accrual,[1],.027_dp,161,240)
        berm=g2_fd_swaption(model,hw_payer,dates,d,accrual,[1,2,4],.027_dp,161,240)
        if (eur%status/=qf_ok.or.berm%status/=qf_ok) error stop 'two-factor FD'
        print '(f11.3,2f18.8)',model%rho,100*eur%price,100*berm%price
    end do
end program fd_g2_swaption_demo
