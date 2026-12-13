program fd_hw_swaption_demo
    use qf_equity, only: dp,qf_ok
    use qf_hw_bond, only: hw_short_rate
    use qf_hw_swaption, only: hw_payer
    use qf_fd_hw_swaption
    implicit none
    real(dp), parameter :: dates(5)=[1._dp,2._dp,3._dp,4._dp,5._dp],accrual(4)=1
    type(hw_short_rate), parameter :: model=hw_short_rate(.10_dp,.012_dp)
    type(hw_fd_swaption_result) :: eur,berm
    real(dp) :: d(5)
    d=exp(.005_dp*dates)
    eur=hw_fd_swaption(model,hw_payer,dates,d,accrual,[1],-.005_dp,801,800)
    berm=hw_fd_swaption(model,hw_payer,dates,d,accrual,[1,2,4],-.005_dp,801,800)
    if (eur%status/=qf_ok.or.berm%status/=qf_ok) error stop 'finite differences'
    print '(a,3f15.8)', 'European, Bermudan and early-exercise premium per 100: ', &
        100*eur%price,100*berm%price,100*(berm%price-eur%price)
end program fd_hw_swaption_demo
