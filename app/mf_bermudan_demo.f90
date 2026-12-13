program mf_bermudan_demo
    use qf_equity, only: dp,qf_ok,qf_call,qf_put
    use qf_mf_caplet
    implicit none
    real(dp), parameter :: times(3)=[1._dp,2._dp,3._dp],accrual(2)=1,shift=.04_dp
    type(mf_swaption_smile) :: smile(2)
    type(mf_caplet_curve) :: model
    real(dp) :: d(3),ann,f
    integer :: i
    d=exp(.01_dp*times)
    do i=1,2
        ann=dot_product(accrual(i:),d(i+1:))
        f=(d(i)-d(3))/ann
        smile(i)=make_mf_swaption_mixture(f,ann,shift,[.7_dp,.3_dp], &
            (f+shift)*[.9_dp,1+.1_dp*.7_dp/.3_dp]-shift,[.31_dp,.47_dp]*sqrt(times(i)))
    end do
    model=make_mf_swaption_curve(times,d,accrual,smile,.15_dp,2401)
    if (mf_curve_status(model)/=qf_ok) error stop 'calibration failed'
    print '(a)', 'At a fixed strike of zero (PV per 100):'
    print '(a,3f14.8)', 'Payer: first European, last European, Bermudan', &
        100*mf_curve_price(model,1,qf_call,0._dp),100*mf_curve_price(model,2,qf_call,0._dp), &
        100*mf_swaption_bermudan_price(model,[1,2],qf_call,0._dp)
    print '(a,3f14.8)', 'Receiver: first European, last European, Bermudan', &
        100*mf_curve_price(model,1,qf_put,0._dp),100*mf_curve_price(model,2,qf_put,0._dp), &
        100*mf_swaption_bermudan_price(model,[1,2],qf_put,0._dp)
end program mf_bermudan_demo
