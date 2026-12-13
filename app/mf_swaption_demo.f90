program mf_swaption_demo
    use qf_equity, only: dp,qf_ok,qf_call,qf_put
    use qf_mf_caplet
    implicit none
    real(dp), parameter :: times(3)=[1._dp,2._dp,3._dp],accrual(2)=1,shift=.04_dp
    type(mf_swaption_smile) :: smile(2)
    type(mf_caplet_curve) :: model
    real(dp) :: d(3),ann,f,atm(2)
    integer :: i
    d=exp(.01_dp*times)
    do i=1,2
        ann=dot_product(accrual(i:),d(i+1:))
        f=(d(i)-d(3))/ann
        atm(i)=f
        smile(i)=make_mf_swaption_mixture(f,ann,shift,[.7_dp,.3_dp], &
            (f+shift)*[.9_dp,1+.1_dp*.7_dp/.3_dp]-shift,[.31_dp,.47_dp]*sqrt(times(i)))
    end do
    model=make_mf_swaption_curve(times,d,accrual,smile,.15_dp,2401)
    if (mf_curve_status(model)/=qf_ok) error stop 'calibration failed'
    print '(a)', 'Expiry   ATM (%)   State-zero rate (%)  ATM payer PV/100  ATM receiver PV/100'
    do i=1,2
        print '(f6.1,4f18.8)',times(i),100*atm(i),100*mf_curve_rate(model,i,0._dp), &
            100*mf_curve_price(model,i,qf_call,atm(i)),100*mf_curve_price(model,i,qf_put,atm(i))
    end do
end program mf_swaption_demo
