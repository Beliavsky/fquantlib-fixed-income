program mf_caplet_demo
    use qf_equity, only: dp,qf_call,qf_ok
    use qf_mf_caplet
    implicit none
    type(mf_caplet_smile) :: model
    real(dp), parameter :: a=.5_dp,d=.987_dp,f=.024_dp
    real(dp) :: z
    integer :: j
    model=fit_mf_caplet_calls(f,a,d,-.01_dp,.06_dp,[0._dp,.02_dp,.04_dp],a*d*[.026_dp,.01_dp,.005_dp])
    if (mf_caplet_status(model)/=qf_ok) error stop 'caplet demo'
    print '(a)','Gaussian state     Rate (%)     Payment discount bond'
    do j=-2,2
        z=real(j,dp)
        print '(f12.2,2f19.8)',z,100*mf_caplet_rate(model,z),mf_caplet_bond(model,z)
    end do
    print '(a,f10.6)','3% strike caplet PV per $100: ',100*mf_caplet_price(model,qf_call,.03_dp)
    print '(a,f10.6)','Probability of a rate strictly above 2%: ',mf_caplet_digital(model,qf_call,.02_dp)
end program mf_caplet_demo
