program gsr_dual_curve_demo
    use qf_equity, only: dp,qf_ok
    use qf_gsr
    implicit none
    type(gsr_model) :: model
    type(gsr_term_coupon) :: floater(4)
    type(gsr_bermudan_result) :: b
    real(dp), parameter :: e(2)=[1._dp,2._dp],pay(4)=[1.5_dp,2._dp,2.5_dp,3._dp],funding=.025_dp
    real(dp) :: forecast,t
    integer :: i,j
    model=make_gsr_model([real(dp)::],[.03_dp],[.015_dp])
    print '(a)','Forecast rate (%)      Bermudan    Last date only     Early exercise (per 100)'
    do j=0,1
        forecast=funding+.01_dp*j
        do i=1,4
            t=pay(i)-.5_dp
            floater(i)=gsr_term_coupon(t,pay(i),pay(i),exp(-forecast*t),exp(-forecast*pay(i)), &
                                      exp(-funding*pay(i)),.5_dp,.5_dp,0._dp)
        end do
        b=gsr_dual_curve_swaption(model,gsr_payer,e,[1,3],[1,3],pay,exp(-funding*pay), &
                                  spread(1.5_dp,1,size(pay)),100._dp,floater,2401)
        if (b%status/=qf_ok) error stop 'dual-curve demo'
        print '(f11.3,3f17.8)',forecast*100,b%price,b%last_exercise_only,b%early_exercise_premium
    end do
end program gsr_dual_curve_demo
