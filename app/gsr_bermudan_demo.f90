program gsr_bermudan_demo
    use qf_equity, only: dp,qf_ok
    use qf_gsr
    implicit none
    real(dp), parameter :: kappa(1)=[.03_dp],sigma(1)=[.014_dp],t(2)=[1._dp,2._dp],p(1)=[3._dp],r=.025_dp
    type(gsr_model) :: model
    type(gsr_bermudan_result) :: prices
    integer :: side
    model=make_gsr_model([real(dp)::],kappa,sigma)
    print '(a)','Side           Bermudan       Last date only       Early exercise (per 100)'
    do side=gsr_receiver,gsr_payer,2
        prices=gsr_bermudan_swaption(model,side,t,t,[1,1],p,exp(-r*t),exp(-r*p),100._dp,[6._dp],2401)
        if (prices%status/=qf_ok) error stop 'Bermudan demo'
        print '(a8,3f18.8)',trim(merge('Payer   ','Receiver',side==gsr_payer)), &
            prices%price,prices%last_exercise_only,prices%early_exercise_premium
    end do
end program gsr_bermudan_demo
