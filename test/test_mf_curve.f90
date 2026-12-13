program test_mf_curve
    use qf_equity, only: dp,qf_ok,qf_call,qf_put,qf_invalid
    use qf_mf_caplet
    implicit none
    type(mf_caplet_smile), allocatable :: smiles(:)
    type(mf_caplet_smile) :: toy(2)
    type(mf_caplet_curve) :: model
    real(dp), allocatable :: ts(:),weights(:),forwards(:),sd(:),state(:,:),quotes(:,:,:)
    real(dp) :: f,a,d,err(6),kap,shift,z,k,call,put
    integer :: u,nc,c,i,j,n,m
    open(newunit=u,file='fixtures/mf_curve.txt',status='old',action='read')
    read(u,*) nc
    err=0
    do c=1,nc
        read(u,*) n,kap,m,shift
        allocate(ts(n+1),smiles(n),weights(m),forwards(m),sd(m),state(12,n),quotes(4,4,n))
        read(u,*) ts
        read(u,*) weights
        do i=1,n
            read(u,*) f,a,d
            read(u,*) forwards
            read(u,*) sd
            smiles(i)=make_mf_caplet_mixture(f,a,d,shift,weights,forwards,sd)
            if (mf_caplet_status(smiles(i))/=qf_ok) error stop 'invalid market model'
            do j=1,3
                read(u,*) state(4*j-3:4*j,i)
            end do
            do j=1,4
                read(u,*) quotes(:,j,i)
            end do
        end do
        model=make_mf_caplet_curve(ts,smiles,kap,2401)
        if (mf_curve_status(model)/=qf_ok) error stop 'backward calibration'
        do i=1,n
            err(6)=max(err(6),abs(mf_curve_discount(model,i,.true.)-mf_curve_discount(model,i)))
            do j=1,3
                z=state(4*j-3,i)
                err(1)=max(err(1),abs(mf_curve_rate(model,i,z)-state(4*j-2,i)))
                err(2)=max(err(2),abs(mf_curve_bond(model,i,i+1,z)-state(4*j-1,i)))
                err(3)=max(err(3),abs(mf_curve_bond(model,i,n+1,z)-state(4*j,i)))
            end do
            do j=1,4
                k=quotes(1,j,i)
                call=100*mf_curve_price(model,i,qf_call,k)
                put=100*mf_curve_price(model,i,qf_put,k)
                err(4)=max(err(4),abs(call-quotes(2,j,i)),abs(put-quotes(3,j,i)))
                err(5)=max(err(5),abs(call-quotes(4,j,i)))
            end do
        end do
        deallocate(ts,smiles,weights,forwards,sd,state,quotes)
    end do
    close(u)
    print '(i0,a,6es14.6)',nc,' QuantLib models: rate, pay bond, terminal bond, PV/100, smile PV/100, curve drift ',err
    if (any(err>[2.e-5_dp,2.e-5_dp,2.e-5_dp,2.e-4_dp,2.e-5_dp,2.e-7_dp])) error stop 'QuantLib curve comparison'
    toy(1)=make_mf_caplet_mixture(.03_dp,.5_dp,.9768_dp,.01_dp,[1._dp],[.03_dp],[.15_dp])
    toy(2)=make_mf_caplet_mixture(.035_dp,.5_dp,.96_dp,.02_dp,[1._dp],[.035_dp],[.40_dp])
    model=make_mf_caplet_curve([1._dp,1.5_dp,2._dp],toy,.10_dp,2401)
    if (mf_curve_status(model)/=qf_ok) error stop 'two date case'
    if (abs(mf_curve_rate(model,1,.25_dp)-.031009794771742705_dp)>1.e-7_dp) error stop 'tilted reset rate'
    if (abs(mf_curve_bond(model,1,3,.25_dp)-.9670284169552185_dp)>2.e-7_dp) error stop 'closed-form terminal bond'
    if (abs(mf_curve_discount(model,1,.true.)-.991452_dp)>1.e-7_dp) error stop 'closed-form initial curve'
    if (abs(mf_curve_rate(model,2,0._dp)-mf_caplet_rate(toy(2),0._dp))>1.e-14_dp) error stop 'last period reduction'
    toy(1)=make_mf_caplet_mixture(.03_dp,.5_dp,.981_dp,.01_dp,[1._dp],[.03_dp],[.15_dp])
    model=make_mf_caplet_curve([1._dp,1.5_dp,2._dp],toy,.1_dp)
    if (mf_curve_status(model)/=qf_invalid) error stop 'inconsistent intermediate curve'
end program test_mf_curve
