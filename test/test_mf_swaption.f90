program test_mf_swaption
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds
    use qf_mf_caplet
    implicit none
    type(mf_swaption_smile) :: smile(3)
    type(mf_caplet_curve) :: model
    real(dp) :: t(4),d(4),a(3),s(3,3,3),p(4,4,3),kappa,shift,vol,ann,f,z,k,call,put,err(6)
    integer :: u,nc,c,n,i,j
    open(newunit=u,file='fixtures/mf_swaption.txt',status='old',action='read')
    read(u,*) nc
    err=0
    do c=1,nc
        read(u,*) n,kappa,shift,vol
        read(u,*) t(:n+1)
        read(u,*) d(:n+1)
        read(u,*) a(:n)
        do i=1,n
            ann=dot_product(a(i:n),d(i+1:n+1))
            f=(d(i)-d(n+1))/ann
            smile(i)=make_mf_swaption_mixture(f,ann,shift,[1._dp],[f],[vol*sqrt(t(i))])
            if (mf_swaption_smile_status(smile(i))/=qf_ok) error stop 'market smile'
            do j=1,3
                read(u,*) s(:,j,i)
            end do
            do j=1,4
                read(u,*) p(:,j,i)
            end do
        end do
        model=make_mf_swaption_curve(t(:n+1),d(:n+1),a(:n),smile(:n),kappa,2401)
        if (mf_curve_status(model)/=qf_ok) error stop 'annuity calibration'
        do i=1,n
            err(1)=max(err(1),abs(mf_curve_discount(model,i,.true.)-d(i)))
            do j=1,3
                z=s(1,j,i)
                err(2)=max(err(2),abs(mf_curve_rate(model,i,z)-s(2,j,i)))
                err(3)=max(err(3),abs(mf_curve_bond(model,i,n+1,z)-s(3,j,i)))
            end do
            do j=1,4
                k=p(1,j,i)
                call=100*mf_curve_price(model,i,qf_call,k)
                put=100*mf_curve_price(model,i,qf_put,k)
                err(4)=max(err(4),abs(call-p(2,j,i)),abs(put-p(3,j,i)))
                err(5)=max(err(5),abs(call-p(4,j,i)))
                err(6)=max(err(6),abs(100*mf_swaption_market_price(smile(i),qf_call,k)-p(4,j,i)))
            end do
        end do
    end do
    close(u)
    print '(i0,a,6es14.6)',nc,' models: discount, rate, bond, QuantLib PV, input PV, Black PV: ',err
    if (any(err>[1.e-6_dp,1.e-5_dp,1.e-5_dp,1.e-4_dp,1.e-5_dp,1.e-12_dp])) error stop 'reference tolerance'
    t(:3)=[1._dp,2._dp,3._dp]
    d(:3)=exp(.01_dp*t(:3))
    a(:2)=1
    f=(d(1)-d(3))/(d(2)+d(3))
    shift=.04_dp
    smile(1)=make_mf_swaption_mixture(f,d(2)+d(3),shift,[.7_dp,.3_dp], &
        (f+shift)*[.9_dp,1+.1_dp*.7_dp/.3_dp]-shift,[.31_dp,.47_dp])
    f=d(2)/d(3)-1
    smile(2)=make_mf_swaption_mixture(f,d(3),shift,[1._dp],[f],[.42_dp])
    model=make_mf_swaption_curve(t(:3),d(:3),a(:2),smile(:2),.15_dp,2401)
    if (mf_curve_status(model)/=qf_ok) error stop 'two-expiry mixture calibration'
    print '(a,es16.8)','Two-expiry annuity-weighted rate at z=0: ',mf_curve_rate(model,1,0._dp)
    if (abs(mf_curve_rate(model,1,0._dp)+.012815715972496103_dp)>5.e-8_dp) error stop 'weighted digital'
    if (abs(mf_curve_bond(model,1,3,0._dp)-1.0261564472513323_dp)>2.e-7_dp) error stop 'terminal bond'
    if (abs(mf_curve_bond(model,1,2,0._dp)-1.0148100744371082_dp)>2.e-7_dp) error stop 'intermediate bond'
    model=make_mf_swaption_curve(t(:3),d(:3),2*a(:2),smile(:2),.15_dp)
    if (mf_curve_status(model)/=qf_invalid) error stop 'ignore inconsistent annuity'
    smile(2)=make_mf_swaption_mixture(f,d(3),2._dp,[1._dp],[f],[.42_dp])
    model=make_mf_swaption_curve(t(:3),d(:3),a(:2),smile(:2),.15_dp)
    if (mf_curve_status(model)/=qf_outside_bounds) error stop 'accept non-positive numeraire'
end program test_mf_swaption
