program test_mf_bermudan
    use qf_equity, only: dp,qf_call,qf_put,qf_ok
    use qf_mf_caplet
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    implicit none
    type(mf_swaption_smile) :: smile(3)
    type(mf_caplet_curve) :: model
    real(dp) :: t(4),d(4),a(3),kappa,shift,vol,ann,f,k,qc,qp,call,put,err,eur,increase
    integer :: u,nc,c,n,i,j,m,b,nb,e(3),num
    open(newunit=u,file='fixtures/mf_bermudan.txt',status='old',action='read')
    read(u,*) nc
    err=0
    num=0
    increase=0
    do c=1,nc
        read(u,*) n,kappa,shift,vol
        read(u,*) t(:n+1)
        read(u,*) d(:n+1)
        read(u,*) a(:n)
        do i=1,n
            ann=dot_product(a(i:n),d(i+1:n+1))
            f=(d(i)-d(n+1))/ann
            smile(i)=make_mf_swaption_mixture(f,ann,shift,[1._dp],[f],[vol*sqrt(t(i))])
        end do
        model=make_mf_swaption_curve(t(:n+1),d(:n+1),a(:n),smile(:n),kappa,2401)
        if (mf_curve_status(model)/=qf_ok) error stop 'calibration'
        read(u,*) nb
        do b=1,nb
            read(u,*) m
            backspace(u)
            read(u,*) m,e(:m)
            do j=1,4
                read(u,*) k,qc,qp
                call=100*mf_swaption_bermudan_price(model,e(:m),qf_call,k)
                put=100*mf_swaption_bermudan_price(model,e(:m),qf_put,k)
                err=max(err,abs(call-qc),abs(put-qp))
                num=num+2
                eur=maxval(100*[(mf_curve_price(model,e(i),qf_call,k),i=1,m)])
                if (call<eur-2.e-5_dp) error stop 'less than European'
                increase=max(increase,call-eur)
                eur=maxval(100*[(mf_curve_price(model,e(i),qf_put,k),i=1,m)])
                if (put<eur-2.e-5_dp) error stop 'receiver less than European'
                increase=max(increase,put-eur)
                if (m==3) then
                    if (call<100*mf_swaption_bermudan_price(model,e([1,3]),qf_call,k)-2.e-5_dp) &
                        error stop 'payer lost value with extra exercise'
                    if (put<100*mf_swaption_bermudan_price(model,e([1,3]),qf_put,k)-2.e-5_dp) &
                        error stop 'receiver lost value with extra exercise'
                end if
            end do
        end do
        if (mf_swaption_bermudan_price(model,[1],qf_call,0._dp)/=mf_curve_price(model,1,qf_call,0._dp)) &
            error stop 'single exercise did not reduce to European'
        if (.not.ieee_is_nan(mf_swaption_bermudan_price(model,[2,1],qf_call,0._dp))) error stop 'unsorted accepted'
        if (.not.ieee_is_nan(mf_swaption_bermudan_price(model,[1,n+1],qf_call,0._dp))) error stop 'terminal accepted'
    end do
    close(u)
    print '(i0,a,2es14.6)',num,' QL Bermudan prices: max error /100, max value above best European ',err,increase
    if (err>4.e-4_dp.or.increase<.01_dp) error stop 'Bermudan reference tolerance'
    t(:3)=[1._dp,2._dp,3._dp]
    d(:3)=exp(.01_dp*t(:3))
    a(:2)=1
    shift=.04_dp
    f=(d(1)-d(3))/(d(2)+d(3))
    smile(1)=make_mf_swaption_mixture(f,d(2)+d(3),shift,[1._dp],[f],[.31_dp])
    f=d(2)/d(3)-1
    smile(2)=make_mf_swaption_mixture(f,d(3),shift,[1._dp],[f],[.42_dp])
    model=make_mf_swaption_curve(t(:3),d(:3),a(:2),smile(:2),.15_dp,2401)
    if (mf_curve_status(model)/=qf_ok) error stop 'two-date calibration'
    call=100*mf_swaption_bermudan_price(model,[1,2],qf_call,0._dp)
    put=100*mf_swaption_bermudan_price(model,[1,2],qf_put,0._dp)
    print '(a,2es14.6)','Two-date independent payer / receiver PV: ',call,put
    if (abs(call-.31595155688589066_dp)>1.e-5_dp.or.abs(put-2.322910877554661_dp)>1.e-5_dp) &
        error stop 'independent continuation check'
end program test_mf_bermudan
