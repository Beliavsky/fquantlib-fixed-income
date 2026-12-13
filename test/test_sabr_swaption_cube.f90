program test_sabr_swaption_cube
    use qf_equity, only: dp,qf_ok,qf_outside_bounds
    use qf_market_swaption, only: swaption_black
    use qf_swaption_cube
    implicit none
    type(swaption_vol_cube) :: quotes
    type(swaption_sabr_cube) :: cube
    type(swaption_sabr_result) :: v
    real(dp) :: t(2),s(2),k(7),beta,atm(2,2),sh(2,2),forward(2,2),spread(2,2,7),x,y,z,f,q,err(3)
    integer :: u,n,c,i,j,nq,m,weight,bad_i,bad_j
    open(newunit=u,file='fixtures/sabr_swaption_cube.txt',status='old',action='read')
    read(u,*) n
    err=0
    m=0
    do c=1,n
        read(u,*) beta,weight
        read(u,*) t
        read(u,*) s
        read(u,*) k
        do i=1,2
            read(u,*) atm(i,:)
        end do
        do i=1,2
            read(u,*) sh(i,:)
        end do
        do i=1,2
            read(u,*) forward(i,:)
        end do
        do i=1,2
            do j=1,2
                read(u,*) spread(i,j,:)
            end do
        end do
        quotes=make_swaption_vol_cube(swaption_black,t,s,atm,t,s,k,spread,sh)
        cube=make_swaption_sabr_cube(quotes,forward,beta,weight==1,1.e-8_dp)
        if (swaption_sabr_cube_status(cube)/=qf_ok) error stop 'fit shifted SABR cube'
        do i=1,2
            do j=1,2
                err(3)=max(err(3),swaption_sabr_node_error(cube,i,j))
            end do
        end do
        read(u,*) nq
        m=m+nq
        do i=1,nq
            read(u,*) x,y,z,f,q
            v=swaption_sabr_vol(cube,x,y,z)
            if (v%status/=qf_ok) error stop 'SABR query'
            err(1:2)=max(err(1:2),abs([v%volatility-q,v%forward-f]))
        end do
        v=swaption_sabr_vol(cube,t(1),s(1),forward(1,1)+.03_dp)
        if (v%status/=qf_outside_bounds) error stop 'unexpected strike extrapolation'
    end do
    close(u)
    print '(i0,a,3es14.6)',m,' QuantLib SABR cube queries: volatility, forward, node fit errors ',err
    if (any(err>[1.e-7_dp,1.e-13_dp,1.e-8_dp])) error stop 'QuantLib SABR cube'
    spread(1,2,5)=spread(1,2,5)+.01_dp
    quotes=make_swaption_vol_cube(swaption_black,t,s,atm,t,s,k,spread,sh)
    cube=make_swaption_sabr_cube(quotes,forward,beta,error_limit=1.e-5_dp)
    call swaption_sabr_bad_node(cube,bad_i,bad_j)
    if (swaption_sabr_cube_status(cube)/=qf_outside_bounds.or.bad_i/=1.or.bad_j/=2) error stop 'bad quote diagnostic'
end program test_sabr_swaption_cube
