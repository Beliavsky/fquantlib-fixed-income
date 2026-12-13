program test_swaption_cube
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_outside_bounds
    use qf_market_swaption, only: swaption_normal,swaption_black
    use qf_swaption_cube
    implicit none
    type(swaption_vol_cube) :: cube
    type(swaption_cube_result) :: v
    real(dp) :: ax(3),ay(3),sx(2),sy(2),k(5),atm(3,3),sh(3,3),spread(2,2,5)
    real(dp) :: expiry,tenor,forward,strike,vol,av,shift,err(3)
    integer :: u,n,b,i,j,m,nq,nn
    open(newunit=u,file='fixtures/swaption_cube.txt',status='old',action='read')
    read(u,*) n
    err=0
    nn=0
    do b=1,n
        read(u,*) m
        read(u,*) ax
        read(u,*) ay
        read(u,*) sx
        read(u,*) sy
        read(u,*) k
        do i=1,3
            read(u,*) atm(i,:)
        end do
        do i=1,3
            read(u,*) sh(i,:)
        end do
        do i=1,2
            do j=1,2
                read(u,*) spread(i,j,:)
            end do
        end do
        cube=make_swaption_vol_cube(m,ax,ay,atm,sx,sy,k,spread,sh)
        if (swaption_cube_status(cube)/=qf_ok) error stop 'construct cube'
        read(u,*) nq
        nn=nn+nq
        do i=1,nq
            read(u,*) expiry,tenor,forward,strike,vol,av,shift
            v=swaption_cube_vol(cube,expiry,tenor,forward,strike)
            if (v%status/=qf_ok.or.v%model/=m) error stop 'cube query'
            err=max(err,abs([v%volatility-vol,v%atm_volatility-av,v%shift-shift]))
        end do
        v=swaption_cube_vol(cube,expiry,tenor,forward,forward+.03_dp)
        if (v%status/=qf_outside_bounds) error stop 'unexpected strike extrapolation'
        v=swaption_cube_vol(cube,expiry+.1_dp,tenor,forward,forward)
        if (v%status/=qf_outside_bounds) error stop 'unexpected expiry extrapolation'
    end do
    close(u)
    print '(i0,a,3es14.6)',nn,' QuantLib cube queries: total vol, ATM vol, shift errors ',err
    if (maxval(err)>1.e-13_dp) error stop 'reference cube'
    ! All four smile grid corners are admissible, but the denser ATM grid
    ! has an interior low point at which the total volatility is negative.
    atm=.2_dp
    atm(2,2)=.01_dp
    spread=-.02_dp
    cube=make_swaption_vol_cube(swaption_normal,ax,ay,atm,sx,sy,k,spread)
    if (swaption_cube_status(cube)/=qf_invalid) error stop 'accepted negative interior quote'
    spread=0
    cube=make_swaption_vol_cube(swaption_black,ax,ay,atm,sx,sy,k,spread)
    v=swaption_cube_vol(cube,ax(1),ay(1),-.006_dp,.001_dp)
    if (v%status/=qf_outside_bounds) error stop 'negative unshifted forward'
end program test_swaption_cube
