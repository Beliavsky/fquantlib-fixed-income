program swaption_cube_demo
    use qf_equity, only: dp,qf_ok
    use qf_market_swaption, only: swaption_normal
    use qf_swaption_cube
    implicit none
    real(dp), parameter :: e(2)=[1._dp,3._dp],s(2)=[2._dp,10._dp],offset(3)=[-.01_dp,0._dp,.01_dp]
    type(swaption_vol_cube) :: cube
    type(swaption_cube_result) :: vol
    real(dp) :: atm(2,2),spread(2,2,3),f
    integer :: i
    atm=reshape([.007_dp,.0075_dp,.009_dp,.0094_dp],[2,2])
    spread(:,:,1)=.0008_dp
    spread(:,:,2)=0
    spread(:,:,3)=.0003_dp
    cube=make_swaption_vol_cube(swaption_normal,e,s,atm,e,s,offset,spread)
    f=-.006_dp
    print '(a)','2Y expiry x 6Y swap, normal volatility quoted in bp'
    do i=1,3
        vol=swaption_cube_vol(cube,2._dp,6._dp,f,f+offset(i))
        if (vol%status/=qf_ok) error stop 'cube query'
        print '(a,f9.3,a,f9.3)', 'Strike (bp) ',10000*(f+offset(i)),' vol (bp) ',10000*vol%volatility
    end do
end program swaption_cube_demo
