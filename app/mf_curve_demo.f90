program mf_curve_demo
    use qf_equity, only: dp,qf_ok,qf_call
    use qf_mf_caplet
    implicit none
    type(mf_caplet_smile) :: s(2)
    type(mf_caplet_curve) :: curve
    real(dp), parameter :: z=.25_dp
    integer :: i
    s(1)=make_mf_caplet_mixture(.03_dp,.5_dp,.9768_dp,.01_dp,[1._dp],[.03_dp],[.15_dp])
    s(2)=make_mf_caplet_mixture(.035_dp,.5_dp,.96_dp,.02_dp,[1._dp],[.035_dp],[.40_dp])
    curve=make_mf_caplet_curve([1._dp,1.5_dp,2._dp],s,.10_dp,2401)
    if (mf_curve_status(curve)/=qf_ok) error stop 'multi-date demo'
    print '(a,f12.7)','First reset rate (%) under joint calibration:   ',100*mf_curve_rate(curve,1,z)
    print '(a,f12.7)','First reset rate (%) ignoring payment weighting:',100*mf_caplet_rate(s(1),z)
    print '(a)','Reset     Market discount    Recovered discount      3% caplet PV / 100'
    do i=1,2
        print '(i5,3f19.10)',i,mf_curve_discount(curve,i),mf_curve_discount(curve,i,.true.), &
            100*mf_curve_price(curve,i,qf_call,.03_dp)
    end do
end program mf_curve_demo
