program sofr_frn_zspread_demo
    use qf_equity, only: dp,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve,make_ois_observation_schedule
    use qf_sofr_frn
    implicit none
    integer :: dates(4),first,last,i,all_days(800)
    integer,allocatable :: calendar(:)
    type(ois_discount_curve) :: disc,proj
    type(sofr_frn_coupon) :: leg(2)
    type(sofr_frn_zspread_result) :: spread
    real(dp),parameter :: quotes(*)=[98._dp,100._dp,102._dp],face=1.e6_dp

    dates=iso_day([character(10)::"2027-01-04","2028-01-04","2029-01-04","2029-01-08"])
    first=dates(1)
    last=dates(4)
    all_days(:last-first+1)=[(i,i=first,last)]
    calendar=pack(all_days(:last-first+1),mod(all_days(:last-first+1)-1,7)<5)
    disc=make_ois_curve([first,last],[1._dp,exp(-.041_dp*real(last-first,dp)/365)])
    proj=make_ois_curve([first,last],[1._dp,exp(-.037_dp*real(last-first,dp)/365)])
    do i=1,2
        leg(i)%schedule=make_ois_observation_schedule(dates(i),dates(i+1),calendar,0,0,.false.)
        leg(i)%payment=dates(i+2)
        leg(i)%spread=.005_dp
        leg(i)%gearing=1
    end do
    print '(a)',"Synthetic two-year $1 million floater, same contractual SOFR + 50 bp in every row"
    print '(a)',"Clean quote    Implied z-spread (bp)      Spread DV01 (USD)"
    do i=1,size(quotes)
        spread=solve_sofr_frn_zspread(first,first,face,100._dp,leg,[integer::],[real(dp)::],disc,quotes(i),proj)
        if (spread%status/=qf_ok) error stop "spread not available"
        print '(f11.2,f24.5,f22.2)',quotes(i),spread%zspread*1.e4_dp,spread%spread_dv01
    end do
end program sofr_frn_zspread_demo
