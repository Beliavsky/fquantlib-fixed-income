program market_capfloor_demo
    use qf_equity, only: dp,qf_call,qf_put,qf_ok
    use qf_dates, only: iso_day
    use qf_ois, only: ois_discount_curve,make_ois_curve
    use qf_market_capfloor
    implicit none
    type(optionlet_terms) :: terms(4)
    type(ois_discount_curve) :: curve
    type(market_optionlet_result), allocatable :: rows(:)
    integer :: a,j,side,model,status,failed
    real(dp) :: p,v,shift,vol,vol_bump
    a=iso_day("2027-01-15")
    curve=make_ois_curve([a,a+730],[1._dp,.94_dp])
    do j=1,4
        terms(j)=optionlet_terms(a+90*j,a+90*(j+1),1.e6_dp,.25_dp,1._dp,0._dp, &
                                 -.012_dp+.001_dp*j,90*j/365._dp,.false.)
    end do
    print '(a)',"Four quarterly optionlets, USD 1m, strike -1%, negative index forwards"
    do model=1,2
        shift=merge(.03_dp,0._dp,model==capfloor_black)
        vol=merge(.45_dp,.009_dp,model==capfloor_black)
        ! One percentage point of Black vol or one bp of normal vol.
        vol_bump=merge(.01_dp,.0001_dp,model==capfloor_black)
        print '(a)',trim(merge("Shifted Black","Bachelier    ",model==capfloor_black))
        do side=qf_put,qf_call,2
            call price_market_capfloor(terms,curve,side,spread(-.01_dp,1,4),spread(vol,1,4),model, &
                rows,p,v,status,failed,shift)
            if (status/=qf_ok) error stop "market cap/floor pricing failed"
            print '(a,a,f10.2,a,f8.2)',merge("Cap  ","Floor",side==qf_call), &
                "  PV: ",p,"  P&L per vol bump (linearized): ",v*vol_bump
        end do
    end do
end program market_capfloor_demo
