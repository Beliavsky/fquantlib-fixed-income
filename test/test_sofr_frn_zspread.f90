program test_sofr_frn_zspread
    use qf_equity, only: dp,qf_ok,qf_invalid,qf_expired,qf_outside_bounds
    use qf_ois, only: make_ois_curve,make_ois_observation_schedule,ois_discount_curve
    use qf_sofr_frn
    implicit none
    type(sofr_frn_zspread_result) :: r,r2
    type(sofr_frn_result) :: base
    type(sofr_frn_coupon) :: leg(3)
    type(ois_discount_curve) :: disc,proj
    integer,allocatable :: business(:),known(:)
    real(dp),allocatable :: rates(:)
    integer :: n,ncal,u,i,j,m,asof,settle,look,ref1,ref2,last,d1(3),d2(3),pay(3)
    real(dp) :: df1,df2,contract,quote,expected(5),mx(5),pv,dv
    real(dp),parameter :: face=1.e6_dp
    open(newunit=u,file="fixtures/sofr_frn_zspread.txt",status="old",action="read")
    read(u,*) n,ncal,ref1,ref2,last,df1,df2
    allocate(business(ncal))
    read(u,*) business
    disc=make_ois_curve([ref2,last],[1._dp,df2])
    proj=make_ois_curve([ref1,last],[1._dp,df1])
    mx=0
    do i=1,n
        read(u,*) asof,settle,look,contract,m,quote,expected
        read(u,*) d1,d2,pay
        if (allocated(known)) deallocate(known,rates)
        allocate(known(m),rates(m))
        do j=1,m
            read(u,*) known(j),rates(j)
        end do
        leg%payment=pay
        leg%gearing=1
        leg%spread=contract
        do j=1,3
            leg(j)%schedule=make_ois_observation_schedule(d1(j),d2(j),business,look,1,look/=0)
        end do
        r=solve_sofr_frn_zspread(asof,settle,face,100._dp,leg,known,rates,disc,quote,proj)
        if (r%status/=qf_ok) error stop 'fixture failed'
        if (abs(r%clean-quote)>1.e-11_dp) error stop 'clean price not reproduced'
        mx=max(mx,abs([r%zspread,r%accrued,r%dirty,r%spread_duration,r%spread_dv01]-expected))
    end do
    close(u)
    if (any(mx>[5.e-12_dp,1.e-11_dp,1.e-11_dp,2.e-12_dp,2.e-8_dp])) then
        print *,mx
        error stop 'reference mismatch'
    end if
    print '(i0,a,5es13.4)',n,' QuantLib inversions; max spread, accrued, dirty, duration, DV01 errors ',mx
    base=price_sofr_frn(asof,settle,.false.,face,100._dp,leg,known,rates,disc,proj)
    if (base%status/=qf_ok) error stop 'base'
    r2=solve_sofr_frn_zspread(asof,settle,face,100._dp,leg,known,rates,disc,base%clean,proj)
    if (r2%status/=qf_ok.or.abs(r2%zspread)>2.e-13_dp) error stop 'zero spread'
    dv=sum(base%settlement_payment_pv*real(max(pay-settle,0),dp)/365)*1.e-4_dp
    if (abs(r2%spread_dv01-dv)>2.e-10_dp) error stop 'analytic DV01'
    r2=solve_sofr_frn_zspread(asof,settle,face,100._dp,leg,known,rates,disc,quote,proj,[0._dp,.001_dp])
    if (r2%status/=qf_outside_bounds) error stop 'limited bracket'
    r2=solve_sofr_frn_zspread(asof,pay(3),face,100._dp,leg,known(:0),rates(:0),disc,quote)
    if (r2%status/=qf_expired) error stop 'nothing to settle'
    r2=solve_sofr_frn_zspread(asof,settle,face,100._dp,leg,known,rates,disc,-100._dp,proj)
    if (r2%status/=qf_invalid) error stop 'nonpositive dirty target'
    leg(2)%spread=-1
    r2=solve_sofr_frn_zspread(asof,settle,face,100._dp,leg,known,rates,disc,quote,proj)
    if (r2%status/=qf_invalid) error stop 'negative entitled cash flow'

    ! After the last known-rate payment, earlier unavailable fixings need not be fetched.
    settle=pay(2)
    leg(3)%schedule=make_ois_observation_schedule(d1(3),d2(3),business,0,1,.false.)
    r=solve_sofr_frn_zspread(asof,settle,face,100._dp,leg,known,rates,disc,100._dp,proj)
    if (r%status/=qf_ok) error stop 'settlement cash flow selection'
    r2=solve_sofr_frn_zspread(asof,settle,face,100._dp,leg,known(:0),rates(:0),disc,100._dp,proj)
    if (r2%status/=qf_ok.or.r2%zspread/=r%zspread) error stop 'excluded historical fixings'
    ! The one remaining payment has an analytic spread from its zero-spread dirty price.
    base=price_sofr_frn(asof,settle,.false.,face,100._dp,leg,known,rates,disc,proj)
    pv=log(base%dirty/(100+r%accrued))*365/real(pay(3)-settle,dp)
    if (abs(r%zspread-pv)>2.e-14_dp) error stop 'single-flow inverse'
end program test_sofr_frn_zspread
