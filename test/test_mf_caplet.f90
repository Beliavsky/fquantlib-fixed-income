program test_mf_caplet
    use qf_equity, only: dp,qf_call,qf_put,qf_ok,qf_invalid,qf_outside_bounds
    use qf_mf_caplet
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    type(mf_caplet_smile) :: m
    real(dp), allocatable :: w(:),fwd(:),sd(:)
    real(dp) :: f,a,d,shift,z,r,b,k,c,p,exact,tail,err(4),mass
    real(dp), parameter :: x(3)=[-.01_dp,.02_dp,.06_dp],weights(3)=[.2_dp,.55_dp,.25_dp]
    real(dp), parameter :: strikes(3)=[0._dp,.02_dp,.04_dp],annuity=.5_dp*.987_dp
    integer :: u,n,j,i,nc
    open(newunit=u,file='fixtures/mf_caplet.txt',status='old',action='read')
    read(u,*) n
    err=0
    do j=1,n
        read(u,*) f,a,d,shift,nc
        allocate(w(nc),fwd(nc),sd(nc))
        read(u,*) w
        read(u,*) fwd
        read(u,*) sd
        m=make_mf_caplet_mixture(f,a,d,shift,w,fwd,sd)
        if (mf_caplet_status(m)/=qf_ok) error stop 'smooth caplet law'
        do i=1,5
            read(u,*) z,r,b
            err(1)=max(err(1),abs(mf_caplet_rate(m,z)-r))
            err(2)=max(err(2),abs(mf_caplet_bond(m,z)-b))
            tail=.5_dp*erfc(z/sqrt(2._dp))
            if (abs(mf_caplet_digital(m,qf_call,mf_caplet_rate(m,z))-tail)>2.e-12_dp) &
                error stop 'state maps to market digital'
        end do
        do i=1,8
            read(u,*) k,c,p,exact,tail
            err(3)=max(err(3),abs(100*mf_caplet_price(m,qf_call,k)-c),abs(100*mf_caplet_price(m,qf_put,k)-p))
            err(4)=max(err(4),abs(100*mf_caplet_price(m,qf_call,k)-exact))
            if (abs(mf_caplet_digital(m,qf_call,k)-tail)>2.e-13_dp) error stop 'digital price comparison'
            if (abs(mf_caplet_price(m,qf_call,k)-mf_caplet_price(m,qf_put,k)-a*d*(f-k))>2.e-13_dp) &
                error stop 'discount curve and option parity'
        end do
        deallocate(w,fwd,sd)
    end do
    close(u)
    print '(i0,a,4es14.6)',n,' QuantLib MF fits: rate, bond, engine PV/100, analytic market PV/100 ',err
    if (any(err>[3.e-6_dp,2.e-6_dp,8.e-5_dp,2.e-12_dp])) error stop 'QuantLib MF parity'

    f=dot_product(x,weights)
    m=fit_mf_caplet_calls(f,.5_dp,.987_dp,x(1),x(3),strikes,annuity*[.026_dp,.01_dp,.005_dp])
    if (mf_caplet_status(m)/=qf_ok) error stop 'finite strike fit'
    if (maxval(abs(mf_caplet_rate(m,[-1._dp,0._dp,1._dp])-x))>1.e-14_dp) error stop 'atomic state law'
    do i=1,3
        k=strikes(i)
        exact=annuity*dot_product(weights,max(x-k,0._dp))
        if (abs(mf_caplet_price(m,qf_call,k)-exact)>2.e-15_dp) error stop 'supplied strikes reprice'
    end do
    k=.02_dp
    mass=1-mf_caplet_digital(m,qf_put,k)-mf_caplet_digital(m,qf_call,k)
    if (abs(mass-.55_dp)>2.e-14_dp) error stop 'strict digitals and point mass'
    if (abs(mf_caplet_price(m,qf_call,.03_dp)-annuity*.0075_dp)>2.e-15_dp) error stop 'off strike'
    if (abs(mf_caplet_price(m,qf_put,.07_dp)-annuity*(.07_dp-f))>2.e-15_dp) error stop 'finite support wing'
    if (ieee_is_finite(mf_caplet_bond(m,13._dp))) error stop 'state not in supported domain'
    m=fit_mf_caplet_calls(f,.5_dp,.987_dp,-.03_dp,.06_dp,strikes,annuity*[.03_dp,.024_dp,.003_dp])
    if (mf_caplet_status(m)/=qf_outside_bounds) error stop 'negative butterfly must be rejected'
    m=fit_mf_caplet_calls(f,.5_dp,.987_dp,-2._dp,.06_dp,strikes,annuity*[.026_dp,.01_dp,.005_dp])
    if (mf_caplet_status(m)/=qf_invalid) error stop 'nonpositive implied payment bond denominator'
end program test_mf_caplet
