module qf_gaussian_grid
    use qf_equity, only: dp
    implicit none
    private
    real(dp), parameter :: inv_root2=.70710678118654752440084436210485_dp
    public :: gaussian_linear
contains
    ! Integrate a piecewise linear interpolant against a conditional normal.
    ! Constant tail extrapolation is used far beyond the tilted means.
    pure real(dp) function gaussian_linear(v,x0,dx,mu,sd) result(p)
        real(dp), intent(in) :: v(:),x0,dx,mu,sd
        real(dp), parameter :: inv_root2pi=.398942280401432677939946059934_dp
        real(dp) :: pos,a,b,fa,fb,pa,pb,mass,moment,slope
        integer :: i,first,last,n
        n=size(v)
        if (sd<=epsilon(sd)*dx) then
            pos=min(real(n-1,dp),max(0._dp,(mu-x0)/dx))
            i=min(n-1,1+int(pos))
            p=v(i)+(pos-(i-1))*(v(i+1)-v(i))
            return
        end if
        first=1+int(max(0._dp,min(real(n-2,dp),(mu-12*sd-x0)/dx)))
        last=1+int(max(0._dp,min(real(n-2,dp),(mu+12*sd-x0)/dx)))
        a=(x0+(first-1)*dx-mu)/sd
        p=v(1)*.5_dp*erfc((mu-x0)*inv_root2/sd) + &
          v(n)*.5_dp*erfc((x0+(n-1)*dx-mu)*inv_root2/sd)
        fa=0
        if (abs(a)<40) fa=exp(-.5_dp*a*a)*inv_root2pi
        pa=.5_dp*erfc(-a*inv_root2)
        do i=first,last
            b=(x0+i*dx-mu)/sd
            fb=0
            if (abs(b)<40) fb=exp(-.5_dp*b*b)*inv_root2pi
            pb=.5_dp*erfc(-b*inv_root2)
            mass=pb-pa
            if (a>0) mass=.5_dp*(erfc(a*inv_root2)-erfc(b*inv_root2))
            if (mass>0) then
                moment=min(mass,max(0._dp,(sd/dx)*(fa-fb-a*mass)))
                slope=v(i+1)-v(i)
                p=p+mass*v(i)+moment*slope
            end if
            a=b
            fa=fb
            pa=pb
        end do
    end function gaussian_linear
end module qf_gaussian_grid
