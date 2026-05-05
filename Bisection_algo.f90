program bisection
    implicit none

    ! Functions must be declared in the calling program
    real(8) :: f 
    real(8) :: a, b, tol, fp, fa, fb, mid,p
    integer :: max_itr, iter

    a = 1.0; b = 2.0
    tol = 0.0001
    max_itr = 100
    iter = 0

    print*, "  Step      a           b          Mid[p]        f(p)"  
    print*, "  ========================================================"

    do while ((((b-a)/2.0) >= tol).and.(iter < max_itr))
        iter = iter + 1 
        
        mid = a + (b-a) / 2.0
        fa = f(a)
        fb = f(b)
        fp = f(mid)

        print*, iter,a,b,mid,fp

        if ((abs(b-a)/2.0) < tol) exit

        if (fa*fp > 0) then
            a = mid
        else 
               b = mid
        end if

    end do
    
end program bisection

! Function stays outside or in a 'contains' block
real(8) function f(x) result(y)
    implicit none
    real(8), intent(in) :: x
    y = x**3.0 + 4.0*x**2.0 - 20.0  
end function f