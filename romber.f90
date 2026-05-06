program romberg_integration
    implicit none
    integer :: n, i, j
    real(8) :: a, b, h, sum_f
    real(8), allocatable :: R1(:), R2(:)

    ! Input parameters
    a = 0.0_8          ! Lower bound
    b = 1.0_8          ! Upper bound
    n = 5              ! Number of rows
    
    allocate(R1(n), R2(n))

    ! Step 1: Initial Trapezoidal estimate
    h = b - a
    R1(1) = 0.5_8 * h * (f(a) + f(b))
    
    ! Step 2
    print '(A, F12.8)', "Row 1: ", R1(1)

    ! Step 3: Iterate through rows
    do i = 2, n
        ! Step 4: Trapezoidal update (halving h)
        sum_f = 0.0_8
        do j = 1, 2**(i-2)
            sum_f = sum_f + f(a + (j - 0.5_8) * h)
        end do
        
        R2(1) = 0.5_8 * (R1(1) + h * sum_f)

        ! Step 5: Richardson Extrapolation
        do j = 2, i
            R2(j) = R2(j-1) + (R2(j-1) - R1(j-1)) / (4.0_8**(j-1) - 1.0_8)
        end do

        ! Step 6: Output the current row
        print '(A, I2, A, 10F12.8)', "Row ", i, ": ", R2(1:i)

        ! Step 7 & 8: Update h and move Row 2 to Row 1 for next iteration
        h = h / 2.0_8
        R1(1:i) = R2(1:i)
    end do

contains

    ! The function to integrate: e.g., f(x) = x^2
    function f(x) result(res)
        real(8), intent(in) :: x
        real(8) :: res
        res = x**2
    end function f

end program romberg_integration
