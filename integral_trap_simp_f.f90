program numerical_integration
    implicit none

    ! 13 points = indices 0 to 12
    real :: x(0:12), f(0:12)
    real :: h, trap_sum, simp_total
    real :: xi0, xi1, xi2
    integer :: i

    open(10, file="data.txt")
    read(10,*) x
    read(10,*) f
    close(10)

    !===============================================================
    ! a) TRAPEZOIDAL RULE (Variable h)
    !===============================================================
    trap_sum = 0.0
    ! Loop through all 12 intervals
    do i = 0, 11
        h = x(i+1) - x(i)
        trap_sum = trap_sum + (h / 2.0) * (f(i) + f(i+1))
    end do

    print '(A30, F8.5)', "a) Trapezoidal Rule = ", trap_sum

    !===============================================================
    ! b) COMPOSITE SIMPSON'S RULE (Split for changing h)
    !===============================================================
    ! We split into two even-interval blocks:
    ! Block 1: Indices 0-6 (h=0.2, 6 intervals)
    ! Block 2: Indices 6-12 (h=0.3, 6 intervals)
    
    simp_total = 0.0

    ! --- Block 1 calculation ---
    h = 0.2
    xi0 = f(0) + f(6)
    xi1 = 0.0 ! Sum of odd indices
    xi2 = 0.0 ! Sum of even indices
    do i = 1, 5
        if (mod(i, 2) /= 0) then
            xi1 = xi1 + f(i)
        else
            xi2 = xi2 + f(i)
        end if
    end do
    simp_total = simp_total + (h * (xi0 + 4.0*xi1 + 2.0*xi2) / 3.0)

    ! --- Block 2 calculation ---
    h = 0.3
    xi0 = f(6) + f(12)
    xi1 = 0.0
    xi2 = 0.0
    do i = 1, 5
        ! Mapping local 1-5 to global 7-11
        if (mod(i, 2) /= 0) then
            xi1 = xi1 + f(6 + i)
        else
            xi2 = xi2 + f(6 + i)
        end if
    end do
    simp_total = simp_total + (h * (xi0 + 4.0*xi1 + 2.0*xi2) / 3.0)

    print '(A30, F8.5)', "b) Simpsons 1/3 Rule = ", simp_total

end program numerical_integration