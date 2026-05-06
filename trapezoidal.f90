program trapezoidal
	implicit none

	real :: f, I_F, h, a, b, sum_val, x, exact_val
	integer :: n, i,j

	a = 1.0; b = 9.0
	n = 30
	h = (b - a) / n

	sum_val = f(a) + f(b)
	exact_val = (I_f(b) - I_f(a))

	print '(A30, A25, A30)', "Approximate Value", "Exact Value", "Relative Error"

	do i = 1, n-1
		x = a + i*h
		sum_val = sum_val + 2.0 * f(x)
	end do 

	sum_val = h/2.0 * sum_val

	print '(F30.5, F25.5, F30.5)', sum_val, exact_val, (abs(exact_val-sum_val)/exact_val)
	!print*, "Integral: ", h/2.0 * sum_val 
	!print*, "Exact Integral: ", exact_val
end program

real function f(t) result(u)
	implicit none

	real, intent(in) :: t

	u = (2.0*t**2.0 + t**(2.5) - 1.0) / (t**2.0)
end function f

real function I_f(t) result(u)
	implicit none

	real, intent(in) :: t

	u = (2.0*t + 2.0/3.0*t**(3.0/2.0) + 1.0/t)

end function I_f