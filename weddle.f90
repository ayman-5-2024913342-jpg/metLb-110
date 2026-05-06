program weddle
	implicit none

	real :: f, I_f, x, a,b, exact_val, sum_val, h, rel_error
	integer :: i, n 

	n = 30
	a = 1.0; b = 9.0 
	h = (b - a) / real(n)
	sum_val = 0.0

	exact_val = (I_f(b) - I_f(a))

	print '(A60, A45, A35)',"Approximate Value", "Exact Value", "Relative Error"

	do i = 0, n-6, 6
		sum_val = sum_val + 1.0 * f(a + (real(i)*h))
		sum_val = sum_val + 5.0 * f(a+ ((real(i) + 1.0))*h)
		sum_val = sum_val + 1.0 * f(a+ ((real(i) + 2.0))*h)
		sum_val = sum_val + 6.0 * f(a+ ((real(i) + 3.0))*h)
		sum_val = sum_val + 1.0 * f(a+ ((real(i) + 4.0))*h)
		sum_val = sum_val + 5.0 * f(a+ ((real(i) + 5.0))*h)

		if (i + 6 == n) then
			sum_val = sum_val + 1.0 * f(a + ((real(i) + 6.0))*h) 
		end if
	end do   

	sum_val = 3.0*h/10.0 * (sum_val)
	rel_error = abs((exact_val - sum_val))/sum_val

	print '(F60.5, F45.5, F35.5)', sum_val, exact_val, rel_error
end program

real function f(t) result(u)
	implicit none
	real, intent(in) :: t

	u = (2.0*t**2.0 + t**(2.5) - 1.0) / (t**2.0)
end function f

real function I_f(t) result(u)
	implicit none
	real, intent(in) :: t

	u = 2.0*t + (2.0/3.0)*t**(3.0/2.0) + 1.0/t
end function I_f