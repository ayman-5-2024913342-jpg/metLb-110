program simp_38
	implicit none

	real :: sum_val, x, f, I_f, h, a,b, rel_error, exact_val
	integer :: i,j, n

	a = 1.0; b = 9.0
	n = 30
	h = (b-a)/n

	sum_val = f(a) + f(b)
	exact_val = (I_f(b) - I_f(a))

	print '(A45, A45, A45)', "Approximate Value", "Exact Value", "Relative Error"
	do i = 1, n-1
		x = a + i*h

		if (mod(i,3) == 0) then
			sum_val = sum_val + 2.0*f(x)
		else 
			sum_val = sum_val + 3.0*f(x)
		end if

	end do 

	sum_val = 3.0 *h / 8.0 * sum_val
	rel_error = abs(exact_val - sum_val) / exact_val
	print '(F45.5, F45.5, F45.5)', sum_val, exact_val, rel_error
	
end program simp_38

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