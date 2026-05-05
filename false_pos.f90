program false_pos
	implicit none
	
	real :: f
	real :: fa, fb, mid, f_mid, a,b, tol
	integer :: i, max_iter, iter

	tol = 10e-5
	iter = 0
	max_iter = 100
	
	a = 1.0
	b = 2.0

	fa = f(a)
	fb = f(b)	


	if ((fa*fb) > 0) then
		print*, "No root exits in provided interval!"
		return 
	end if

	do while (iter < max_iter) 
		iter = iter + 1

		mid = b - fb * (b - a) / (fb - fa)
		f_mid = f(mid)

		print*, iter, a, b, mid, f_mid

		if (abs(f_mid) < tol) exit

		if (fa * f_mid > 0) then
			a = mid
			fa = f_mid
		else 
			b = mid
			fb = f_mid
		end if

	end do  

	print*, "Estimated root=", mid
end program

real function f(x) result(y)
	implicit none

	real, intent(in) :: x

	y = exp(x) + 2.0**(-x) + 2.0*cos(x) - 6.0 
end function f 