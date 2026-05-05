program secant_algorithm
	implicit none

	real :: x0,x1,x2, f_x1, f_x0, tol
	integer :: iter, max_iter, i

	max_iter = 100
	iter = 0
	tol = 1e-4 
	x0 = 0.0
	x1 = 1.0
	f_x0 = f(x0)

	do while (iter < max_iter)

		iter = iter + 1

		f_x1 = f(x1)

		if (abs(f_x1 - f_x0) < tol) exit

		x2 = x1 - f_x1 * (x1 - x0) / (f_x1 - f_x0)

		print*, iter, x2

		if (abs(x2 - x1) < tol) exit

		x0 = x1
		f_x0 = f_x1
		x1 = x2
	end do 

	contains

	real function f(x) result(y)
		implicit none
		real :: x

		y = 4.0*x**3.0 - 1.0 - exp((x**2.0) / 2.0)

	end function f

end program 

