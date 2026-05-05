program fixed_point_iter
	implicit none

	real :: f1, g1, f2, g2, f3, g3, x, x_new, tol
	integer :: i,j, max_iter, iter

	tol = 10e-4
	x = 1.4
	max_iter = 100
	iter = 0

	print*,"g(x) for formula one=", g1(x), "|g(x)| > 1, so it diverges"
	print*, "g(x) for formula two=", g2(x), "0 < |g(x)| < 1, so it converges"
	print*, "g(x) for formula one=", g3(x), "0 < |g(x)| < 1, so it converges"
	print*, ""


	!================Formula Two=========================
	print*, "         iter    x             x_new            error"
	x_new = 0.0
	do while (iter < max_iter) 
		iter = iter + 1

		x_new = f2(x)

		if (abs(x_new - x) < tol) then
			print*, "Converged!"
			exit
		end if

		print*, iter, x, x_new, abs(x_new-x)

		x = x_new
	end do
	print '(A6, F8.5)', "root=", x_new
	print*, ""

	!================Formula Three=========================
	print*, "         iter    x             x_new            error"
	iter = 0
	x = 1.4
	x_new = 0.0
	do while (iter < max_iter) 
		iter = iter + 1

		x_new = f3(x)

		if (abs(x_new - x) < tol) then
			print*, "Converged!"
			exit
		end if

		print*, iter, x, x_new, abs(x_new-x)

		x = x_new
	end do

	print '(A, F8.5)', "root=", x_new
	print*, ""
	
end program

real function f1(x) result(u)
	implicit none
	real, intent(in) :: x

	u = 1.0/2.0 * (5.0 - x**3.0)
end function

real function g1(x) result(u)
	implicit none
	real, intent(in) :: x

	u = -3.0/2.0 * ( x**2.0)
end function

real function f2(x) result(u)
	implicit none
	real, intent(in) :: x

	u = (5.0 - 2.0*x)**(1.0/3.0)
end function

real function g2(x) result(u)
	implicit none
	real, intent(in) :: x

	u = -2.0/3.0 * (x) ** (-2.0 / 3.0)
end function

real function f3(x) result(u)
	implicit none
	real, intent(in) :: x

	u = (2.0*x**3.0 + 5.0) / (3.0*x**2 + 2.0)
end function

real function g3(x) result(u)
	implicit none
	real, intent(in) :: x

	u = (6.0*x*(x**3.0 + 2.0*x -5.0)) / (3.0*x**2.0 + 2.0)**2.0
end function