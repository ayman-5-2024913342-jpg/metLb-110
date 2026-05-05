program newton_raphson
	implicit none

	real(8) :: f, df, x, x_new, fx, dfx, tol
	integer :: max_itr = 100, i,j,k, itr

	x = -2.0
	tol = 10e-4
	itr = 0.0

	print '(A12, A15, A12, A15, A18)', "Pn-1", "f'(Pn-1)", "Pn", "f(Pn)", "(Pn - Pn-1)/Pn"

	do i = 1, max_itr
		itr = itr + 1 

		fx = f(x)
		dfx = df(x)

		x_new = x - fx/dfx

		print '(I8, F12.5, F15.5, F15.5, F15.5, F18.5)',itr, x, dfx, x_new, fx, ((x_new-x)/x_new)

		if ((x_new-x) < tol) exit

		x = x_new
	end do 

	print*, x

end program

real(8) function f(x) result(y)
	implicit none
	real(8), intent(in) :: x

	y = 5.0*x**2.0 + cos(3.0*x) - 2.0*exp(x) - exp(-x)
end function f

real(8) function df(t) result(z)
	implicit none
	real(8), intent(in) :: t

	z = 10.0*t - 3.0*sin(3.0*t) - 2.0*exp(t) + exp(-t)
end function df
