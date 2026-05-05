program jacobi_itr
	implicit none

	integer, parameter :: n = 4, max_itr = 100
	real :: A(n,n), B(n), x(n), x_new(n), history(n, 0:max_itr)
	integer :: i,j,k, n_iter
	real :: sum_val, tol

	tol = 10e-4

	x(1) = 0
	x(2) = 0
	x(3) = 0
	x(4) = 0

	open(10, file="jacobi_in.txt")

	do i = 1,n
		read(10,*) (A(i,j), j = 1,n)
	end do

	read(10,*) B

	print*, ""	
	print*, "Coefficient Mat:"
	do i = 1,n 
		print*, (A(i,j), j = 1,4)
	end do 

	print*,""
	print*, "Constants :"
	do i = 1,n 
		print*, (B(i))
	end do
	print*, ""
	
	!---main logic---
	x_new = 0.0
	history = 0.0
	history(:, 0) = x

	do k = 1, max_itr

		do i = 1,4
			sum_val = 0.0
			
			do j = 1,n
				if (i /= j) then
					sum_val = sum_val + A(i,j)*x(j)
				end if
			end do
			x_new(i) = (b(i) - sum_val) / A(i,i) 
		end do 

		history(:, k) = x_new
		n_iter = k

		if (maxval(abs(x_new - x)) < tol) then
			print*, "Converged !"
			exit
		end if 

		x = x_new
	end do

	print*, ""
	do i = 1,n
		write(*, '(A2, I1, A2, 100F10.4)') "x(", i, ")", (history(i, j), j=0, n_iter)
	end do

	print*, ""
	print*, "Solution Vector"
	print*, x_new
end program 