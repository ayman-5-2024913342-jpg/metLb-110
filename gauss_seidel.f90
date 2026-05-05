program gauss_seidel
	implicit none

	integer, parameter :: n=4, max_itr = 100
	real :: A(n,n), B(n), x(n), x_old(n)
	integer :: i,j,k
	real :: sum_val, tol 

	tol = 10e-4

	open(10, file="jacobi_in.txt")

	do i = 1,n
		read(10,*) (A(i,j), j= 1, n)
	end do 	

	read(10,*) (B(i), i = 1, n)

	!===== Main Logic ====

	do k = 1, max_itr
		x_old = x

		do i = 1, n
			sum_val = 0.0

			do j = 1, n
				if (i /= j) then
					sum_val = sum_val + A(i,j) * x(i)
				end if 
			end do
			x(i) = (b(i) - sum_val) / A(i,i)
		end do 

		if (maxval(abs(x - x_old)) < tol) exit

		!putting x_new = x will turn this into jacobi
	end do 

	print*, x
end program