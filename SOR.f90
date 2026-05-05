program SOR
	implicit none

	integer, parameter :: n = 4, max_itr = 100
	real :: A(n, n), B(n), x(n), x_old(n)
	integer :: i,j,k
	real :: sum_val, gs_val, w, tol

	tol = 10e-4
	w = 1.1

	open(10, file="jacobi_in.txt")

	do i = 1,n
		read(10,*) (A(i,j), j= 1, n)
	end do 	

	read(10,*) (B(i), i = 1, n)

	do k = 1, max_itr
		x_old = x

		do i = 1, n
			sum_val = 0.0

			do j = 1, n
				if (i /= j) then
					sum_val = sum_val + A(i,j) * x(j)
				end if 
			end do 

			gs_val = (B(i) - sum_val) / A(i,i)

			x(i) = (1.0 - w)*x(i) + w*gs_val 
		end do 

	end do 

	print*, x
end program