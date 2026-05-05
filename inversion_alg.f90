program mat_inv
	implicit none

	integer, parameter :: n = 4
	real :: A(n,n), B(n), aug_mat(n,2*n), x(n), inv(n,n)
	integer :: i,j,k, pivot_row
	real :: temp, max_elm

	open(10, file="inv_in.txt")
	open(11, file='inv_out.txt')

	do i = 1,n 
		read(10, *) (A(i,j), j=1,4)
	end do 

	read(10, *) B

	aug_mat = 0.0d0
	aug_mat(1:n, 1:n) = A(1:n, 1:n)
	do i = 1,n
		aug_mat(i,i+n) = 1.0d0
	end do 

	print*, "Augmented Matrix: [A|I]: "
	do i = 1,n
		print*, (aug_mat(i,j), j=1,2*n)
	end do

	do k = 1, n

		max_elm = abs(aug_mat(k,k))
		pivot_row = k

		do i = k+1, n 
			if (abs(aug_mat(i,k)) > max_elm) then
				max_elm = aug_mat(i,k)
				pivot_row = i
			end if 
		end do 

		if (pivot_row /= k) then
			do j = k, 2*n
				temp = aug_mat(k,j)
				aug_mat(k,j) = aug_mat(pivot_row, j)
				aug_mat(pivot_row, j) = temp
			end do 
		end if 

		!Check if singular
		temp = aug_mat(k,k)
		if (abs(temp) < 0.000000001) then
			print*, "Matrix is singular!"
			stop
		end if 

		!Normalize
		aug_mat(k, :) = aug_mat(k, :) / temp
		do i = 1,n
			if (i /= k) then
				temp = aug_mat(i,k)
				aug_mat(i,:) = aug_mat(i,:) - temp*aug_mat(k, :)
			end if
		end do 
	end do 

	inv(1:n, 1:n) = aug_mat(1:n, n+1:2*n)

	x = matmul(inv, B)

	print*, ""
	print*, x
	write(11, *) "w, x, y, z=", x
end program