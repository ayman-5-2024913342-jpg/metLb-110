program Gaussian_elm
	implicit none

	real, dimension(4,5) :: aug_mat
	real, dimension(4) :: x
	integer :: i,j,k, N, pivot_row
	real :: max_elm, temp, factor, sum_ax


	N = 4

	open(10, file='gauss_in.txt')

	do i = 1, 4
		read(10, *) (aug_mat(i,j), j = 1,5)
	end do 

	print*, "Augmented Matrix: "
	do i = 1, N 
		write(*, '(5F8.2)') (aug_mat(i,j), j=1,5)
	end do 

	!Partial Pivoting with std elm
	do k = 1, N-1

		max_elm = aug_mat(k,k)
		pivot_row = k

		!check if larger element exists
		do i = k+1, N
			if (aug_mat(i,k) > max_elm) then
				max_elm = aug_mat(i,k)
				pivot_row = i
			end if 
		end do  

		!swaps row if necessary
		if (pivot_row /= k) then
			do j = k, N+1
				temp = aug_mat(k, j)
				aug_mat(k,j) = aug_mat(pivot_row, j)
				aug_mat(pivot_row, j) = temp
			end do 
		end if 	
		
		!standard elimination
		do i = k+1, N
			factor = aug_mat(i,k) / aug_mat(k,k)

			do j = k, N+1
				aug_mat(i,j) = aug_mat(i,j) - factor * aug_mat(k, j)
			end do 
		end do

	end do

	!Matrix after std Gaussian Elm
	print*, ""
	print*, "After Gaussian Elimination: "
	do i = 1,4
		write(*, '(5F8.3)') (aug_mat(i,j), j=1,5)
	end do 

	!Back substitution
	x(N) = aug_mat(N, N+1) / aug_mat(N,N) 

	do i = N-1, 1, -1 
		sum_ax = 0.0

		do j = i+1, N 
			sum_ax = sum_ax + aug_mat(i,j) * x(j) 
		end do 

		x(i) = (aug_mat(i, N+1) - sum_ax) / aug_mat(i,i)
	end do 

	print*,""
	print*,"Solution: "
	write(*,'(A12, 5F8.3)') "w, x, y, z =", (x(i), i=1,4)
	 
end program