program integral 
	implicit none

	real :: x_vals(0:12), f_vals(0:12), h, sum_val
	integer :: i,j, n

	open(10, file="data.txt")

	read(10,*) x_vals
	read(10,*) f_vals

	!=============== Trapizoidal Rule =============================
	sum_val = 0.0
	h = 0.0
	
	do i = 1,10
		sum_val = sum_val + 2.0 * (f_vals(i))
	end do 

	print '(A60, F8.5)', "a) Trapizoidal Rule = ", h/2.0 * sum_val

	!============== Simpsons Rule (1/3) ============================
	sum_val = 0.0
	sum_val = f_vals(0) + f_vals(11)

	do i = 1, 10
		if (mod(i,2) /= 0) then
			sum_val = sum_val + 4.0 * (f_vals(i)*h)
		else 
			sum_val = sum_val + 2.0 * (f_vals(i)*h)
		end if 
	end do 

	print '(A60, F8.5)', "b) Simpsons 1/3 Rule = ", (h/3.0 * sum_val)
end program integral

