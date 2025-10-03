module matrixFuncs
contains

	function matrixInput(m,n) result (A)
	implicit none
		integer, intent(in) :: n
		integer, intent(in) :: m
		real, allocatable :: A(:,:)
		integer :: i
		integer :: y
		allocate(A(m,n))
		
		
		
		print *, "Line by line, input the numbers into Matrix 1. Column by column"
		do i = 1, n
			print *, "Column", i
			do y = 1, m
				read(*,*) A(y,i)
			end do
		end do				
		
	end function matrixInput
	
	
	subroutine matrixPrint(A)
		implicit none
		real, allocatable, intent(in) :: A(:,:)
		integer :: i
		integer :: y
		
		do i = 1, size(A,1)
			print*, ""
			do y = 1, size(A,2)
				write(*,'(F6.1)', advance='no') A(i,y)
			end do
		end do

	end subroutine matrixPrint
	
end module matrixFuncs


program matrixMultiplication
	use matrixFuncs
	implicit none
	
	! Define Types
	integer :: row1
	integer :: col1 
	integer :: row2
	integer :: col2
	
	real, allocatable :: matrix1(:,:)
	real, allocatable :: matrix2(:,:)
	
	real, allocatable :: A(:,:)

	integer :: i
	integer :: y
	integer :: u
	
	real :: sum
	
	! Set values to satisfy input loop conditions
	row1 = 0
	col1 = 0
	row2 = 1
	row2 = 1
	
	! Check that matrix 1 Colums == matrix 2 Rows
	do while (col1 /= row2)

		print *, "What is the size of your first matrix. Rows Cols"
		read(*,*) row1, col1
		
		print *, ""

		print *, "What is the size of your second matrix. Rows Cols"
		read(*,*) row2, col2
		
	end do

	! Allocate size of 2D Arrays
	allocate(matrix1(row1, col1))
	allocate(matrix2(row2, col2))
	allocate(A(row1, col2))
	
	! Matrix Input Function
	matrix1 = matrixInput(row1, col1)
	matrix2 = matrixInput(row2, col2)

	! Matrix Multiplication
	do i = 1, row1
		do u = 1, col2
			sum = 0
			do y = 1, col1
			
				sum = sum + (matrix1(i,y) * matrix2(y,u))
				
			end do
			A(i,u) = sum
		end do
	end do
	
	call matrixPrint(A)
	
end program matrixMultiplication
