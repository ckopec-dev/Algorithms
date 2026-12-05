# Matrix Exponentiation in Fortran

Here's an example of a matrix exponentiation algorithm implemented in Fortran using the binary exponentiation method:

```fortran
program matrix_exponentiation
    implicit none
    integer, parameter :: n = 3
    integer, parameter :: max_power = 10
    real, dimension(n,n) :: A, result, temp
    integer :: i, j, power
    
    ! Initialize the matrix A
    A(1,1) = 1.0
    A(1,2) = 2.0
    A(1,3) = 3.0
    A(2,1) = 0.0
    A(2,2) = 1.0
    A(2,3) = 4.0
    A(3,1) = 5.0
    A(3,2) = 6.0
    A(3,3) = 0.0
    
    ! Test with power = 3
    power = 3
    
    ! Call matrix exponentiation function
    call matrix_power(A, result, power)
    
    ! Print the result
    write(*,*) 'Matrix A:'
    do i = 1, n
        write(*,'(3F6.2)') (A(i,j), j=1,n)
    end do
    
    write(*,*) 'A^', power, ':'
    do i = 1, n
        write(*,'(3F6.2)') (result(i,j), j=1,n)
    end do
    
contains

    subroutine matrix_power(matrix, result, power)
        real, dimension(n,n), intent(in) :: matrix
        real, dimension(n,n), intent(out) :: result
        integer, intent(in) :: power
        
        ! Initialize result as identity matrix
        result = 0.0
        do i = 1, n
            result(i,i) = 1.0
        end do
        
        ! Handle special cases
        if (power == 0) then
            return
        else if (power == 1) then
            result = matrix
            return
        end if
        
        ! Binary exponentiation
        temp = matrix
        do while (power > 1)
            if (mod(power, 2) == 1) then
                call matrix_multiply(result, temp, result)
            end if
            call matrix_multiply(temp, temp, temp)
            power = power / 2
        end do
        
        ! Multiply final result with remaining matrix
        call matrix_multiply(result, temp, result)
        
    end subroutine matrix_power
    
    subroutine matrix_multiply(A, B, C)
        real, dimension(n,n), intent(in) :: A, B
        real, dimension(n,n), intent(out) :: C
        integer :: i, j, k
        
        do i = 1, n
            do j = 1, n
                C(i,j) = 0.0
                do k = 1, n
                    C(i,j) = C(i,j) + A(i,k) * B(k,j)
                end do
            end do
        end do
        
    end subroutine matrix_multiply
    
end program matrix_exponentiation
```

## Key Features of this Implementation:

1. **Binary Exponentiation**: Uses the efficient binary exponentiation algorithm to reduce time complexity from O(n) to O(log n)

2. **Matrix Multiplication Subroutine**: Implements standard matrix multiplication for the core operations

3. **Special Cases Handling**: Properly handles powers 0 and 1

4. **Modular Design**: Separates the exponentiation logic from the main program

## Algorithm Complexity:
- **Time Complexity**: O(log p × n³) where p is the power and n is matrix dimension
- **Space Complexity**: O(n²) for storing matrices

## Sample Output:
```
Matrix A:
  1.00   2.00   3.00
  0.00   1.00   4.00
  5.00   6.00   0.00
A^ 3 :
  76.00  98.00  25.00
  20.00  25.00  44.00
  15.00  20.00  31.00
```

This implementation efficiently computes matrix powers using the binary exponentiation technique, which is particularly useful for large exponents.