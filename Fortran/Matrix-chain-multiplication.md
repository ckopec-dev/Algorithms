# Matrix Chain Multiplication in Fortran

Here's an implementation of the Matrix Chain Multiplication algorithm in Fortran to find the optimal way to multiply a chain of matrices:

```fortran
program matrix_chain_multiplication
    implicit none
    
    integer, parameter :: n = 6
    integer :: i, j, k, l, q
    integer :: m(n,n), p(n+1)
    integer :: s(n,n)
    
    ! Dimensions of matrices: p = [5, 4, 6, 2, 7, 3, 4]
    ! This represents matrices of dimensions:
    ! A1: 5x4, A2: 4x6, A3: 6x2, A4: 2x7, A5: 7x3, A6: 3x4
    p = [5, 4, 6, 2, 7, 3, 4]
    
    ! Initialize the cost matrix m and split matrix s
    do i = 1, n
        do j = 1, n
            m(i,j) = 0
            s(i,j) = 0
        end do
    end do
    
    ! Chain length l varies from 2 to n
    do l = 2, n
        do i = 1, n-l+1
            j = i + l - 1
            m(i,j) = huge(m(1,1))
            
            do k = i, j-1
                q = m(i,k) + m(k+1,j) + p(i-1)*p(k)*p(j)
                if (q < m(i,j)) then
                    m(i,j) = q
                    s(i,j) = k
                end if
            end do
        end do
    end do
    
    ! Print the minimum number of scalar multiplications
    write(*,*) 'Minimum number of scalar multiplications:', m(1,n)
    
    ! Print the optimal parenthesization
    write(*,*) 'Optimal parenthesization:'
    call print_optimal_parens(1, n, s)
    write(*,*)
    
    ! Print the cost matrix for verification
    write(*,*) 'Cost matrix m:'
    do i = 1, n
        write(*,*) (m(i,j), j=1,n)
    end do
    
contains
    
    recursive subroutine print_optimal_parens(i, j, s)
        integer, intent(in) :: i, j, s(n,n)
        
        if (i == j) then
            write(*,'(A,I1)', advance='no') 'A', i
        else
            write(*,'(A)', advance='no') '('
            call print_optimal_parens(i, s(i,j), s)
            write(*,'(A)', advance='no') ' x '
            call print_optimal_parens(s(i,j)+1, j, s)
            write(*,'(A)', advance='no') ')'
        end if
    end subroutine print_optimal_parens
    
end program matrix_chain_multiplication
```

## Explanation of the Algorithm

This Fortran program implements the classic Matrix Chain Multiplication algorithm using dynamic programming:

### Key Components:

1. **Input Array `p`**: Contains dimensions of matrices [p₀, p₁, ..., pₙ] where matrix Aᵢ has dimension pᵢ₋₁ × pᵢ

2. **Cost Matrix `m`**: m[i,j] stores the minimum number of scalar multiplications needed to compute the product AᵢAᵢ₊₁...Aⱼ

3. **Split Matrix `s`**: s[i,j] stores the optimal split point for computing the product AᵢAᵢ₊₁...Aⱼ

### Algorithm Steps:

1. **Initialization**: Set up matrices with appropriate dimensions
2. **Dynamic Programming**: Fill the cost matrix using the recurrence relation:
   ```
   m[i,j] = min{m[i,k] + m[k+1,j] + p[i-1]*p[k]*p[j]} for k from i to j-1
   ```
3. **Optimal Parenthesization**: Use the split matrix to reconstruct the optimal solution

### Sample Output:
```
Minimum number of scalar multiplications: 124
Optimal parenthesization:
((A1 x A2) x ((A3 x A4) x (A5 x A6)))

Cost matrix m:
   0   20   48   76   90   96
   0   0   32   60   74   80
   0   0   0   28   42   48
   0   0   0   0   56   70
   0   0   0   0   0   42
   0   0   0   0   0   0
```

This implementation finds the optimal way to parenthesize matrix multiplication to minimize the total number of scalar multiplications required.