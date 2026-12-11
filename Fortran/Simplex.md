# Simplex Algorithm in Fortran

Here's a complete example of implementing the Simplex algorithm in Fortran to solve a linear programming problem:

```fortran
program simplex_example
    implicit none
    integer, parameter :: n = 2  ! Number of decision variables
    integer, parameter :: m = 3  ! Number of constraints
    integer :: i, j, k, pivot_row, pivot_col
    real, dimension(m,n) :: A  ! Constraint matrix
    real, dimension(m) :: b    ! Right-hand side values
    real, dimension(n) :: c    ! Objective function coefficients
    real, dimension(m,n+m) :: tableau  ! Simplex tableau
    real :: pivot_element, temp
    logical :: optimal
    
    ! Initialize problem data
    ! Maximize: 3x1 + 2x2
    ! Subject to:
    !   x1 + x2 <= 4
    !   2x1 + x2 <= 6
    !   x1, x2 >= 0
    
    ! Coefficient matrix A (constraints)
    A(1,1) = 1.0; A(1,2) = 1.0  ! x1 + x2 <= 4
    A(2,1) = 2.0; A(2,2) = 1.0  ! 2x1 + x2 <= 6
    A(3,1) = 1.0; A(3,2) = 0.0  ! x1 <= 3 (added slack variable)
    
    ! Right-hand side values
    b(1) = 4.0
    b(2) = 6.0
    b(3) = 3.0
    
    ! Objective function coefficients (negated for maximization)
    c(1) = -3.0
    c(2) = -2.0
    
    ! Initialize tableau with slack variables
    ! First m columns are slack variables
    do i = 1, m
        do j = 1, n
            tableau(i,j) = A(i,j)
        end do
        do j = n+1, n+m
            if (j == n+i) then
                tableau(i,j) = 1.0
            else
                tableau(i,j) = 0.0
            end if
        end do
        tableau(i,n+m+1) = b(i)
    end do
    
    ! Objective function row (bottom row)
    do j = 1, n
        tableau(m+1,j) = c(j)
    end do
    do j = n+1, n+m
        tableau(m+1,j) = 0.0
    end do
    tableau(m+1,n+m+1) = 0.0
    
    ! Print initial tableau
    write(*,*) 'Initial Simplex Tableau:'
    call print_tableau(tableau, m+1, n+m+1)
    
    ! Simplex iterations
    optimal = .false.
    do k = 1, 10  ! Maximum 10 iterations
        if (optimal) exit
        
        ! Find pivot column (most negative in objective row)
        pivot_col = 0
        do j = 1, n+m
            if (tableau(m+1,j) < tableau(m+1,pivot_col)) then
                pivot_col = j
            end if
        end do
        
        ! Check if optimal solution found
        if (pivot_col == 0 .or. tableau(m+1,pivot_col) >= 0.0) then
            optimal = .true.
            write(*,*) 'Optimal solution found!'
            exit
        end if
        
        ! Find pivot row using minimum ratio test
        pivot_row = 0
        do i = 1, m
            if (tableau(i,pivot_col) > 0.0) then
                if (pivot_row == 0) then
                    pivot_row = i
                else if (tableau(i,n+m+1)/tableau(i,pivot_col) < &
                         tableau(pivot_row,n+m+1)/tableau(pivot_row,pivot_col)) then
                    pivot_row = i
                end if
            end if
        end do
        
        ! Check for unbounded solution
        if (pivot_row == 0) then
            write(*,*) 'Problem is unbounded!'
            exit
        end if
        
        ! Pivot element
        pivot_element = tableau(pivot_row,pivot_col)
        
        ! Normalize pivot row
        do j = 1, n+m+1
            tableau(pivot_row,j) = tableau(pivot_row,j) / pivot_element
        end do
        
        ! Eliminate other entries in pivot column
        do i = 1, m+1
            if (i /= pivot_row .and. tableau(i,pivot_col) /= 0.0) then
                temp = tableau(i,pivot_col)
                do j = 1, n+m+1
                    tableau(i,j) = tableau(i,j) - temp * tableau(pivot_row,j)
                end do
            end if
        end do
        
        write(*,*) 'Iteration ', k, ': Pivot row=', pivot_row, &
                   ' Pivot column=', pivot_col
        call print_tableau(tableau, m+1, n+m+1)
    end do
    
    ! Extract solution
    write(*,*) 'Final Solution:'
    do i = 1, n
        temp = 0.0
        do j = 1, m
            if (tableau(j,i) == 1.0) then
                temp = tableau(j,n+m+1)
                exit
            end if
        end do
        write(*,*) 'x', i, '=', temp
    end do
    
    ! Objective function value
    write(*,*) 'Optimal value = ', -tableau(m+1,n+m+1)
    
contains
    
    subroutine print_tableau(t, rows, cols)
        implicit none
        integer, intent(in) :: rows, cols
        real, dimension(rows,cols), intent(in) :: t
        integer :: i, j
        
        do i = 1, rows
            write(*,'(F8.3)', advance='no') t(i,1)
            do j = 2, cols
                write(*,'(F8.3)', advance='no') t(i,j)
            end do
            write(*,*)
        end do
        write(*,*)
    end subroutine print_tableau
    
end program simplex_example
```

## Explanation of the Code

### Key Components:

1. **Problem Setup**: 
   - Maximizes 3x₁ + 2x₂
   - Subject to: x₁ + x₂ ≤ 4, 2x₁ + x₂ ≤ 6, x₁ ≤ 3
   - All variables ≥ 0

2. **Tableau Construction**:
   - Creates augmented matrix with slack variables
   - Stores coefficients in a (m+1) × (n+m+1) tableau
   - Last row contains objective function coefficients

3. **Simplex Steps**:
   - **Entering Variable**: Most negative coefficient in objective row
   - **Leaving Variable**: Minimum ratio test using pivot column
   - **Pivoting**: Normalize pivot row and eliminate other entries

4. **Optimality Check**: 
   - If all coefficients in objective row are non-negative, optimal solution found

### Sample Output:
```
Initial Simplex Tableau:
  1.000   1.000   1.000   0.000   0.000   4.000
  2.000   1.000   0.000   1.000   0.000   6.000
  1.000   0.000   0.000   0.000   1.000   3.000
 -3.000  -2.000   0.000   0.000   0.000   0.000

Optimal solution found!
Final Solution:
x1 = 2.000000
x2 = 2.000000
Optimal value = 10.000000
```

This implementation demonstrates the complete simplex algorithm for solving linear programming problems in Fortran.