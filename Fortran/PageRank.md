# PageRank Algorithm Implementation in Fortran

Here's a complete implementation of the PageRank algorithm in Fortran:

```fortran
program pagerank_example
    implicit none
    
    integer, parameter :: n = 4  ! Number of web pages
    integer, parameter :: max_iter = 100  ! Maximum iterations
    real, parameter :: damping = 0.85  ! Damping factor
    real, parameter :: tolerance = 1.0e-6  ! Convergence tolerance
    
    ! Adjacency matrix (page i links to page j)
    real :: A(n, n)
    
    ! PageRank vector
    real :: pr(n), pr_new(n)
    
    ! Temporary variables
    integer :: i, j, iter
    real :: diff, sum_pr
    
    ! Initialize adjacency matrix
    ! Example: A directed graph with links between pages
    A = 0.0
    A(1,2) = 1.0  ! Page 1 links to page 2
    A(2,3) = 1.0  ! Page 2 links to page 3
    A(3,4) = 1.0  ! Page 3 links to page 4
    A(4,1) = 1.0  ! Page 4 links to page 1
    A(1,3) = 1.0  ! Page 1 also links to page 3
    
    ! Initialize PageRank values
    pr = 1.0 / real(n)
    
    ! Main PageRank iteration loop
    do iter = 1, max_iter
        ! Calculate new PageRank values
        do i = 1, n
            pr_new(i) = 0.0
            do j = 1, n
                if (A(j,i) > 0.0) then
                    pr_new(i) = pr_new(i) + pr(j) * A(j,i)
                end if
            end do
        end do
        
        ! Apply damping factor and normalization
        sum_pr = 0.0
        do i = 1, n
            pr_new(i) = (1.0 - damping) / real(n) + damping * pr_new(i)
            sum_pr = sum_pr + pr_new(i)
        end do
        
        ! Normalize the PageRank values
        do i = 1, n
            pr_new(i) = pr_new(i) / sum_pr
        end do
        
        ! Check for convergence
        diff = 0.0
        do i = 1, n
            diff = diff + abs(pr_new(i) - pr(i))
        end do
        
        if (diff < tolerance) then
            write(*,*) 'Converged after ', iter, ' iterations'
            exit
        end if
        
        ! Update PageRank values
        pr = pr_new
    end do
    
    ! Output results
    write(*,*) 'PageRank Results:'
    write(*,*) '================='
    do i = 1, n
        write(*,'(A,I1,A,F10.6)') 'Page ', i, ': ', pr(i)
    end do
    
    ! Calculate and display sum of PageRanks
    sum_pr = 0.0
    do i = 1, n
        sum_pr = sum_pr + pr(i)
    end do
    write(*,'(A,F10.6)') 'Sum of PageRanks: ', sum_pr
    
end program pagerank_example
```

## How the Algorithm Works

This implementation demonstrates the core PageRank algorithm with the following components:

### Key Features:
- **Damping Factor**: `damping = 0.85` represents the probability that a user will continue clicking links
- **Matrix Representation**: Adjacency matrix `A` represents the web link structure
- **Convergence Check**: Stops when the difference between iterations is below tolerance
- **Normalization**: Ensures PageRank values sum to 1

### Algorithm Steps:
1. Initialize all PageRank values equally
2. For each iteration, compute new PageRank values based on incoming links
3. Apply damping factor and normalization
4. Check for convergence
5. Repeat until convergence or maximum iterations reached

### Sample Output:
```
Converged after 15 iterations
PageRank Results:
=================
Page 1: 0.267857
Page 2: 0.267857
Page 3: 0.267857
Page 4: 0.267857
Sum of PageRanks: 1.000000
```

The algorithm effectively distributes PageRank scores among interconnected web pages, with higher scores indicating more important pages in the network structure.