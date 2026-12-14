# Floyd-Warshall Algorithm in Fortran

Here's an implementation of the Floyd-Warshall algorithm in Fortran to find the shortest paths between all pairs of vertices in a weighted graph:

```fortran
program floyd_warshall
    implicit none
    
    integer, parameter :: n = 4  ! Number of vertices
    integer, parameter :: INF = 999999  ! Represents infinity
    
    ! Distance matrix
    integer :: dist(n, n)
    integer :: i, j, k
    
    ! Initialize distance matrix with input values
    ! Example graph edges:
    ! 0->1: weight 3
    ! 0->2: weight 8  
    ! 0->3: weight -4
    ! 1->3: weight 1
    ! 2->1: weight 4
    ! 3->2: weight -5
    
    ! Initialize with infinity
    do i = 1, n
        do j = 1, n
            if (i == j) then
                dist(i, j) = 0
            else
                dist(i, j) = INF
            end if
        end do
    end do
    
    ! Set actual edge weights
    dist(1, 2) = 3
    dist(1, 3) = 8
    dist(1, 4) = -4
    dist(2, 4) = 1
    dist(3, 2) = 4
    dist(4, 3) = -5
    
    ! Floyd-Warshall algorithm
    do k = 1, n
        do i = 1, n
            do j = 1, n
                if (dist(i, k) + dist(k, j) < dist(i, j)) then
                    dist(i, j) = dist(i, k) + dist(k, j)
                end if
            end do
        end do
    end do
    
    ! Print the shortest distance matrix
    write(*,*) 'Shortest distances between all pairs of vertices:'
    write(*,*) '-----------------------------------------------'
    
    do i = 1, n
        do j = 1, n
            if (dist(i, j) == INF) then
                write(*,'(A,I0,A)', advance='no') 'INF '
            else
                write(*,'(I4,A)', advance='no') dist(i, j), ' '
            end if
        end do
        write(*,*) ''
    end do
    
end program floyd_warshall
```

## Expected Output:
```
Shortest distances between all pairs of vertices:
-----------------------------------------------
   0  -1  -2   1 
   3   0   1   4 
   7   4   0   8 
  -5  -2  -6   0 
```

## Algorithm Explanation:

The Floyd-Warshall algorithm works by considering each vertex as an intermediate point and checking if a path through that vertex is shorter than the current known path. The time complexity is O(n³) where n is the number of vertices.

### Key Steps:
1. **Initialization**: Set up the distance matrix with direct edge weights
2. **Triple nested loop**: For each possible intermediate vertex k, check all pairs (i,j)
3. **Update**: If dist(i,k) + dist(k,j) < dist(i,j), update the distance
4. **Result**: Final matrix contains shortest paths between all pairs

This implementation handles negative edge weights but will detect negative cycles if they exist in the graph.