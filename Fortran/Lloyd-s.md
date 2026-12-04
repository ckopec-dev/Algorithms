# Lloyd's Algorithm Implementation in Fortran

Lloyd's algorithm is used for k-means clustering. Here's a complete Fortran implementation:

```fortran
program lloyds_algorithm
    implicit none
    integer, parameter :: n = 100, k = 3, dim = 2
    integer :: i, j, iter, max_iter = 100
    real :: data(n, dim)
    real :: centroids(k, dim)
    real :: new_centroids(k, dim)
    real :: distances(n, k)
    integer :: assignments(n)
    real :: error, prev_error
    logical :: converged
    
    ! Initialize random data points (example dataset)
    call random_seed()
    
    do i = 1, n
        do j = 1, dim
            call random_number(data(i, j))
            data(i, j) = data(i, j) * 10.0  ! Scale to [0, 10]
        end do
    end do
    
    ! Initialize centroids randomly
    do i = 1, k
        do j = 1, dim
            call random_number(centroids(i, j))
            centroids(i, j) = centroids(i, j) * 10.0
        end do
    end do
    
    ! Main Lloyd's algorithm loop
    max_iter = 100
    converged = .false.
    
    do iter = 1, max_iter
        prev_error = error
        
        ! Step 1: Assign points to nearest centroid
        do i = 1, n
            do j = 1, k
                distances(i, j) = sum((data(i, :) - centroids(j, :))**2)
            end do
            assignments(i) = minloc(distances(i, :), dim=1)
        end do
        
        ! Step 2: Update centroids
        new_centroids = 0.0
        
        do i = 1, n
            j = assignments(i)
            new_centroids(j, :) = new_centroids(j, :) + data(i, :)
        end do
        
        ! Count points per cluster and compute new centroids
        do i = 1, k
            if (sum(assignments == i) > 0) then
                new_centroids(i, :) = new_centroids(i, :) / real(sum(assignments == i))
            else
                ! If cluster is empty, keep old centroid
                new_centroids(i, :) = centroids(i, :)
            end if
        end do
        
        ! Check for convergence
        error = 0.0
        do i = 1, k
            error = error + sum((new_centroids(i, :) - centroids(i, :))**2)
        end do
        
        centroids = new_centroids
        
        if (iter > 1 .and. error < 1e-6) then
            converged = .true.
            print *, 'Converged after ', iter, ' iterations'
            exit
        end if
        
        if (iter == max_iter) then
            print *, 'Maximum iterations reached'
        end if
    end do
    
    ! Print final results
    print *, 'Final centroids:'
    do i = 1, k
        print *, 'Centroid ', i, ': ', centroids(i, 1), ', ', centroids(i, 2)
    end do
    
    ! Print cluster assignments for first 10 points
    print *, 'First 10 point assignments:'
    do i = 1, min(10, n)
        print *, 'Point ', i, ' -> Cluster ', assignments(i)
    end do
    
end program lloyds_algorithm
```

## Key Components of the Implementation:

### 1. **Data Structure**
- `data(n, dim)`: n data points in dim-dimensional space
- `centroids(k, dim)`: k centroids in dim-dimensional space
- `assignments(n)`: cluster assignment for each point

### 2. **Algorithm Steps**
1. **Assignment Step**: Each point is assigned to the nearest centroid
2. **Update Step**: Centroids are moved to the mean of their assigned points
3. **Convergence Check**: Algorithm stops when centroids don't change significantly

### 3. **Key Features**
- Uses `minloc()` function to find nearest centroid
- Handles empty clusters by preserving old centroids
- Includes convergence criterion based on centroid movement
- Supports arbitrary dimensions and number of clusters

### 4. **Compilation and Execution**
```bash
gfortran -o lloyds lloyds_algorithm.f90
./lloyds
```

This implementation demonstrates the core principles of Lloyd's algorithm for k-means clustering in Fortran, with proper convergence handling and clear output formatting.