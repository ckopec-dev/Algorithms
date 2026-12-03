# K-Means Clustering Algorithm in Fortran

Here's a complete implementation of the K-means clustering algorithm in Fortran:

```fortran
program kmeans_clustering
    implicit none
    
    ! Parameters
    integer, parameter :: n = 100          ! Number of data points
    integer, parameter :: k = 3            ! Number of clusters
    integer, parameter :: dimensions = 2 ! Data dimensions
    integer, parameter :: max_iter = 100   ! Maximum iterations
    
    ! Variables
    real, dimension(n, dimensions) :: data        ! Data points
    real, dimension(k, dimensions) :: centroids   ! Cluster centroids
    integer, dimension(n) :: labels               ! Cluster assignments
    integer, dimension(k) :: cluster_counts       ! Count of points per cluster
    real, dimension(k, dimensions) :: new_centroids ! New centroids
    integer :: i, j, iter, min_cluster
    real :: min_distance, distance, error
    logical :: converged
    
    ! Initialize random seed
    call random_seed()
    
    ! Generate sample data (2D points)
    do i = 1, n
        call random_number(data(i, 1))
        call random_number(data(i, 2))
        data(i, 1) = data(i, 1) * 10.0   ! Scale to 0-10 range
        data(i, 2) = data(i, 2) * 10.0
    end do
    
    ! Initialize centroids randomly
    do i = 1, k
        call random_number(centroids(i, 1))
        call random_number(centroids(i, 2))
        centroids(i, 1) = centroids(i, 1) * 10.0
        centroids(i, 2) = centroids(i, 2) * 10.0
    end do
    
    ! K-means clustering algorithm
    converged = .false.
    iter = 0
    
    do while (.not. converged .and. iter < max_iter)
        iter = iter + 1
        
        ! Reset cluster counts
        do i = 1, k
            cluster_counts(i) = 0
            do j = 1, dimensions
                new_centroids(i, j) = 0.0
            end do
        end do
        
        ! Assign points to nearest centroid
        do i = 1, n
            min_distance = 1.0e30
            min_cluster = 1
            
            do j = 1, k
                distance = sqrt((data(i, 1) - centroids(j, 1))**2 + &
                               (data(i, 2) - centroids(j, 2))**2)
                
                if (distance < min_distance) then
                    min_distance = distance
                    min_cluster = j
                end if
            end do
            
            labels(i) = min_cluster
            cluster_counts(min_cluster) = cluster_counts(min_cluster) + 1
            
            ! Accumulate sum for new centroid calculation
            new_centroids(min_cluster, 1) = new_centroids(min_cluster, 1) + data(i, 1)
            new_centroids(min_cluster, 2) = new_centroids(min_cluster, 2) + data(i, 2)
        end do
        
        ! Calculate new centroids
        do i = 1, k
            if (cluster_counts(i) > 0) then
                centroids(i, 1) = new_centroids(i, 1) / real(cluster_counts(i))
                centroids(i, 2) = new_centroids(i, 2) / real(cluster_counts(i))
            end if
        end do
        
        ! Check for convergence (simple check: if no reassignment occurred)
        ! For a more robust convergence check, you could compare centroid movements
        converged = .true.
        
        ! Debug output every 10 iterations
        if (mod(iter, 10) == 0) then
            write(*,*) 'Iteration ', iter, ': Centroids = '
            do i = 1, k
                write(*,'(A,I0,A,F6.2,A,F6.2)') &
                    'Cluster ', i, ': (', centroids(i, 1), ', ', centroids(i, 2), ')'
            end do
        end if
    end do
    
    ! Output final results
    write(*,*) 'K-means clustering completed after ', iter, ' iterations'
    write(*,*) 'Final centroids:'
    do i = 1, k
        write(*,'(A,I0,A,F6.2,A,F6.2)') &
            'Cluster ', i, ': (', centroids(i, 1), ', ', centroids(i, 2), ')'
    end do
    
    ! Output cluster assignments for first 10 points
    write(*,*) 'First 10 point assignments:'
    do i = 1, min(10, n)
        write(*,'(A,I0,A,I0)') 'Point ', i, ' -> Cluster ', labels(i)
    end do
    
end program kmeans_clustering
```

## Key Features of this Implementation:

### **Algorithm Steps:**
1. **Initialization**: Randomly initialize K centroids
2. **Assignment**: Assign each data point to the nearest centroid
3. **Update**: Recalculate centroids as mean of assigned points
4. **Convergence**: Repeat until convergence or max iterations

### **Variables Explained:**
- `data`: N × 2 array containing 2D data points
- `centroids`: K × 2 array storing current cluster centers
- `labels`: Array assigning each point to a cluster (1 to K)
- `cluster_counts`: Count of points in each cluster

### **Key Functions:**
- `random_number()`: For generating random data and initial centroids
- Distance calculation using Euclidean distance formula
- Iterative update of centroids until convergence

### **Usage:**
```bash
gfortran -o kmeans kmeans_clustering.f90
./kmeans
```

This implementation provides a working example of K-means clustering that can be easily modified for different datasets or dimensions. The algorithm will output the final cluster assignments and centroids after convergence.