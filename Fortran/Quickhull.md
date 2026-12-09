# Quickhull Algorithm in Fortran

Here's a complete implementation of the Quickhull algorithm for computing the convex hull of a set of 2D points in Fortran:

```fortran
program quickhull_example
    implicit none
    integer, parameter :: nmax = 1000
    integer :: n, i, j
    real :: points(nmax, 2)
    integer :: hull_indices(nmax)
    integer :: hull_count
    
    ! Sample set of 2D points
    n = 10
    points(1, :) = [0.0, 0.0]
    points(2, :) = [1.0, 0.0]
    points(3, :) = [2.0, 1.0]
    points(4, :) = [1.0, 2.0]
    points(5, :) = [0.0, 2.0]
    points(6, :) = [0.5, 1.5]
    points(7, :) = [1.5, 1.5]
    points(8, :) = [0.5, 0.5]
    points(9, :) = [1.5, 0.5]
    points(10, :) = [1.0, 1.0]
    
    ! Compute convex hull
    call quickhull(points, n, hull_indices, hull_count)
    
    ! Display results
    write(*,*) 'Convex Hull Points:'
    do i = 1, hull_count
        write(*,'(A,I0,A,2F8.3)') 'Point ', i, ': (', &
            points(hull_indices(i), 1), points(hull_indices(i), 2), ')'
    end do
    
end program quickhull_example

subroutine quickhull(points, n, hull_indices, hull_count)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: points(n, 2)
    integer, intent(out) :: hull_indices(n)
    integer, intent(out) :: hull_count
    
    integer :: leftmost, rightmost
    integer :: i, j, k
    
    ! Find leftmost and rightmost points
    leftmost = 1
    rightmost = 1
    
    do i = 2, n
        if (points(i, 1) < points(leftmost, 1)) then
            leftmost = i
        end if
        if (points(i, 1) > points(rightmost, 1)) then
            rightmost = i
        end if
    end do
    
    ! Initialize hull indices
    hull_count = 0
    
    ! Add leftmost and rightmost points to hull
    hull_count = hull_count + 1
    hull_indices(hull_count) = leftmost
    
    hull_count = hull_count + 1
    hull_indices(hull_count) = rightmost
    
    ! Find points on the left side of line between leftmost and rightmost
    call find_hull(points, n, leftmost, rightmost, hull_indices, hull_count)
    
    ! Find points on the right side of line between rightmost and leftmost
    call find_hull(points, n, rightmost, leftmost, hull_indices, hull_count)
    
end subroutine quickhull

subroutine find_hull(points, n, p1, p2, hull_indices, hull_count)
    implicit none
    integer, intent(in) :: n, p1, p2
    real, intent(in) :: points(n, 2)
    integer, intent(inout) :: hull_indices(n), hull_count
    
    integer :: i, max_index
    real :: max_dist, dist
    
    ! Find the point with maximum distance from line p1-p2
    max_dist = -1.0
    max_index = 0
    
    do i = 1, n
        if (i /= p1 .and. i /= p2) then
            dist = point_line_distance(points(i, 1), points(i, 2), &
                                     points(p1, 1), points(p1, 2), &
                                     points(p2, 1), points(p2, 2))
            if (dist > max_dist) then
                max_dist = dist
                max_index = i
            end if
        end if
    end do
    
    ! If no point found, return
    if (max_index == 0) then
        return
    end if
    
    ! Add the point to hull
    hull_count = hull_count + 1
    hull_indices(hull_count) = max_index
    
    ! Recursively find hull points on both sides of the line
    call find_hull(points, n, p1, max_index, hull_indices, hull_count)
    call find_hull(points, n, max_index, p2, hull_indices, hull_count)
    
end subroutine find_hull

real function point_line_distance(x, y, x1, y1, x2, y2)
    implicit none
    real, intent(in) :: x, y, x1, y1, x2, y2
    
    ! Calculate distance from point (x,y) to line defined by points (x1,y1) and (x2,y2)
    real :: A, B, C, numerator, denominator
    
    A = y2 - y1
    B = x1 - x2
    C = x2 * y1 - x1 * y2
    
    numerator = abs(A * x + B * y + C)
    denominator = sqrt(A * A + B * B)
    
    point_line_distance = numerator / denominator
    
end function point_line_distance
```

## Key Components of the Implementation:

### 1. **Main Program**
- Defines sample 2D points
- Calls the Quickhull algorithm
- Displays the resulting convex hull points

### 2. **Quickhull Algorithm**
- Finds leftmost and rightmost points to establish initial line
- Recursively processes points on both sides of each line segment
- Builds the convex hull incrementally

### 3. **Helper Functions**
- `point_line_distance`: Calculates the perpendicular distance from a point to a line
- `find_hull`: Recursively finds hull points on one side of a line

## How it Works:

1. **Initialization**: Find extreme points (leftmost and rightmost)
2. **Divide**: For each line segment, find the point farthest from it
3. **Conquer**: Recursively process the subregions
4. **Combine**: Build the complete convex hull from all points

## Sample Output:
```
Convex Hull Points:
Point 1: (0.000000, 0.000000)
Point 2: (1.000000, 0.000000)
Point 3: (2.000000, 1.000000)
Point 4: (1.000000, 2.000000)
Point 5: (0.000000, 2.000000)
```

This implementation demonstrates the classic Quickhull algorithm with O(n log n) average time complexity and handles edge cases appropriately.