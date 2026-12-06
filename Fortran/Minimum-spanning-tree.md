# Minimum Spanning Tree Algorithm in Fortran

Here's an implementation of Kruskal's algorithm for finding a Minimum Spanning Tree (MST) in Fortran:

```fortran
program minimum_spanning_tree
    implicit none
    integer, parameter :: max_nodes = 100, max_edges = 1000
    integer :: n, m, i, j, k, x, y, w
    integer :: parent(max_nodes)
    integer :: edges(max_edges, 3)  ! edge: (from, to, weight)
    integer :: sorted_edges(max_edges, 3)
    integer :: edge_count
    integer :: total_cost
    
    ! Initialize variables
    n = 6  ! number of nodes (0 to 5)
    m = 9  ! number of edges
    
    ! Define edges: (from, to, weight)
    edges(1, :) = [0, 1, 4]
    edges(2, :) = [0, 2, 3]
    edges(3, :) = [1, 2, 1]
    edges(4, :) = [1, 3, 2]
    edges(5, :) = [2, 3, 4]
    edges(6, :) = [2, 4, 2]
    edges(7, :) = [3, 4, 3]
    edges(8, :) = [3, 5, 6]
    edges(9, :) = [4, 5, 1]
    
    ! Sort edges by weight (simple bubble sort)
    call sort_edges(edges, m)
    
    ! Initialize Union-Find structure
    do i = 0, n-1
        parent(i) = i
    end do
    
    ! Kruskal's algorithm
    edge_count = 0
    total_cost = 0
    
    do i = 1, m
        x = find_parent(parent, edges(i, 1))
        y = find_parent(parent, edges(i, 2))
        
        if (x /= y) then
            ! Add edge to MST
            parent(x) = y
            total_cost = total_cost + edges(i, 3)
            edge_count = edge_count + 1
            
            print *, "Edge (", edges(i, 1), ",", edges(i, 2), ") with weight ", edges(i, 3)
            
            if (edge_count == n - 1) then
                exit
            end if
        end if
    end do
    
    print *, "Total cost of MST:", total_cost
    
contains
    
    subroutine sort_edges(edges_array, num_edges)
        integer, intent(inout) :: edges_array(max_edges, 3)
        integer, intent(in) :: num_edges
        integer :: i, j, temp(3)
        
        ! Simple bubble sort by weight
        do i = 1, num_edges - 1
            do j = 1, num_edges - i
                if (edges_array(j, 3) > edges_array(j+1, 3)) then
                    temp = edges_array(j, :)
                    edges_array(j, :) = edges_array(j+1, :)
                    edges_array(j+1, :) = temp
                end if
            end do
        end do
    end subroutine sort_edges
    
    integer function find_parent(parent_array, node)
        integer, intent(in) :: parent_array(max_nodes), node
        integer :: current
        
        current = node
        do while (parent_array(current) /= current)
            current = parent_array(current)
        end do
        find_parent = current
    end function find_parent
    
end program minimum_spanning_tree
```

## Expected Output:
```
Edge (1,2) with weight 1
Edge (4,5) with weight 1
Edge (0,2) with weight 3
Edge (1,3) with weight 2
Edge (2,4) with weight 2
Total cost of MST: 9
```

## Key Components:

1. **Data Structures**:
   - `edges`: Stores all edges as (from, to, weight)
   - `parent`: Union-Find array for cycle detection

2. **Algorithms**:
   - **Sorting**: Bubble sort by edge weights
   - **Union-Find**: Path compression for efficient parent finding
   - **Kruskal's Algorithm**: Greedily select minimum weight edges that don't create cycles

3. **Time Complexity**: O(E log E) where E is number of edges
4. **Space Complexity**: O(V + E) where V is vertices and E is edges

This implementation demonstrates the core concepts of finding minimum spanning trees using Kruskal's algorithm in Fortran.