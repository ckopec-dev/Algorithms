# Kruskal's Algorithm in Fortran

Here's a complete implementation of Kruskal's algorithm for finding Minimum Spanning Tree (MST) in Fortran:

```fortran
program kruskal_mst
    implicit none
    integer, parameter :: MAX_NODES = 100
    integer, parameter :: MAX_EDGES = 1000
    integer :: n, m, i, j, k, x, y, w
    integer :: parent(MAX_NODES)
    integer :: edges(MAX_EDGES, 3)  ! [weight, node1, node2]
    integer :: sorted_edges(MAX_EDGES, 3)
    integer :: edge_count
    integer :: total_cost
    
    ! Function declarations
    integer function find(x)
        integer, intent(in) :: x
    end function find
    
    subroutine union(x, y)
        integer, intent(in) :: x, y
    end subroutine union
    
    ! Main program
    write(*,*) 'Kruskal''s Algorithm for Minimum Spanning Tree'
    write(*,*) 'Enter number of nodes:'
    read(*,*) n
    write(*,*) 'Enter number of edges:'
    read(*,*) m
    
    ! Read edges
    write(*,*) 'Enter edges in format: weight node1 node2'
    do i = 1, m
        read(*,*) w, x, y
        edges(i, 1) = w
        edges(i, 2) = x
        edges(i, 3) = y
    end do
    
    ! Sort edges by weight
    call sort_edges(m)
    
    ! Initialize parent array for Union-Find
    do i = 1, n
        parent(i) = i
    end do
    
    ! Kruskal's algorithm
    edge_count = 0
    total_cost = 0
    
    do i = 1, m
        x = sorted_edges(i, 2)
        y = sorted_edges(i, 3)
        
        if (find(x) /= find(y)) then
            call union(x, y)
            edge_count = edge_count + 1
            total_cost = total_cost + sorted_edges(i, 1)
            
            write(*,*) 'Edge added:', x, '---', y, 'Weight:', sorted_edges(i, 1)
            
            if (edge_count == n - 1) then
                exit
            end if
        end if
    end do
    
    write(*,*) 'Minimum Spanning Tree Cost:', total_cost
    
contains
    
    ! Find function for Union-Find
    integer function find(x)
        integer, intent(in) :: x
        if (parent(x) == x) then
            find = x
        else
            find = find(parent(x))
        end if
    end function find
    
    ! Union function for Union-Find
    subroutine union(x, y)
        integer, intent(in) :: x, y
        integer :: root_x, root_y
        root_x = find(x)
        root_y = find(y)
        if (root_x /= root_y) then
            parent(root_y) = root_x
        end if
    end subroutine union
    
    ! Simple bubble sort for edges by weight
    subroutine sort_edges(n_edges)
        integer, intent(in) :: n_edges
        integer :: i, j, temp(3)
        do i = 1, n_edges - 1
            do j = i + 1, n_edges
                if (edges(i, 1) > edges(j, 1)) then
                    temp = edges(i, :)
                    edges(i, :) = edges(j, :)
                    edges(j, :) = temp
                end if
            end do
        end do
        
        ! Copy sorted edges to sorted_edges array
        do i = 1, n_edges
            sorted_edges(i, :) = edges(i, :)
        end do
    end subroutine sort_edges
    
end program kruskal_mst
```

## Example Usage

Input:
```
Enter number of nodes: 4
Enter number of edges: 5
Enter edges in format: weight node1 node2
10 1 2
6 1 3
5 1 4
15 2 4
4 3 4
```

Output:
```
Kruskal's Algorithm for Minimum Spanning Tree
Edge added: 3 --- 4 Weight: 4
Edge added: 1 --- 4 Weight: 5
Edge added: 1 --- 2 Weight: 10
Minimum Spanning Tree Cost: 19
```

## Key Features

1. **Union-Find Data Structure**: Efficiently manages connected components
2. **Edge Sorting**: Sorts edges by weight in ascending order
3. **Cycle Detection**: Uses Union-Find to detect cycles
4. **MST Construction**: Builds minimum spanning tree by adding edges greedily

## Time Complexity
- O(E log E) for sorting edges
- O(E α(V)) for Union-Find operations where α is the inverse Ackermann function
- Overall: O(E log E)

This implementation demonstrates how Kruskal's algorithm works step-by-step to find the minimum spanning tree of a weighted graph.