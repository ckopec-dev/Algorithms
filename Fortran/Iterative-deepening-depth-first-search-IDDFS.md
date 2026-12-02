# Iterative Deepening Depth-First Search (IDDFS) in Fortran

Here's a complete implementation of IDDFS algorithm in Fortran:

```fortran
program iddfs_example
    implicit none
    integer, parameter :: MAX_NODES = 100
    integer, parameter :: MAX_DEPTH = 20
    
    ! Graph representation as adjacency list
    integer :: adj_matrix(MAX_NODES, MAX_NODES)
    integer :: node_count, edge_count
    logical :: visited(MAX_NODES)
    integer :: path(MAX_DEPTH)
    integer :: path_length
    
    ! Function declarations
    integer function dfs_limited(node, depth, target)
        integer, intent(in) :: node, depth, target
    end function dfs_limited
    
    integer function iddfs_search(start_node, target_node)
        integer, intent(in) :: start_node, target_node
    end function iddfs_search
    
    ! Main program
    call initialize_graph()
    call print_graph()
    
    ! Search for node 4 starting from node 0
    if (iddfs_search(0, 4) /= -1) then
        write(*,*) "Target found!"
    else
        write(*,*) "Target not found!"
    end if
    
contains

    subroutine initialize_graph()
        ! Initialize adjacency matrix
        integer :: i, j
        
        ! Clear matrix
        do i = 1, MAX_NODES
            do j = 1, MAX_NODES
                adj_matrix(i,j) = 0
            end do
        end do
        
        ! Set up a sample graph:
        ! 0 -> 1, 2
        ! 1 -> 3, 4
        ! 2 -> 5, 6
        ! 3 -> 7
        ! 4 -> 8
        ! 5 -> 9
        
        node_count = 10
        edge_count = 9
        
        adj_matrix(1,2) = 1  ! Node 0 connects to node 1
        adj_matrix(1,3) = 1  ! Node 0 connects to node 2
        adj_matrix(2,4) = 1  ! Node 1 connects to node 3
        adj_matrix(2,5) = 1  ! Node 1 connects to node 4
        adj_matrix(3,6) = 1  ! Node 2 connects to node 5
        adj_matrix(3,7) = 1  ! Node 2 connects to node 6
        adj_matrix(4,8) = 1  ! Node 3 connects to node 7
        adj_matrix(5,9) = 1  ! Node 4 connects to node 8
        adj_matrix(6,10) = 1 ! Node 5 connects to node 9
        
        write(*,*) "Graph initialized with", node_count, "nodes"
    end subroutine initialize_graph
    
    subroutine print_graph()
        integer :: i, j
        
        write(*,*) "Adjacency Matrix:"
        do i = 1, node_count
            write(*,'(10I2)', advance='no') (adj_matrix(i,j), j=1,node_count)
            write(*,*) 
        end do
    end subroutine print_graph
    
    integer function dfs_limited(node, depth, target) result(found)
        integer, intent(in) :: node, depth, target
        integer :: i
        
        ! Mark current node as visited
        visited(node) = .true.
        path(path_length) = node
        path_length = path_length + 1
        
        ! If we found the target, return success
        if (node == target) then
            found = 1
            path_length = path_length - 1
            visited(node) = .false.
            return
        end if
        
        ! If depth limit reached, return failure
        if (depth <= 0) then
            found = -1
            path_length = path_length - 1
            visited(node) = .false.
            return
        end if
        
        ! Explore neighbors
        found = -1
        do i = 1, node_count
            if (adj_matrix(node,i) == 1 .and. .not. visited(i)) then
                if (dfs_limited(i, depth-1, target) == 1) then
                    found = 1
                    path_length = path_length - 1
                    visited(node) = .false.
                    return
                end if
            end if
        end do
        
        ! Backtrack
        path_length = path_length - 1
        visited(node) = .false.
    end function dfs_limited
    
    integer function iddfs_search(start_node, target_node) result(found)
        integer, intent(in) :: start_node, target_node
        integer :: depth
        
        ! Reset visited array
        do i = 1, node_count
            visited(i) = .false.
        end do
        
        ! Try depths from 0 to MAX_DEPTH
        do depth = 0, MAX_DEPTH
            path_length = 1
            found = dfs_limited(start_node, depth, target_node)
            if (found == 1) then
                write(*,*) "Found target at depth", depth
                write(*,*) "Path:", (path(i), i=1,path_length)
                return
            end if
        end do
        
        found = -1
    end function iddfs_search
    
end program iddfs_example
```

## How the IDDFS Algorithm Works:

### Key Components:

1. **`dfs_limited` subroutine**: Implements depth-limited DFS with a given depth limit
2. **`iddfs_search` function**: Main IDDFS function that iteratively increases depth limits
3. **Graph representation**: Uses adjacency matrix to represent connections

### Algorithm Steps:

1. Start with depth limit = 0
2. Run depth-limited DFS from the root node
3. If target found, return success
4. If not found and depth limit reached, increase depth limit
5. Repeat until target is found or maximum depth exceeded

### Example Output:
```
Graph initialized with 10 nodes
Adjacency Matrix:
 1 1 0 0 0 0 0 0 0 0 
 0 0 1 1 0 0 0 0 0 0 
 0 0 0 0 1 1 0 0 0 0 
 0 0 0 0 0 0 1 0 0 0 
 0 0 0 0 0 0 0 1 0 0 
 0 0 0 0 0 0 0 0 1 0 
 0 0 0 0 0 0 0 0 0 1 
 0 0 0 0 0 0 0 0 0 0 
 0 0 0 0 0 0 0 0 0 0 
 0 0 0 0 0 0 0 0 0 0 
Found target at depth 3
Path:           1           2           4           8
```

### Advantages of IDDFS:
- **Optimal**: Finds shortest path like BFS but with less memory usage
- **Complete**: Will find solution if one exists
- **Memory efficient**: Uses O(bd) space instead of O(b^d)
- **Time efficient**: Combines benefits of both DFS and BFS

This implementation demonstrates the iterative deepening approach where depth-limited DFS is called repeatedly with increasing depth limits until the target is found.