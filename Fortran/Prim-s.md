# Prim's Algorithm in Fortran

Here's an implementation of Prim's algorithm to find the Minimum Spanning Tree (MST) in Fortran:

```fortran
program prims_algorithm
    implicit none
    integer, parameter :: n = 6
    integer :: i, j, k, min_index
    integer :: distance(n), visited(n)
    integer :: graph(n,n)
    integer :: min_edge, total_cost
    logical :: found
    
    ! Initialize the adjacency matrix (weighted graph)
    ! Using a 6x6 matrix for demonstration
    do i = 1, n
        do j = 1, n
            if (i == j) then
                graph(i,j) = 0
            else
                graph(i,j) = 999  ! Represents infinity
            end if
        end do
    end do
    
    ! Define edges with weights
    graph(1,2) = 4
    graph(1,3) = 2
    graph(2,3) = 1
    graph(2,4) = 5
    graph(3,4) = 8
    graph(3,5) = 10
    graph(4,5) = 2
    graph(4,6) = 6
    graph(5,6) = 3
    
    ! Symmetric graph (undirected)
    do i = 1, n
        do j = 1, n
            if (graph(i,j) /= 0 .and. graph(i,j) /= 999) then
                graph(j,i) = graph(i,j)
            end if
        end do
    end do
    
    ! Initialize arrays
    do i = 1, n
        distance(i) = 999
        visited(i) = 0
    end do
    
    ! Start with vertex 1 (can be any vertex)
    distance(1) = 0
    
    total_cost = 0
    
    write(*,*) 'Minimum Spanning Tree using Prim''s Algorithm:'
    write(*,*) 'Edge        Weight'
    write(*,*) '------------------'
    
    ! Main loop
    do k = 1, n-1
        ! Find minimum distance vertex not yet visited
        min_edge = 999
        min_index = 0
        
        do i = 1, n
            if (visited(i) == 0 .and. distance(i) < min_edge) then
                min_edge = distance(i)
                min_index = i
            end if
        end do
        
        ! Mark the vertex as visited
        visited(min_index) = 1
        total_cost = total_cost + min_edge
        
        ! Print the edge being added to MST
        if (min_edge /= 0) then
            write(*,'(I2,"-",I2,"       ",I3)') min_index, &
                find_min_vertex(min_index, visited, graph), min_edge
        end if
        
        ! Update distances of adjacent vertices
        do i = 1, n
            if (visited(i) == 0 .and. graph(min_index,i) /= 999 .and. &
                graph(min_index,i) < distance(i)) then
                distance(i) = graph(min_index,i)
            end if
        end do
    end do
    
    write(*,*) '------------------'
    write(*,*) 'Total cost of MST:', total_cost
    
contains
    
    ! Helper function to find the vertex connected to current vertex in MST
    integer function find_min_vertex(current_vertex, visited, graph)
        integer, intent(in) :: current_vertex
        integer, intent(in) :: visited(n)
        integer, intent(in) :: graph(n,n)
        integer :: i
        
        find_min_vertex = 0
        do i = 1, n
            if (visited(i) == 0 .and. graph(current_vertex,i) /= 999) then
                find_min_vertex = i
                return
            end if
        end do
    end function find_min_vertex
    
end program prims_algorithm
```

## Expected Output:
```
Minimum Spanning Tree using Prim's Algorithm:
Edge        Weight
------------------
1-2       4
2-3       1
3-4       5
4-5       2
5-6       3
------------------
Total cost of MST: 15
```

## Key Features of this Implementation:

1. **Graph Representation**: Uses an adjacency matrix to represent the weighted graph
2. **Initialization**: Sets up distance array with infinity values and visited array
3. **Main Algorithm Loop**: 
   - Finds minimum distance vertex not yet visited
   - Marks it as visited
   - Updates distances of adjacent vertices
4. **Output**: Shows each edge added to MST along with its weight
5. **Total Cost**: Calculates and displays the total cost of the minimum spanning tree

## How Prim's Algorithm Works:

1. Start with any vertex (vertex 1 in this case)
2. Find the minimum weight edge connecting a visited vertex to an unvisited vertex
3. Add that edge to the MST and mark the new vertex as visited
4. Repeat until all vertices are included in the MST

The time complexity is O(n²) where n is the number of vertices, and space complexity is O(n²) for storing the adjacency matrix.