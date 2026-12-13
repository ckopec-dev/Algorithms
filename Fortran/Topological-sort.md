# Topological Sort Algorithm in Fortran

Here's an implementation of topological sort using Kahn's algorithm in Fortran:

```fortran
program topological_sort
    implicit none
    integer, parameter :: MAX_NODES = 100
    integer :: n, m, i, j, k, node
    integer :: in_degree(MAX_NODES)
    integer :: adj_matrix(MAX_NODES, MAX_NODES)
    integer :: queue(MAX_NODES)
    integer :: front, rear
    integer :: result(MAX_NODES)
    integer :: result_count
    
    ! Initialize arrays
    in_degree = 0
    adj_matrix = 0
    queue = 0
    front = 0
    rear = 0
    result_count = 0
    
    ! Read number of nodes and edges
    print *, 'Enter number of nodes and edges:'
    read *, n, m
    
    ! Initialize adjacency matrix and in-degrees
    do i = 1, n
        do j = 1, n
            adj_matrix(i,j) = 0
        end do
        in_degree(i) = 0
    end do
    
    ! Read edges and build adjacency matrix
    print *, 'Enter edges (from to):'
    do i = 1, m
        read *, j, k
        adj_matrix(j,k) = 1
        in_degree(k) = in_degree(k) + 1
    end do
    
    ! Find nodes with zero in-degree and add to queue
    do i = 1, n
        if (in_degree(i) == 0) then
            rear = rear + 1
            queue(rear) = i
        end if
    end do
    
    ! Process nodes in topological order
    result_count = 0
    do while (front < rear)
        front = front + 1
        node = queue(front)
        result_count = result_count + 1
        result(result_count) = node
        
        ! Remove edges from current node and update in-degrees
        do i = 1, n
            if (adj_matrix(node,i) == 1) then
                adj_matrix(node,i) = 0
                in_degree(i) = in_degree(i) - 1
                
                ! If in-degree becomes zero, add to queue
                if (in_degree(i) == 0) then
                    rear = rear + 1
                    queue(rear) = i
                end if
            end if
        end do
    end do
    
    ! Check for cycles
    if (result_count /= n) then
        print *, 'Cycle detected - topological sort not possible'
    else
        print *, 'Topological order:'
        do i = 1, result_count
            print *, result(i)
        end do
    end if
    
end program topological_sort
```

## Example Usage

For a graph with 6 nodes and edges: 1→2, 1→3, 2→4, 3→4, 4→5, 4→6:

```
Enter number of nodes and edges:
6 6
Enter edges (from to):
1 2
1 3
2 4
3 4
4 5
4 6
```

## Output

```
Topological order:
1
2
3
4
5
6
```

## Algorithm Explanation

This implementation uses **Kahn's algorithm** for topological sorting:

1. **Initialize**: Calculate in-degrees for all nodes
2. **Queue**: Add all nodes with in-degree 0 to a queue
3. **Process**: Remove nodes from queue, add to result, and reduce in-degrees of neighbors
4. **Repeat**: Continue until queue is empty
5. **Cycle Detection**: If not all nodes are processed, there's a cycle

## Time Complexity
- **Time**: O(V + E) where V is vertices and E is edges
- **Space**: O(V²) for adjacency matrix

## Key Features
- Handles directed acyclic graphs (DAGs)
- Detects cycles in the graph
- Outputs nodes in topological order
- Uses array-based queue implementation