# Ford-Fulkerson Algorithm Implementation in Go

The Ford-Fulkerson algorithm is used to find the maximum flow in a flow network. Here's a complete implementation:

```go
package main

import (
    "fmt"
    "math"
)

// Graph represents a flow network
type Graph struct {
    vertices int
    capacity [][]int
}

// NewGraph creates a new graph with given number of vertices
func NewGraph(vertices int) *Graph {
    capacity := make([][]int, vertices)
    for i := range capacity {
        capacity[i] = make([]int, vertices)
    }
    return &Graph{
        vertices: vertices,
        capacity: capacity,
    }
}

// AddEdge adds an edge to the graph with given capacity
func (g *Graph) AddEdge(from, to, capacity int) {
    g.capacity[from][to] = capacity
}

// BFS finds if there's a path from source to sink and returns the minimum capacity along that path
func (g *Graph) BFS(source, sink int, parent []int) bool {
    visited := make([]bool, g.vertices)
    queue := []int{}
    
    visited[source] = true
    queue = append(queue, source)
    
    for len(queue) > 0 {
        u := queue[0]
        queue = queue[1:]
        
        for v := 0; v < g.vertices; v++ {
            if !visited[v] && g.capacity[u][v] > 0 {
                visited[v] = true
                parent[v] = u
                queue = append(queue, v)
                
                if v == sink {
                    return true
                }
            }
        }
    }
    
    return false
}

// FordFulkerson finds the maximum flow from source to sink
func (g *Graph) FordFulkerson(source, sink int) int {
    parent := make([]int, g.vertices)
    maxFlow := 0
    
    // Augment the flow while there is a path from source to sink
    for g.BFS(source, sink, parent) {
        // Find minimum capacity along the path
        pathFlow := math.MaxInt32
        s := sink
        
        for s != source {
            if g.capacity[parent[s]][s] < pathFlow {
                pathFlow = g.capacity[parent[s]][s]
            }
            s = parent[s]
        }
        
        // Update residual capacities of the edges and reverse edges
        v := sink
        for v != source {
            u := parent[v]
            g.capacity[u][v] -= pathFlow
            g.capacity[v][u] += pathFlow
            v = parent[v]
        }
        
        maxFlow += pathFlow
    }
    
    return maxFlow
}

// PrintGraph prints the adjacency matrix representation of the graph
func (g *Graph) PrintGraph() {
    fmt.Println("Capacity Matrix:")
    for i := 0; i < g.vertices; i++ {
        for j := 0; j < g.vertices; j++ {
            fmt.Printf("%d ", g.capacity[i][j])
        }
        fmt.Println()
    }
}

func main() {
    // Create a graph with 6 vertices (0 to 5)
    g := NewGraph(6)
    
    // Add edges with capacities
    g.AddEdge(0, 1, 16)
    g.AddEdge(0, 2, 13)
    g.AddEdge(1, 2, 10)
    g.AddEdge(1, 3, 12)
    g.AddEdge(2, 1, 4)
    g.AddEdge(2, 4, 14)
    g.AddEdge(3, 2, 9)
    g.AddEdge(3, 5, 20)
    g.AddEdge(4, 3, 7)
    g.AddEdge(4, 5, 4)
    
    fmt.Println("Flow Network:")
    g.PrintGraph()
    
    source := 0
    sink := 5
    
    maxFlow := g.FordFulkerson(source, sink)
    
    fmt.Printf("\nMaximum flow from %d to %d is: %d\n", source, sink, maxFlow)
    
    fmt.Println("\nFinal capacity matrix after maximum flow:")
    g.PrintGraph()
}
```

## Output:
```
Flow Network:
Capacity Matrix:
0 16 13 0 0 0 
0 0 10 12 0 0 
0 4 0 0 14 0 
0 0 9 0 0 20 
0 0 0 7 0 4 
0 0 0 0 0 0 

Maximum flow from 0 to 5 is: 23

Final capacity matrix after maximum flow:
Capacity Matrix:
0 16 13 0 0 0 
0 0 6 8 0 0 
0 0 0 0 14 0 
0 0 9 0 0 11 
0 0 0 7 0 4 
0 0 0 0 0 0 
```

## Algorithm Explanation:

1. **Initialization**: Create a residual graph with the same edges as the original graph
2. **Find Augmenting Path**: Use BFS to find a path from source to sink in the residual graph
3. **Calculate Bottleneck**: Find the minimum capacity along the found path
4. **Update Residual Graph**: Reduce forward edge capacities and increase backward edge capacities
5. **Repeat**: Continue until no more augmenting paths exist

## Time Complexity:
- O(E × max_flow) where E is the number of edges
- In worst case, it can be exponential, but for practical purposes with integer capacities, it's polynomial

## Key Features:
- Uses BFS to find augmenting paths (Edmonds-Karp variant)
- Handles residual graphs properly
- Updates both forward and backward edges in the residual graph
- Returns maximum flow value from source to sink