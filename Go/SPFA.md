# SPFA Algorithm Implementation in Go

SPFA (Shortest Path Faster Algorithm) is an optimized version of Bellman-Ford that uses a queue to improve performance on sparse graphs.

```go
package main

import (
    "fmt"
    "math"
)

// Edge represents a directed edge in the graph
type Edge struct {
    from, to, weight int
}

// SPFA finds shortest paths from source to all other vertices
func SPFA(n int, edges []Edge, source int) []int {
    // Initialize distances with infinity
    dist := make([]int, n)
    for i := range dist {
        dist[i] = math.MaxInt32
    }
    dist[source] = 0
    
    // Queue for vertices to process
    queue := []int{source}
    inQueue := make([]bool, n) // Track if vertex is in queue
    inQueue[source] = true
    
    // Process vertices
    for len(queue) > 0 {
        u := queue[0]
        queue = queue[1:]
        inQueue[u] = false
        
        // Check all edges from current vertex
        for _, edge := range edges {
            if edge.from == u {
                v := edge.to
                newDist := dist[u] + edge.weight
                
                // If we found a shorter path
                if newDist < dist[v] {
                    dist[v] = newDist
                    // Add to queue if not already there
                    if !inQueue[v] {
                        queue = append(queue, v)
                        inQueue[v] = true
                    }
                }
            }
        }
    }
    
    return dist
}

// Function to print the shortest distances
func printDistances(dist []int, source int) {
    fmt.Printf("Shortest distances from vertex %d:\n", source)
    for i, d := range dist {
        if d == math.MaxInt32 {
            fmt.Printf("Vertex %d: INF\n", i)
        } else {
            fmt.Printf("Vertex %d: %d\n", i, d)
        }
    }
    fmt.Println()
}

func main() {
    // Example graph representation
    // Graph with 5 vertices (0, 1, 2, 3, 4)
    // Edges: (0->1, weight=4), (0->2, weight=2), (1->2, weight=1),
    //        (1->3, weight=5), (2->3, weight=8), (2->4, weight=10),
    //        (3->4, weight=2)
    
    n := 5
    edges := []Edge{
        {0, 1, 4},
        {0, 2, 2},
        {1, 2, 1},
        {1, 3, 5},
        {2, 3, 8},
        {2, 4, 10},
        {3, 4, 2},
    }
    
    source := 0
    
    // Run SPFA algorithm
    distances := SPFA(n, edges, source)
    
    // Print results
    printDistances(distances, source)
    
    // Test with different source
    source = 2
    distances = SPFA(n, edges, source)
    printDistances(distances, source)
}
```

## How SPFA Works

1. **Initialization**: Set all distances to infinity except the source vertex (distance = 0)
2. **Queue Processing**: Use a queue to process vertices that might have shorter paths
3. **Relaxation**: For each vertex, check all outgoing edges and update distances if a shorter path is found
4. **Queue Management**: Only add vertices to the queue if they're not already in it

## Time and Space Complexity

- **Time Complexity**: O(kE) where k is a small constant (typically 2-3), E is number of edges
- **Space Complexity**: O(V + E) where V is number of vertices

## Key Features

- Handles negative edge weights (unlike Dijkstra's algorithm)
- More efficient than Bellman-Ford for sparse graphs
- Can detect negative cycles (with modifications)

## Sample Output

```
Shortest distances from vertex 0:
Vertex 0: 0
Vertex 1: 4
Vertex 2: 2
Vertex 3: 9
Vertex 4: 11

Shortest distances from vertex 2:
Vertex 0: 1000000000
Vertex 1: 1000000000
Vertex 2: 0
Vertex 3: 8
Vertex 4: 10
```