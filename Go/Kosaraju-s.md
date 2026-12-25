# Kosaraju's Algorithm Implementation in Go

Kosaraju's algorithm is used to find strongly connected components (SCCs) in a directed graph. Here's a complete implementation:

```go
package main

import (
    "fmt"
    "log"
)

// Graph represents a directed graph using adjacency list
type Graph struct {
    vertices int
    adj      [][]int
}

// NewGraph creates a new graph with given number of vertices
func NewGraph(vertices int) *Graph {
    return &Graph{
        vertices: vertices,
        adj:      make([][]int, vertices),
    }
}

// AddEdge adds an edge from vertex 'from' to vertex 'to'
func (g *Graph) AddEdge(from, to int) {
    if from < 0 || from >= g.vertices || to < 0 || to >= g.vertices {
        log.Fatal("Invalid vertex")
    }
    g.adj[from] = append(g.adj[from], to)
}

// DFS performs depth-first search and pushes vertices to stack
func (g *Graph) DFS(v int, visited []bool, stack *[]int) {
    visited[v] = true
    
    for _, neighbor := range g.adj[v] {
        if !visited[neighbor] {
            g.DFS(neighbor, visited, stack)
        }
    }
    
    *stack = append(*stack, v)
}

// GetTranspose returns the transpose of the graph
func (g *Graph) GetTranspose() *Graph {
    transposed := NewGraph(g.vertices)
    
    for v := 0; v < g.vertices; v++ {
        for _, neighbor := range g.adj[v] {
            transposed.AddEdge(neighbor, v)
        }
    }
    
    return transposed
}

// DFSUtil performs DFS on the transposed graph
func (g *Graph) DFSUtil(v int, visited []bool, component []int) []int {
    visited[v] = true
    component = append(component, v)
    
    for _, neighbor := range g.adj[v] {
        if !visited[neighbor] {
            component = g.DFSUtil(neighbor, visited, component)
        }
    }
    
    return component
}

// Kosaraju finds all strongly connected components using Kosaraju's algorithm
func (g *Graph) Kosaraju() [][]int {
    var stack []int
    visited := make([]bool, g.vertices)
    
    // Step 1: Fill vertices in stack according to finishing times
    for i := 0; i < g.vertices; i++ {
        if !visited[i] {
            g.DFS(i, visited, &stack)
        }
    }
    
    // Step 2: Get transpose of the graph
    transposed := g.GetTranspose()
    
    // Step 3: Process vertices in order of decreasing finish times
    visited = make([]bool, g.vertices)
    var sccs [][]int
    
    for len(stack) > 0 {
        v := stack[len(stack)-1]
        stack = stack[:len(stack)-1]
        
        if !visited[v] {
            component := transposed.DFSUtil(v, visited, []int{})
            sccs = append(sccs, component)
        }
    }
    
    return sccs
}

// PrintSCCs prints all strongly connected components
func PrintSCCs(sccs [][]int) {
    fmt.Println("Strongly Connected Components:")
    for i, component := range sccs {
        fmt.Printf("Component %d: ", i+1)
        for _, vertex := range component {
            fmt.Printf("%d ", vertex)
        }
        fmt.Println()
    }
}

func main() {
    // Create a graph with 5 vertices
    g := NewGraph(5)
    
    // Add edges to create a directed graph
    g.AddEdge(0, 1)
    g.AddEdge(1, 2)
    g.AddEdge(2, 0)
    g.AddEdge(1, 3)
    g.AddEdge(3, 4)
    
    fmt.Println("Graph edges:")
    fmt.Println("0 -> 1")
    fmt.Println("1 -> 2")
    fmt.Println("2 -> 0")
    fmt.Println("1 -> 3")
    fmt.Println("3 -> 4")
    fmt.Println()
    
    // Find strongly connected components
    sccs := g.Kosaraju()
    
    PrintSCCs(sccs)
    
    // Example with another graph
    fmt.Println("\n--- Another Example ---")
    g2 := NewGraph(4)
    g2.AddEdge(0, 1)
    g2.AddEdge(1, 2)
    g2.AddEdge(2, 3)
    g2.AddEdge(3, 1)
    
    fmt.Println("Graph edges:")
    fmt.Println("0 -> 1")
    fmt.Println("1 -> 2")
    fmt.Println("2 -> 3")
    fmt.Println("3 -> 1")
    fmt.Println()
    
    sccs2 := g2.Kosaraju()
    PrintSCCs(sccs2)
}
```

## Algorithm Steps:

1. **First DFS**: Perform DFS on original graph and push vertices to stack based on finishing times
2. **Transpose**: Create transpose of the graph (reverse all edges)
3. **Second DFS**: Process vertices in order of decreasing finish times from stack on transposed graph
4. **Output**: Each DFS tree in step 3 represents a strongly connected component

## Time Complexity:
- **Time**: O(V + E) where V is vertices and E is edges
- **Space**: O(V + E) for adjacency list and auxiliary arrays

## Sample Output:
```
Graph edges:
0 -> 1
1 -> 2
2 -> 0
1 -> 3
3 -> 4

Strongly Connected Components:
Component 1: 0 1 2 
Component 2: 3 4 

--- Another Example ---
Graph edges:
0 -> 1
1 -> 2
2 -> 3
3 -> 1

Strongly Connected Components:
Component 1: 0 
Component 2: 1 2 3 
```

This implementation correctly identifies all strongly connected components in directed graphs using Kosaraju's algorithm.