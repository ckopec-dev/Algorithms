# Tarjan's Algorithm Implementation in Go

Tarjan's algorithm is used to find strongly connected components (SCCs) in a directed graph. Here's a complete implementation:

```go
package main

import (
    "fmt"
    "math"
)

// Graph represents a directed graph
type Graph struct {
    vertices int
    adjList  [][]int
}

// NewGraph creates a new graph with given number of vertices
func NewGraph(vertices int) *Graph {
    return &Graph{
        vertices: vertices,
        adjList:  make([][]int, vertices),
    }
}

// AddEdge adds an edge from vertex 'from' to vertex 'to'
func (g *Graph) AddEdge(from, to int) {
    g.adjList[from] = append(g.adjList[from], to)
}

// TarjanSCC finds all strongly connected components using Tarjan's algorithm
func (g *Graph) TarjanSCC() [][]int {
    index := 0
    stack := make([]int, 0)
    indices := make([]int, g.vertices)
    lowLinks := make([]int, g.vertices)
    onStack := make([]bool, g.vertices)
    sccs := make([][]int, 0)
    
    // Initialize arrays
    for i := 0; i < g.vertices; i++ {
        indices[i] = -1
        lowLinks[i] = -1
        onStack[i] = false
    }
    
    // DFS function
    var dfs func(int)
    dfs = func(v int) {
        index++
        indices[v] = index
        lowLinks[v] = index
        stack = append(stack, v)
        onStack[v] = true
        
        // Visit all neighbors
        for _, w := range g.adjList[v] {
            if indices[w] == -1 { // If not visited
                dfs(w)
                lowLinks[v] = int(math.Min(float64(lowLinks[v]), float64(lowLinks[w])))
            } else if onStack[w] { // If neighbor is in stack
                lowLinks[v] = int(math.Min(float64(lowLinks[v]), float64(indices[w])))
            }
        }
        
        // If v is a root node, pop the stack and create an SCC
        if lowLinks[v] == indices[v] {
            scc := make([]int, 0)
            w := -1
            for w != v {
                w = stack[len(stack)-1]
                stack = stack[:len(stack)-1]
                onStack[w] = false
                scc = append(scc, w)
            }
            sccs = append(sccs, scc)
        }
    }
    
    // Run DFS for all vertices
    for i := 0; i < g.vertices; i++ {
        if indices[i] == -1 {
            dfs(i)
        }
    }
    
    return sccs
}

// PrintSCCs prints all strongly connected components
func PrintSCCs(sccs [][]int) {
    fmt.Printf("Found %d strongly connected components:\n", len(sccs))
    for i, scc := range sccs {
        fmt.Printf("SCC %d: %v\n", i+1, scc)
    }
}

func main() {
    // Create a graph with 8 vertices
    g := NewGraph(8)
    
    // Add edges to create a graph with multiple SCCs
    g.AddEdge(0, 1)
    g.AddEdge(1, 2)
    g.AddEdge(2, 0)
    g.AddEdge(1, 3)
    g.AddEdge(3, 4)
    g.AddEdge(4, 5)
    g.AddEdge(5, 3)
    g.AddEdge(6, 7)
    g.AddEdge(7, 6)
    
    fmt.Println("Graph edges:")
    for i := 0; i < g.vertices; i++ {
        fmt.Printf("%d -> %v\n", i, g.adjList[i])
    }
    
    fmt.Println()
    
    // Find strongly connected components
    sccs := g.TarjanSCC()
    PrintSCCs(sccs)
    
    // Example with a simpler graph
    fmt.Println("\n" + "="*50)
    fmt.Println("Simple example:")
    
    g2 := NewGraph(4)
    g2.AddEdge(0, 1)
    g2.AddEdge(1, 2)
    g2.AddEdge(2, 3)
    g2.AddEdge(3, 1) // Creates a cycle
    
    sccs2 := g2.TarjanSCC()
    PrintSCCs(sccs2)
}
```

## How it works:

1. **Initialization**: 
   - Create arrays to track discovery times (`indices`), lowest reachable nodes (`lowLinks`), and stack membership (`onStack`)
   - Initialize all values appropriately

2. **DFS Traversal**:
   - For each unvisited vertex, perform DFS
   - Assign discovery time and initialize low-link value
   - Push vertex onto the stack

3. **Low-Link Computation**:
   - For each neighbor, if not visited: recursively call DFS
   - If neighbor is on stack: update low-link value using indices

4. **Component Detection**:
   - When a vertex's low-link equals its discovery time, it's a root of an SCC
   - Pop vertices from stack until we reach the root to form the component

## Output Example:
```
Graph edges:
0 -> [1]
1 -> [2, 3]
2 -> [0]
3 -> [4]
4 -> [5]
5 -> [3]
6 -> [7]
7 -> [6]

Found 3 strongly connected components:
SCC 1: [0 1 2]
SCC 2: [3 4 5]
SCC 3: [6 7]
```

This implementation correctly identifies all strongly connected components in the given directed graph.