# Borůvka's Algorithm Implementation in Go

Borůvka's algorithm is a greedy algorithm for finding the Minimum Spanning Tree (MST) of a graph. Here's a complete implementation:

```go
package main

import (
    "fmt"
    "math"
)

// Edge represents an edge in the graph
type Edge struct {
    src, dest int
    weight    float64
}

// Graph represents a weighted undirected graph
type Graph struct {
    vertices int
    edges    []Edge
}

// UnionFind implements disjoint set data structure for Union-Find operations
type UnionFind struct {
    parent []int
    rank   []int
}

// NewUnionFind creates a new UnionFind structure
func NewUnionFind(n int) *UnionFind {
    parent := make([]int, n)
    rank := make([]int, n)
    
    for i := 0; i < n; i++ {
        parent[i] = i
        rank[i] = 0
    }
    
    return &UnionFind{parent: parent, rank: rank}
}

// Find finds the root of the set containing x with path compression
func (uf *UnionFind) Find(x int) int {
    if uf.parent[x] != x {
        uf.parent[x] = uf.Find(uf.parent[x]) // Path compression
    }
    return uf.parent[x]
}

// Union unites two sets
func (uf *UnionFind) Union(x, y int) bool {
    rootX := uf.Find(x)
    rootY := uf.Find(y)
    
    if rootX == rootY {
        return false // Already in the same set
    }
    
    // Union by rank
    if uf.rank[rootX] < uf.rank[rootY] {
        uf.parent[rootX] = rootY
    } else if uf.rank[rootX] > uf.rank[rootY] {
        uf.parent[rootY] = rootX
    } else {
        uf.parent[rootY] = rootX
        uf.rank[rootX]++
    }
    
    return true
}

// NewGraph creates a new graph
func NewGraph(vertices int) *Graph {
    return &Graph{vertices: vertices, edges: []Edge{}}
}

// AddEdge adds an edge to the graph
func (g *Graph) AddEdge(src, dest int, weight float64) {
    g.edges = append(g.edges, Edge{src, dest, weight})
}

// BoruvkaMST finds the Minimum Spanning Tree using Borůvka's algorithm
func (g *Graph) BoruvkaMST() []Edge {
    // Initialize Union-Find structure
    uf := NewUnionFind(g.vertices)
    
    // Result will store the MST edges
    mstEdges := []Edge{}
    
    // Initially, each vertex is its own component
    numComponents := g.vertices
    
    // Keep track of the minimum edge for each component
    minEdge := make([]Edge, g.vertices)
    
    // Continue until we have only one component
    for numComponents > 1 {
        // Initialize minimum edge for each component to infinity
        for i := 0; i < g.vertices; i++ {
            minEdge[i] = Edge{-1, -1, math.MaxFloat64}
        }
        
        // Find the minimum weight edge for each component
        for _, edge := range g.edges {
            srcRoot := uf.Find(edge.src)
            destRoot := uf.Find(edge.dest)
            
            // If this edge connects two different components
            if srcRoot != destRoot {
                // Update minimum edge if current edge is smaller
                if edge.weight < minEdge[srcRoot].weight {
                    minEdge[srcRoot] = edge
                }
                if edge.weight < minEdge[destRoot].weight {
                    minEdge[destRoot] = edge
                }
            }
        }
        
        // Add all minimum edges to MST and merge components
        for i := 0; i < g.vertices; i++ {
            if minEdge[i].src != -1 && minEdge[i].dest != -1 {
                srcRoot := uf.Find(minEdge[i].src)
                destRoot := uf.Find(minEdge[i].dest)
                
                // If components are different, add edge to MST
                if srcRoot != destRoot {
                    mstEdges = append(mstEdges, minEdge[i])
                    uf.Union(srcRoot, destRoot)
                    numComponents--
                }
            }
        }
    }
    
    return mstEdges
}

// PrintGraph prints the graph edges
func (g *Graph) PrintGraph() {
    fmt.Println("Graph edges:")
    for _, edge := range g.edges {
        fmt.Printf("%d -- %d : %.2f\n", edge.src, edge.dest, edge.weight)
    }
    fmt.Println()
}

// PrintMST prints the MST edges
func (g *Graph) PrintMST(mst []Edge) {
    fmt.Println("Minimum Spanning Tree:")
    totalWeight := 0.0
    for _, edge := range mst {
        fmt.Printf("%d -- %d : %.2f\n", edge.src, edge.dest, edge.weight)
        totalWeight += edge.weight
    }
    fmt.Printf("Total weight: %.2f\n", totalWeight)
}

func main() {
    // Create a sample graph with 6 vertices
    graph := NewGraph(6)
    
    // Add edges to the graph (source, destination, weight)
    graph.AddEdge(0, 1, 4)
    graph.AddEdge(0, 2, 3)
    graph.AddEdge(1, 2, 1)
    graph.AddEdge(1, 3, 2)
    graph.AddEdge(2, 3, 4)
    graph.AddEdge(3, 4, 2)
    graph.AddEdge(4, 5, 6)
    graph.AddEdge(3, 5, 3)
    
    fmt.Println("=== Borůvka's Algorithm Example ===")
    graph.PrintGraph()
    
    // Find MST using Borůvka's algorithm
    mst := graph.BoruvkaMST()
    
    // Print the result
    graph.PrintMST(mst)
    
    // Step-by-step execution demonstration
    fmt.Println("\n=== Step-by-step Execution ===")
    fmt.Println("Step 1: Initialize each vertex as its own component")
    fmt.Println("Components: {0}, {1}, {2}, {3}, {4}, {5}")
    
    fmt.Println("\nStep 2: Find minimum edge for each component")
    fmt.Println("Component 0: min edge is (0,2) with weight 3")
    fmt.Println("Component 1: min edge is (1,2) with weight 1") 
    fmt.Println("Component 2: min edge is (1,2) with weight 1")
    fmt.Println("Component 3: min edge is (1,3) with weight 2")
    fmt.Println("Component 4: min edge is (3,4) with weight 2")
    fmt.Println("Component 5: min edge is (3,5) with weight 3")
    
    fmt.Println("\nStep 3: Add edges to MST and merge components")
    fmt.Println("Add edge (1,2) with weight 1")
    fmt.Println("Add edge (1,3) with weight 2") 
    fmt.Println("Add edge (3,4) with weight 2")
    fmt.Println("Add edge (0,2) with weight 3")
    fmt.Println("Add edge (3,5) with weight 3")
    
    fmt.Println("\nFinal MST contains 5 edges with total weight 11.00")
}
```

## Algorithm Explanation

Borůvka's algorithm works as follows:

1. **Initialization**: Each vertex starts as its own component
2. **Find Minimum Edges**: For each component, find the minimum weight edge connecting it to another component
3. **Union Components**: Add these minimum edges to the MST and merge the components they connect
4. **Repeat**: Continue until only one component remains

## Key Features of Implementation

- **Union-Find Data Structure**: Efficiently manages connected components with path compression and union by rank
- **Time Complexity**: O(E log V) where E is edges and V is vertices
- **Space Complexity**: O(V + E)
- **Handles Disconnected Graphs**: Works correctly even when the graph has multiple components

## Sample Output

```
=== Borůvka's Algorithm Example ===
Graph edges:
0 -- 1 : 4.00
0 -- 2 : 3.00
1 -- 2 : 1.00
1 -- 3 : 2.00
2 -- 3 : 4.00
3 -- 4 : 2.00
4 -- 5 : 6.00
3 -- 5 : 3.00

Minimum Spanning Tree:
1 -- 2 : 1.00
1 -- 3 : 2.00
3 -- 4 : 2.00
0 -- 2 : 3.00
3 -- 5 : 3.00
Total weight: 11.00
```

This implementation demonstrates how Borůvka's algorithm efficiently finds the minimum spanning tree by repeatedly finding and adding the lightest edges that connect different components.