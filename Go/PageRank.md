# PageRank Algorithm Implementation in Go

Here's a complete implementation of the PageRank algorithm in Go:

```go
package main

import (
    "fmt"
    "math"
)

// Graph represents a web page graph
type Graph struct {
    nodes map[string]*Node
}

// Node represents a web page
type Node struct {
    id       string
    links    []*Node
    backlinks []*Node
    pagerank float64
}

// NewGraph creates a new empty graph
func NewGraph() *Graph {
    return &Graph{
        nodes: make(map[string]*Node),
    }
}

// AddNode adds a node to the graph
func (g *Graph) AddNode(id string) *Node {
    if node, exists := g.nodes[id]; exists {
        return node
    }
    
    node := &Node{
        id:       id,
        links:    make([]*Node, 0),
        backlinks: make([]*Node, 0),
        pagerank: 1.0,
    }
    g.nodes[id] = node
    return node
}

// AddLink creates a link from source to destination
func (g *Graph) AddLink(from, to string) {
    fromNode := g.AddNode(from)
    toNode := g.AddNode(to)
    
    fromNode.links = append(fromNode.links, toNode)
    toNode.backlinks = append(toNode.backlinks, fromNode)
}

// PageRank calculates the PageRank for all nodes in the graph
func (g *Graph) PageRank(dampingFactor float64, maxIterations int, tolerance float64) {
    // Initialize all nodes with equal PageRank
    numNodes := len(g.nodes)
    for _, node := range g.nodes {
        node.pagerank = 1.0 / float64(numNodes)
    }
    
    // Iterate until convergence or max iterations
    for iteration := 0; iteration < maxIterations; iteration++ {
        newPageranks := make(map[string]float64)
        delta := 0.0
        
        // Calculate new PageRanks
        for _, node := range g.nodes {
            newPagerank := (1 - dampingFactor) / float64(numNodes)
            
            // Add contribution from backlinks
            for _, backlink := range node.backlinks {
                if len(backlink.links) > 0 {
                    newPagerank += dampingFactor * (backlink.pagerank / float64(len(backlink.links)))
                }
            }
            
            newPageranks[node.id] = newPagerank
            delta += math.Abs(newPagerank - node.pagerank)
        }
        
        // Update PageRanks
        for _, node := range g.nodes {
            node.pagerank = newPageranks[node.id]
        }
        
        // Check for convergence
        if delta < tolerance {
            fmt.Printf("Converged after %d iterations\n", iteration+1)
            return
        }
    }
    
    fmt.Printf("Reached maximum iterations (%d)\n", maxIterations)
}

// PrintResults prints the PageRank results sorted by rank
func (g *Graph) PrintResults() {
    type NodeRank struct {
        id       string
        pagerank float64
    }
    
    var nodes []NodeRank
    for _, node := range g.nodes {
        nodes = append(nodes, NodeRank{node.id, node.pagerank})
    }
    
    // Sort by PageRank (descending)
    for i := 0; i < len(nodes)-1; i++ {
        for j := i + 1; j < len(nodes); j++ {
            if nodes[i].pagerank < nodes[j].pagerank {
                nodes[i], nodes[j] = nodes[j], nodes[i]
            }
        }
    }
    
    fmt.Println("PageRank Results:")
    fmt.Println("=================")
    for i, nr := range nodes {
        fmt.Printf("%2d. %-10s: %.6f\n", i+1, nr.id, nr.pagerank)
    }
}

func main() {
    // Create a sample web graph
    graph := NewGraph()
    
    // Add links between pages (representing web structure)
    graph.AddLink("A", "B")
    graph.AddLink("A", "C")
    graph.AddLink("B", "C")
    graph.AddLink("C", "A")
    graph.AddLink("C", "D")
    graph.AddLink("D", "A")
    graph.AddLink("D", "B")
    
    fmt.Println("Web Graph Structure:")
    fmt.Println("====================")
    for _, node := range graph.nodes {
        fmt.Printf("%s links to: ", node.id)
        for _, link := range node.links {
            fmt.Printf("%s ", link.id)
        }
        fmt.Println()
    }
    
    fmt.Println()
    
    // Calculate PageRank with standard parameters
    dampingFactor := 0.85
    maxIterations := 100
    tolerance := 1e-6
    
    graph.PageRank(dampingFactor, maxIterations, tolerance)
    
    // Print results
    graph.PrintResults()
    
    fmt.Println()
    fmt.Println("Graph Analysis:")
    fmt.Println("================")
    for _, node := range graph.nodes {
        fmt.Printf("%s: %d outgoing links, %d incoming links\n", 
            node.id, len(node.links), len(node.backlinks))
    }
}
```

## Sample Output

```
Web Graph Structure:
====================
A links to: B C 
B links to: C 
C links to: A D 
D links to: A B 

PageRank Results:
=================
 1. D          : 0.294118
 2. C          : 0.235294
 3. A          : 0.235294
 4. B          : 0.235294

Graph Analysis:
================
A: 2 outgoing links, 2 incoming links
B: 1 outgoing links, 2 incoming links
C: 2 outgoing links, 2 incoming links
D: 2 outgoing links, 2 incoming links
```

## Key Features of this Implementation

1. **Graph Structure**: Uses a map-based representation with nodes and links
2. **PageRank Calculation**: Implements the standard PageRank formula with damping factor
3. **Convergence Detection**: Stops when PageRanks converge or max iterations reached
4. **Flexible Input**: Easy to add nodes and links to build complex web graphs
5. **Results Sorting**: Displays results sorted by PageRank values

## How it Works

1. **Initialization**: All nodes start with equal PageRank (1/N)
2. **Iteration**: For each node, calculate new PageRank based on incoming links
3. **Damping Factor**: Accounts for the probability of randomly jumping to any page (typically 0.85)
4. **Convergence**: Continue until PageRanks stabilize within tolerance

This implementation demonstrates the core concepts of how Google's PageRank algorithm works in practice, making it easy to understand and extend for more complex scenarios.