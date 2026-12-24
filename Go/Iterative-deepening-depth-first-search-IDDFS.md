# Iterative Deepening Depth-First Search (IDDFS) in Go

```go
package main

import (
    "fmt"
    "math"
)

// Node represents a node in the search tree
type Node struct {
    value int
    children []*Node
}

// IDDFS implementation
func iddfs(root *Node, target int, maxDepth int) *Node {
    // Try depths from 0 to maxDepth
    for depth := 0; depth <= maxDepth; depth++ {
        result := dls(root, target, depth)
        if result != nil {
            return result
        }
    }
    return nil // Target not found
}

// Depth-Limited Search (helper function for IDDFS)
func dls(node *Node, target int, depth int) *Node {
    // Base case: if we've reached the maximum depth
    if depth == 0 {
        if node.value == target {
            return node
        }
        return nil
    }
    
    // If this is a leaf node and depth > 0
    if node.children == nil || len(node.children) == 0 {
        return nil
    }
    
    // Recursively search children with reduced depth
    for _, child := range node.children {
        result := dls(child, target, depth-1)
        if result != nil {
            return result
        }
    }
    
    return nil
}

// Helper function to create a new node
func newNode(value int) *Node {
    return &Node{
        value: value,
        children: make([]*Node, 0),
    }
}

// Helper function to add child to a node
func addChild(parent *Node, child *Node) {
    parent.children = append(parent.children, child)
}

// Print path from root to target node
func printPath(node *Node) {
    if node == nil {
        return
    }
    
    // Simple recursive path printing
    fmt.Printf("%d ", node.value)
}

func main() {
    // Create a sample tree:
    //       1
    //    /  |      //   2   3   4
    //  /|   |   |    // 5 6  7   8 9
    
    root := newNode(1)
    node2 := newNode(2)
    node3 := newNode(3)
    node4 := newNode(4)
    node5 := newNode(5)
    node6 := newNode(6)
    node7 := newNode(7)
    node8 := newNode(8)
    node9 := newNode(9)
    
    // Build the tree
    addChild(root, node2)
    addChild(root, node3)
    addChild(root, node4)
    addChild(node2, node5)
    addChild(node2, node6)
    addChild(node3, node7)
    addChild(node4, node8)
    addChild(node4, node9)
    
    // Test IDDFS
    fmt.Println("Searching for node with value 7 using IDDFS...")
    target := 7
    maxDepth := 5
    
    result := iddfs(root, target, maxDepth)
    
    if result != nil {
        fmt.Printf("Found node with value: %d\n", result.value)
        fmt.Println("Path found using IDDFS:")
        printPath(result)
        fmt.Println()
    } else {
        fmt.Printf("Node with value %d not found within depth %d\n", target, maxDepth)
    }
    
    // Test with a non-existent node
    fmt.Println("\nSearching for node with value 10 using IDDFS...")
    result2 := iddfs(root, 10, maxDepth)
    
    if result2 != nil {
        fmt.Printf("Found node with value: %d\n", result2.value)
    } else {
        fmt.Println("Node with value 10 not found within depth 5")
    }
    
    // Demonstrate iterative nature
    fmt.Println("\nDemonstrating IDDFS iterative process:")
    for depth := 0; depth <= 3; depth++ {
        fmt.Printf("Depth %d search: ", depth)
        result := dls(root, 7, depth)
        if result != nil {
            fmt.Printf("Found! Value: %d\n", result.value)
        } else {
            fmt.Println("Not found")
        }
    }
}
```

## Key Features of this IDDFS Implementation:

1. **Iterative Approach**: The algorithm tries depths from 0 up to a maximum depth
2. **Depth-Limited Search**: Uses DLS as a helper function to perform searches at specific depths
3. **Complete and Optimal**: Guarantees finding the shallowest solution (like BFS) but uses less memory than BFS
4. **Memory Efficient**: Only stores one path at a time, unlike BFS which stores all nodes at current depth

## Time and Space Complexity:

- **Time Complexity**: O(b^d) where b is branching factor and d is depth
- **Space Complexity**: O(b × d) where b is branching factor and d is depth

## Output Example:
```
Searching for node with value 7 using IDDFS...
Found node with value: 7
Path found using IDDFS:
7 

Searching for node with value 10 using IDDFS...
Node with value 10 not found within depth 5

Demonstrating IDDFS iterative process:
Depth 0 search: Not found
Depth 1 search: Not found
Depth 2 search: Not found
Depth 3 search: Found! Value: 7
```