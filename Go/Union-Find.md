# Union-Find Algorithm in Go

Here's a complete implementation of the Union-Find (Disjoint Set Union) algorithm in Go with examples:

```go
package main

import "fmt"

// UnionFind represents a disjoint set data structure
type UnionFind struct {
    parent []int
    rank   []int
    count  int // number of connected components
}

// NewUnionFind creates a new UnionFind instance with n elements
func NewUnionFind(n int) *UnionFind {
    parent := make([]int, n)
    rank := make([]int, n)
    
    // Initialize each element to be its own parent
    for i := 0; i < n; i++ {
        parent[i] = i
        rank[i] = 0
    }
    
    return &UnionFind{
        parent: parent,
        rank:   rank,
        count:  n,
    }
}

// Find finds the root of element x with path compression
func (uf *UnionFind) Find(x int) int {
    if uf.parent[x] != x {
        // Path compression: make every node point directly to root
        uf.parent[x] = uf.Find(uf.parent[x])
    }
    return uf.parent[x]
}

// Union unites two elements x and y
func (uf *UnionFind) Union(x, y int) bool {
    rootX := uf.Find(x)
    rootY := uf.Find(y)
    
    if rootX == rootY {
        // Already in the same component
        return false
    }
    
    // Union by rank: attach smaller tree under root of larger tree
    if uf.rank[rootX] < uf.rank[rootY] {
        uf.parent[rootX] = rootY
    } else if uf.rank[rootX] > uf.rank[rootY] {
        uf.parent[rootY] = rootX
    } else {
        // Equal ranks - attach one under other and increment rank
        uf.parent[rootY] = rootX
        uf.rank[rootX]++
    }
    
    uf.count--
    return true
}

// Connected checks if two elements are in the same component
func (uf *UnionFind) Connected(x, y int) bool {
    return uf.Find(x) == uf.Find(y)
}

// Count returns the number of connected components
func (uf *UnionFind) Count() int {
    return uf.count
}

// Example usage
func main() {
    // Create a Union-Find structure with 6 elements (0-5)
    uf := NewUnionFind(6)
    
    fmt.Println("Initial state:")
    fmt.Printf("Connected components: %d\n", uf.Count())
    
    // Perform some unions
    fmt.Println("\nPerforming unions:")
    uf.Union(0, 1)
    fmt.Printf("After uniting 0 and 1: %d components\n", uf.Count())
    
    uf.Union(2, 3)
    fmt.Printf("After uniting 2 and 3: %d components\n", uf.Count())
    
    uf.Union(4, 5)
    fmt.Printf("After uniting 4 and 5: %d components\n", uf.Count())
    
    uf.Union(1, 3)
    fmt.Printf("After uniting 1 and 3: %d components\n", uf.Count())
    
    // Check connections
    fmt.Println("\nConnection checks:")
    fmt.Printf("0 and 2 connected? %t\n", uf.Connected(0, 2))
    fmt.Printf("0 and 4 connected? %t\n", uf.Connected(0, 4))
    fmt.Printf("4 and 5 connected? %t\n", uf.Connected(4, 5))
    
    // Final state
    fmt.Println("\nFinal state:")
    fmt.Print("Roots: ")
    for i := 0; i < 6; i++ {
        fmt.Printf("%d ", uf.Find(i))
    }
    fmt.Println()
    fmt.Printf("Total components: %d\n", uf.Count())
}
```

## Output:
```
Initial state:
Connected components: 6

Performing unions:
After uniting 0 and 1: 5 components
After uniting 2 and 3: 4 components
After uniting 4 and 5: 3 components
After uniting 1 and 3: 2 components

Connection checks:
0 and 2 connected? true
0 and 4 connected? false
4 and 5 connected? true

Final state:
Roots: 0 0 0 0 4 4 
Total components: 2
```

## Key Features:

1. **Path Compression**: `Find` method uses path compression for optimization
2. **Union by Rank**: `Union` method uses rank to keep tree balanced
3. **Efficient Operations**: Both `Find` and `Union` operations are nearly O(1) amortized
4. **Component Tracking**: Keeps track of number of connected components

## Time Complexity:
- **Find**: O(α(n)) where α is the inverse Ackermann function (practically constant)
- **Union**: O(α(n))
- **Space**: O(n)

This implementation is commonly used for problems like detecting cycles in graphs, finding connected components, and solving network connectivity problems.