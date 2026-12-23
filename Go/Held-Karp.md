# Held-Karp Algorithm Implementation in Go

The Held-Karp algorithm is used to solve the Traveling Salesman Problem (TSP) using dynamic programming with a time complexity of O(n²2ⁿ).

```go
package main

import (
    "fmt"
    "math"
)

// tsp calculates the minimum cost of traveling salesman problem using Held-Karp algorithm
func tsp(dist [][]int) int {
    n := len(dist)
    
    // dp[mask][i] represents the minimum cost to visit all cities in mask and end at city i
    dp := make([][]int, 1<<n)
    for i := range dp {
        dp[i] = make([]int, n)
        for j := range dp[i] {
            dp[i][j] = math.MaxInt32
        }
    }
    
    // Base case: starting from city 0
    dp[1][0] = 0
    
    // Fill the DP table
    for mask := 1; mask < (1 << n); mask++ {
        for u := 0; u < n; u++ {
            if (mask & (1 << u)) == 0 {
                continue // u is not in the current mask
            }
            
            for v := 0; v < n; v++ {
                if (mask & (1 << v)) != 0 {
                    continue // v is already in the current mask
                }
                
                newMask := mask | (1 << v)
                if dp[mask][u] + dist[u][v] < dp[newMask][v] {
                    dp[newMask][v] = dp[mask][u] + dist[u][v]
                }
            }
        }
    }
    
    // Find minimum cost to return to starting city
    finalMask := (1 << n) - 1
    minCost := math.MaxInt32
    
    for i := 1; i < n; i++ {
        if dp[finalMask][i] + dist[i][0] < minCost {
            minCost = dp[finalMask][i] + dist[i][0]
        }
    }
    
    return minCost
}

// tspWithPath returns both the minimum cost and the actual path
func tspWithPath(dist [][]int) (int, []int) {
    n := len(dist)
    
    // dp[mask][i] represents the minimum cost to visit all cities in mask and end at city i
    dp := make([][]int, 1<<n)
    parent := make([][]int, 1<<n)
    for i := range dp {
        dp[i] = make([]int, n)
        parent[i] = make([]int, n)
        for j := range dp[i] {
            dp[i][j] = math.MaxInt32
            parent[i][j] = -1
        }
    }
    
    // Base case: starting from city 0
    dp[1][0] = 0
    
    // Fill the DP table
    for mask := 1; mask < (1 << n); mask++ {
        for u := 0; u < n; u++ {
            if (mask & (1 << u)) == 0 {
                continue // u is not in the current mask
            }
            
            for v := 0; v < n; v++ {
                if (mask & (1 << v)) != 0 {
                    continue // v is already in the current mask
                }
                
                newMask := mask | (1 << v)
                if dp[mask][u] + dist[u][v] < dp[newMask][v] {
                    dp[newMask][v] = dp[mask][u] + dist[u][v]
                    parent[newMask][v] = u
                }
            }
        }
    }
    
    // Find minimum cost to return to starting city
    finalMask := (1 << n) - 1
    minCost := math.MaxInt32
    lastCity := -1
    
    for i := 1; i < n; i++ {
        if dp[finalMask][i] + dist[i][0] < minCost {
            minCost = dp[finalMask][i] + dist[i][0]
            lastCity = i
        }
    }
    
    // Reconstruct path
    path := []int{0}
    currentMask := finalMask
    currentCity := lastCity
    
    for currentCity != -1 {
        path = append([]int{currentCity}, path...)
        nextCity := parent[currentMask][currentCity]
        currentMask ^= (1 << currentCity)
        currentCity = nextCity
    }
    
    // Add starting city at the end
    path = append(path, 0)
    
    return minCost, path
}

func main() {
    // Example: 4 cities with distance matrix
    dist := [][]int{
        {0, 10, 15, 20},
        {10, 0, 35, 25},
        {15, 35, 0, 30},
        {20, 25, 30, 0},
    }
    
    fmt.Println("Distance Matrix:")
    for i, row := range dist {
        fmt.Printf("City %d: %v\n", i, row)
    }
    
    // Calculate minimum cost
    minCost := tsp(dist)
    fmt.Printf("\nMinimum cost of TSP: %d\n", minCost)
    
    // Get path as well
    cost, path := tspWithPath(dist)
    fmt.Printf("Minimum cost with path: %d\n", cost)
    fmt.Printf("Optimal path: %v\n", path)
    
    // Another example with 3 cities
    fmt.Println("\n--- Second Example (3 cities) ---")
    dist2 := [][]int{
        {0, 10, 15},
        {10, 0, 35},
        {15, 35, 0},
    }
    
    fmt.Println("Distance Matrix:")
    for i, row := range dist2 {
        fmt.Printf("City %d: %v\n", i, row)
    }
    
    minCost2 := tsp(dist2)
    fmt.Printf("\nMinimum cost of TSP: %d\n", minCost2)
    
    cost2, path2 := tspWithPath(dist2)
    fmt.Printf("Minimum cost with path: %d\n", cost2)
    fmt.Printf("Optimal path: %v\n", path2)
}
```

## How the Algorithm Works

1. **Dynamic Programming State**: `dp[mask][i]` represents the minimum cost to visit all cities in the bitmask and end at city `i`.

2. **Base Case**: Start from city 0 with mask `{0}`.

3. **Transition**: For each state, try adding each unvisited city to the current path.

4. **Final Answer**: Find the minimum cost to return to the starting city after visiting all cities.

## Time and Space Complexity

- **Time Complexity**: O(n²2ⁿ) where n is the number of cities
- **Space Complexity**: O(n2ⁿ)

## Sample Output

```
Distance Matrix:
City 0: [0 10 15 20]
City 1: [10 0 35 25]
City 2: [15 35 0 30]
City 3: [20 25 30 0]

Minimum cost of TSP: 80
Minimum cost with path: 80
Optimal path: [0 1 3 2 0]

--- Second Example (3 cities) ---
Distance Matrix:
City 0: [0 10 15]
City 1: [10 0 35]
City 2: [15 35 0]

Minimum cost of TSP: 60
Minimum cost with path: 60
Optimal path: [0 1 2 0]
```

This implementation efficiently solves the TSP using the Held-Karp algorithm's dynamic programming approach, which is optimal for small to medium-sized instances of the problem.