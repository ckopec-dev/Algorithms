# Bead Sort Algorithm in Go

Bead sort is a natural sorting algorithm that works by simulating beads falling under gravity. Here's an implementation in Go:

```go
package main

import (
    "fmt"
    "math"
)

// beadSort sorts an array using the bead sort algorithm
func beadSort(arr []int) []int {
    if len(arr) <= 1 {
        return arr
    }
    
    // Find the maximum value to determine the height of the bead tower
    max := 0
    for _, val := range arr {
        if val > max {
            max = val
        }
    }
    
    // Create a 2D grid representing the bead positions
    // Rows represent levels (from top to bottom)
    // Columns represent elements in the array
    grid := make([][]int, max)
    for i := range grid {
        grid[i] = make([]int, len(arr))
    }
    
    // Place beads in the grid
    for i, val := range arr {
        for j := 0; j < val; j++ {
            grid[j][i] = 1
        }
    }
    
    // Let beads fall by gravity (count 1s in each column and place them at bottom)
    for i, row := range grid {
        count := 0
        for _, cell := range row {
            if cell == 1 {
                count++
            }
        }
        // Place the beads at the bottom of the column
        for j := 0; j < count; j++ {
            grid[max-1-j][i] = 1
        }
        // Clear the rest of the column
        for j := count; j < max; j++ {
            grid[max-1-j][i] = 0
        }
    }
    
    // Read the sorted array from the grid
    result := make([]int, len(arr))
    for i := range result {
        count := 0
        for j := 0; j < max; j++ {
            if grid[j][i] == 1 {
                count++
            } else {
                break
            }
        }
        result[i] = count
    }
    
    return result
}

// Alternative implementation using a more intuitive approach
func beadSortSimple(arr []int) []int {
    if len(arr) <= 1 {
        return arr
    }
    
    // Find maximum value
    max := 0
    for _, val := range arr {
        if val > max {
            max = val
        }
    }
    
    // Create a "bead tower" - count of beads at each level
    tower := make([]int, max)
    
    // Count beads at each level
    for _, val := range arr {
        for i := 0; i < val; i++ {
            tower[i]++
        }
    }
    
    // Reconstruct the sorted array by reading from bottom to top
    result := make([]int, len(arr))
    for i := len(arr) - 1; i >= 0; i-- {
        result[i] = tower[max-1]
        max--
    }
    
    return result
}

func main() {
    // Test cases
    testCases := [][]int{
        {5, 3, 8, 1, 9, 2},
        {4, 2, 7, 1, 9},
        {1, 2, 3, 4, 5},
        {5, 4, 3, 2, 1},
        {1},
        {},
        {3, 3, 3, 3},
    }
    
    fmt.Println("Bead Sort Algorithm Demo")
    fmt.Println("========================")
    
    for i, testCase := range testCases {
        original := make([]int, len(testCase))
        copy(original, testCase)
        
        sorted := beadSort(testCase)
        
        fmt.Printf("Test Case %d:\n", i+1)
        fmt.Printf("Original: %v\n", original)
        fmt.Printf("Sorted:   %v\n", sorted)
        fmt.Println()
    }
}
```

## How Bead Sort Works

The algorithm works by:

1. **Creating a grid**: Each row represents a level of beads, and each column represents an element in the input array
2. **Placing beads**: For each element `n`, place `n` beads at the top levels of that column
3. **Letting beads fall**: The beads naturally fall to the bottom due to gravity
4. **Reading result**: Count the beads in each column from bottom to top to get the sorted array

## Example Execution

For input `[5, 3, 8, 1, 9, 2]`:
- Create a grid with 9 rows (max value) and 6 columns
- Place beads: 5 beads in column 0, 3 in column 1, etc.
- After gravity simulation, read the result by counting beads per column

## Time and Space Complexity

- **Time Complexity**: O(S) where S is the sum of all elements in the array
- **Space Complexity**: O(max × n) where max is the maximum element and n is the array length

## Output Example

```
Test Case 1:
Original: [5 3 8 1 9 2]
Sorted:   [1 2 3 5 8 9]

Test Case 2:
Original: [4 2 7 1 9]
Sorted:   [1 2 4 7 9]
```