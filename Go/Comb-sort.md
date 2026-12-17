# Comb Sort Algorithm in Go

Comb sort is an improved version of bubble sort that uses a gap sequence to eliminate turtles (small values near the end of the array) more efficiently.

## Implementation

```go
package main

import (
    "fmt"
    "math"
)

// CombSort sorts an array using the comb sort algorithm
func CombSort(arr []int) {
    n := len(arr)
    if n <= 1 {
        return
    }
    
    // Initial gap size
    gap := n
    shrinkFactor := 1.3
    sorted := false
    
    for !sorted {
        // Update gap using shrink factor
        gap = int(math.Floor(float64(gap) / shrinkFactor))
        
        // Gap cannot be less than 1
        if gap < 1 {
            gap = 1
            sorted = true // If gap is 1, we're done
        }
        
        // Compare elements with current gap
        for i := 0; i+gap < n; i++ {
            if arr[i] > arr[i+gap] {
                // Swap elements
                arr[i], arr[i+gap] = arr[i+gap], arr[i]
                sorted = false // If we made a swap, not sorted yet
            }
        }
    }
}

// Helper function to print array
func printArray(arr []int) {
    fmt.Println(arr)
}

func main() {
    // Example 1: Unsorted array
    arr1 := []int{64, 34, 25, 12, 22, 11, 90}
    fmt.Println("Original array:")
    printArray(arr1)
    
    CombSort(arr1)
    fmt.Println("Sorted array:")
    printArray(arr1)
    
    // Example 2: Array with duplicates
    arr2 := []int{5, 2, 8, 1, 9, 3, 7, 4, 6, 5}
    fmt.Println("\nOriginal array with duplicates:")
    printArray(arr2)
    
    CombSort(arr2)
    fmt.Println("Sorted array:")
    printArray(arr2)
    
    // Example 3: Already sorted array
    arr3 := []int{1, 2, 3, 4, 5}
    fmt.Println("\nAlready sorted array:")
    printArray(arr3)
    
    CombSort(arr3)
    fmt.Println("Sorted array:")
    printArray(arr3)
}
```

## How it works:

1. **Initialize**: Start with a gap equal to the array length
2. **Shrink gap**: Divide the gap by shrink factor (typically 1.3) in each iteration
3. **Compare elements**: Compare elements separated by the current gap
4. **Swap if needed**: If elements are out of order, swap them
5. **Repeat**: Continue until gap becomes 1 and no more swaps occur

## Output:
```
Original array:
[64 34 25 12 22 11 90]
Sorted array:
[11 12 22 25 34 64 90]

Original array with duplicates:
[5 2 8 1 9 3 7 4 6 5]
Sorted array:
[1 2 3 4 5 5 6 7 8 9]

Already sorted array:
[1 2 3 4 5]
Sorted array:
[1 2 3 4 5]
```

## Time Complexity:
- **Best case**: O(n log n)
- **Average case**: O(n²/2^p) where p is the number of increments
- **Worst case**: O(n²)

## Space Complexity:
- O(1) - sorts in place

Comb sort is more efficient than bubble sort because it eliminates turtles more quickly by using larger gaps initially.