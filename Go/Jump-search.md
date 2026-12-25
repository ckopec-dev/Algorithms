# Jump Search Algorithm in Go

Jump search is a searching algorithm that works on sorted arrays by jumping ahead by fixed steps and then performing a linear search in the remaining portion.

## Implementation

```go
package main

import (
    "fmt"
    "math"
)

// jumpSearch performs jump search on a sorted array
func jumpSearch(arr []int, target int) int {
    n := len(arr)
    
    // Handle edge cases
    if n == 0 {
        return -1
    }
    
    // Calculate optimal jump size
    step := int(math.Sqrt(float64(n)))
    prev := 0
    
    // Jump through the array
    for arr[min(step, n)-1] < target {
        prev = step
        step += int(math.Sqrt(float64(n)))
        
        // If we've gone too far
        if prev >= n {
            return -1
        }
    }
    
    // Linear search in the identified block
    for arr[prev] < target {
        prev++
        
        // If we've gone too far in this block
        if prev == min(step, n) {
            return -1
        }
    }
    
    // If we found the target
    if arr[prev] == target {
        return prev
    }
    
    return -1
}

// Helper function to find minimum of two integers
func min(a, b int) int {
    if a < b {
        return a
    }
    return b
}

func main() {
    // Example sorted array
    arr := []int{0, 1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610}
    fmt.Println("Array:", arr)
    
    // Test cases
    targets := []int{5, 21, 144, 610, 100}
    
    for _, target := range targets {
        result := jumpSearch(arr, target)
        if result != -1 {
            fmt.Printf("Element %d found at index %d\n", target, result)
        } else {
            fmt.Printf("Element %d not found in array\n", target)
        }
    }
}
```

## Output
```
Array: [0 1 1 2 3 5 8 13 21 34 55 89 144 233 377 610]
Element 5 found at index 5
Element 21 found at index 8
Element 144 found at index 12
Element 610 found at index 15
Element 100 not found in array
```

## How it works:

1. **Calculate jump size**: `step = √n` where n is the length of array
2. **Jump through array**: Move through the array in steps of `step` size
3. **Find block**: When we find an element greater than target, we know target lies in the previous block
4. **Linear search**: Perform linear search within the identified block

## Time Complexity:
- **Best Case**: O(1) - when element is found at first jump
- **Average Case**: O(√n)
- **Worst Case**: O(√n)

## Space Complexity: O(1)

## Advantages:
- More efficient than linear search for large sorted arrays
- Better than binary search for certain scenarios due to fewer comparisons
- Simple implementation

## Disadvantages:
- Requires sorted array
- Not as efficient as binary search in most cases
- Can be slower than linear search for small arrays