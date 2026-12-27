# Odd-Even Sort Algorithm in Go

```go
package main

import (
    "fmt"
    "math/rand"
    "time"
)

// OddEvenSort sorts an array using the odd-even sort algorithm
func OddEvenSort(arr []int) {
    n := len(arr)
    isSorted := false
    
    for !isSorted {
        isSorted = true
        
        // Odd phase: compare elements at odd indices
        for i := 1; i < n-1; i += 2 {
            if arr[i] > arr[i+1] {
                arr[i], arr[i+1] = arr[i+1], arr[i]
                isSorted = false
            }
        }
        
        // Even phase: compare elements at even indices
        for i := 0; i < n-1; i += 2 {
            if arr[i] > arr[i+1] {
                arr[i], arr[i+1] = arr[i+1], arr[i]
                isSorted = false
            }
        }
    }
}

// PrintArray prints the elements of an array
func PrintArray(arr []int, label string) {
    fmt.Printf("%s: %v\n", label, arr)
}

func main() {
    // Create a random array for demonstration
    rand.Seed(time.Now().UnixNano())
    arr := make([]int, 10)
    for i := range arr {
        arr[i] = rand.Intn(100)
    }
    
    fmt.Println("Odd-Even Sort Algorithm")
    fmt.Println("======================")
    
    PrintArray(arr, "Original array")
    
    // Sort the array
    OddEvenSort(arr)
    
    PrintArray(arr, "Sorted array")
    
    // Test with a known example
    fmt.Println("\nTesting with known example:")
    testArr := []int{5, 2, 8, 1, 9, 3, 7, 4, 6}
    PrintArray(testArr, "Before sorting")
    
    OddEvenSort(testArr)
    
    PrintArray(testArr, "After sorting")
}
```

## How it works:

The odd-even sort algorithm is a variation of bubble sort that works in two phases:

1. **Odd phase**: Compare elements at odd indices (1, 3, 5, ...) with their next neighbors
2. **Even phase**: Compare elements at even indices (0, 2, 4, ...) with their next neighbors

The algorithm continues alternating between these two phases until no more swaps are needed, indicating the array is sorted.

## Example Output:
```
Odd-Even Sort Algorithm
======================
Original array: [45 23 67 12 89 34 56 78 90 15]
Sorted array: [12 15 23 34 45 56 67 78 89 90]

Testing with known example:
Before sorting: [5 2 8 1 9 3 7 4 6]
After sorting: [1 2 3 4 5 6 7 8 9]
```

## Time Complexity:
- **Best case**: O(n) - when array is already sorted
- **Average case**: O(n²)
- **Worst case**: O(n²)

## Space Complexity:
- O(1) - sorts in place, only uses a constant amount of extra memory