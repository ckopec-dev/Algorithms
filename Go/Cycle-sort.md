# Cycle Sort Algorithm in Go

Cycle sort is an in-place, unstable sorting algorithm that is particularly efficient when the array elements are in the range [0, n-1] where n is the size of the array.

## Implementation

```go
package main

import "fmt"

// cycleSort sorts the array using cycle sort algorithm
func cycleSort(arr []int) {
    n := len(arr)
    
    // Count the number of cycles
    for cycleStart := 0; cycleStart < n-1; cycleStart++ {
        // Initialize the value to be placed
        item := arr[cycleStart]
        
        // Find the position where we put the item
        pos := cycleStart
        for i := cycleStart + 1; i < n; i++ {
            if arr[i] < item {
                pos++
            }
        }
        
        // If item is already in correct position
        if pos == cycleStart {
            continue
        }
        
        // Skip duplicates
        for item == arr[pos] {
            pos++
        }
        
        // Put the item to its correct position
        arr[pos], item = item, arr[pos]
        
        // Rotate the rest of the cycle
        for pos != cycleStart {
            pos = cycleStart
            for i := cycleStart + 1; i < n; i++ {
                if arr[i] < item {
                    pos++
                }
            }
            
            // Skip duplicates
            for item == arr[pos] {
                pos++
            }
            
            arr[pos], item = item, arr[pos]
        }
    }
}

// Helper function to print array
func printArray(arr []int) {
    fmt.Println(arr)
}

func main() {
    // Example 1
    arr1 := []int{4, 3, 2, 1, 5}
    fmt.Println("Original array:")
    printArray(arr1)
    
    cycleSort(arr1)
    fmt.Println("Sorted array:")
    printArray(arr1)
    
    fmt.Println()
    
    // Example 2
    arr2 := []int{1, 4, 3, 2, 5}
    fmt.Println("Original array:")
    printArray(arr2)
    
    cycleSort(arr2)
    fmt.Println("Sorted array:")
    printArray(arr2)
    
    fmt.Println()
    
    // Example 3 - with duplicates
    arr3 := []int{3, 1, 2, 3, 1}
    fmt.Println("Original array with duplicates:")
    printArray(arr3)
    
    cycleSort(arr3)
    fmt.Println("Sorted array:")
    printArray(arr3)
}
```

## Output

```
Original array:
[4 3 2 1 5]
Sorted array:
[1 2 3 4 5]

Original array:
[1 4 3 2 5]
Sorted array:
[1 2 3 4 5]

Original array with duplicates:
[3 1 2 3 1]
Sorted array:
[1 1 2 3 3]
```

## How it works:

1. **Cycle Detection**: The algorithm identifies cycles in the permutation of elements
2. **Position Finding**: For each element, it determines where it should be placed in the sorted array
3. **Rotation**: It rotates elements within each cycle to their correct positions
4. **Duplicate Handling**: It skips duplicate elements to avoid unnecessary swaps

## Time Complexity:
- **Best Case**: O(n²) - when array is already sorted or nearly sorted
- **Average Case**: O(n²)
- **Worst Case**: O(n²)

## Space Complexity: O(1) - sorts in-place

## Key Characteristics:

- **In-place**: Only uses O(1) extra memory
- **Unstable**: May change the relative order of equal elements
- **Optimal for cyclic permutations**: Performs well when elements are in range [0, n-1]
- **Minimum number of writes**: Reduces the number of array writes compared to other sorting algorithms

Cycle sort is most beneficial when you want to minimize the number of writes to memory, which can be important in certain embedded systems or when dealing with expensive write operations.