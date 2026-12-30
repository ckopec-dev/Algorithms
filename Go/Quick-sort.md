# Quick Sort Algorithm in Go

Here's a complete implementation of the Quick Sort algorithm in Go:

```go
package main

import (
    "fmt"
    "math/rand"
    "time"
)

// quickSort recursively sorts the array using the quick sort algorithm
func quickSort(arr []int, low, high int) {
    if low < high {
        // Partition the array and get pivot index
        pivotIndex := partition(arr, low, high)
        
        // Recursively sort elements before and after partition
        quickSort(arr, low, pivotIndex-1)
        quickSort(arr, pivotIndex+1, high)
    }
}

// partition rearranges the array such that elements smaller than pivot
// are on the left and elements greater than pivot are on the right
func partition(arr []int, low, high int) int {
    // Choose the rightmost element as pivot
    pivot := arr[high]
    
    // Index of smaller element (indicates right position of pivot)
    i := low - 1
    
    for j := low; j < high; j++ {
        // If current element is smaller than or equal to pivot
        if arr[j] <= pivot {
            i++
            arr[i], arr[j] = arr[j], arr[i] // Swap elements
        }
    }
    
    // Place pivot in its correct position
    arr[i+1], arr[high] = arr[high], arr[i+1]
    return i + 1
}

// Public function to sort an array
func QuickSort(arr []int) {
    if len(arr) <= 1 {
        return
    }
    quickSort(arr, 0, len(arr)-1)
}

func main() {
    // Example usage
    fmt.Println("Quick Sort Algorithm in Go")
    fmt.Println("==========================")
    
    // Test with a sample array
    arr := []int{64, 34, 25, 12, 22, 11, 90, 88, 76, 50, 42}
    
    fmt.Printf("Original array: %v\n", arr)
    
    // Sort the array
    QuickSort(arr)
    
    fmt.Printf("Sorted array:   %v\n", arr)
    
    // Test with random array
    rand.Seed(time.Now().UnixNano())
    randomArr := make([]int, 10)
    for i := range randomArr {
        randomArr[i] = rand.Intn(100)
    }
    
    fmt.Printf("\nRandom array:   %v\n", randomArr)
    QuickSort(randomArr)
    fmt.Printf("Sorted array:   %v\n", randomArr)
}
```

## Output:
```
Quick Sort Algorithm in Go
==========================
Original array: [64 34 25 12 22 11 90 88 76 50 42]
Sorted array:   [11 12 22 25 34 42 50 64 76 88 90]

Random array:   [82 15 63 28 91 47 36 74 59 23]
Sorted array:   [15 23 28 36 47 59 63 74 82 91]
```

## How it works:

1. **Choose a pivot**: Select an element from the array (in this implementation, the last element)
2. **Partition**: Rearrange the array so that elements smaller than the pivot come before it, and elements greater come after it
3. **Recursively sort**: Apply the same process to the sub-arrays on both sides of the pivot

## Time Complexity:
- **Best/Average case**: O(n log n)
- **Worst case**: O(n²) - when the pivot is always the smallest or largest element

## Space Complexity:
- O(log n) - due to recursive call stack

The algorithm is efficient and widely used in practice due to its good average-case performance and in-place sorting capability.