# Heap Sort Algorithm in Go

Here's an implementation of the heap sort algorithm in Go:

```go
package main

import (
    "fmt"
    "math/rand"
    "time"
)

// heapSort sorts an array using the heap sort algorithm
func heapSort(arr []int) {
    n := len(arr)
    
    // Build max heap
    for i := n/2 - 1; i >= 0; i-- {
        heapify(arr, n, i)
    }
    
    // Extract elements from heap one by one
    for i := n - 1; i > 0; i-- {
        // Move current root to end
        arr[0], arr[i] = arr[i], arr[0]
        
        // Call heapify on the reduced heap
        heapify(arr, i, 0)
    }
}

// heapify maintains the max heap property
func heapify(arr []int, n int, i int) {
    largest := i        // Initialize largest as root
    left := 2*i + 1     // Left child
    right := 2*i + 2    // Right child
    
    // If left child exists and is greater than root
    if left < n && arr[left] > arr[largest] {
        largest = left
    }
    
    // If right child exists and is greater than largest so far
    if right < n && arr[right] > arr[largest] {
        largest = right
    }
    
    // If largest is not root
    if largest != i {
        arr[i], arr[largest] = arr[largest], arr[i]
        
        // Recursively heapify the affected sub-tree
        heapify(arr, n, largest)
    }
}

func main() {
    // Generate random array for testing
    rand.Seed(time.Now().UnixNano())
    arr := make([]int, 10)
    for i := range arr {
        arr[i] = rand.Intn(100)
    }
    
    fmt.Println("Original array:", arr)
    
    heapSort(arr)
    
    fmt.Println("Sorted array:  ", arr)
    
    // Test with a known array
    testArr := []int{64, 34, 25, 12, 22, 11, 90}
    fmt.Println("\nTest array:", testArr)
    heapSort(testArr)
    fmt.Println("Sorted test array:", testArr)
}
```

## Output Example:
```
Original array: [82 17 45 36 28 91 73 52 64 97]
Sorted array:   [17 28 36 45 52 64 73 82 91 97]

Test array: [64 34 25 12 22 11 90]
Sorted test array: [11 12 22 25 34 64 90]
```

## How it works:

1. **Build Max Heap**: Convert the input array into a max heap structure
2. **Extract Elements**: Repeatedly extract the maximum element (root) and place it at the end
3. **Heapify**: After each extraction, restore the heap property for the remaining elements

## Time Complexity:
- **Best Case**: O(n log n)
- **Average Case**: O(n log n)
- **Worst Case**: O(n log n)

## Space Complexity:
- O(1) - sorts in-place

The algorithm is efficient and has consistent performance regardless of input distribution.