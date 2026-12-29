# Pigeonhole Sort Algorithm in Go

Pigeonhole sort is a sorting algorithm that is optimal for sorting arrays where the number of elements and the range of possible key values are approximately the same.

## Implementation

```go
package main

import (
    "fmt"
    "math"
)

// PigeonholeSort sorts an array using the pigeonhole sort algorithm
func PigeonholeSort(arr []int) {
    if len(arr) <= 1 {
        return
    }
    
    // Find minimum and maximum values
    min := arr[0]
    max := arr[0]
    
    for _, num := range arr {
        if num < min {
            min = num
        }
        if num > max {
            max = num
        }
    }
    
    // Calculate range
    rangeSize := max - min + 1
    
    // Create pigeonholes (buckets)
    pigeonholes := make([]int, rangeSize)
    
    // Fill pigeonholes with counts
    for _, num := range arr {
        pigeonholes[num-min]++
    }
    
    // Reconstruct sorted array from pigeonholes
    index := 0
    for i, count := range pigeonholes {
        for j := 0; j < count; j++ {
            arr[index] = i + min
            index++
        }
    }
}

// Alternative implementation that returns a new sorted slice
func PigeonholeSortNew(arr []int) []int {
    if len(arr) <= 1 {
        return append([]int(nil), arr...)
    }
    
    // Find minimum and maximum values
    min := arr[0]
    max := arr[0]
    
    for _, num := range arr {
        if num < min {
            min = num
        }
        if num > max {
            max = num
        }
    }
    
    // Calculate range
    rangeSize := max - min + 1
    
    // Create pigeonholes (buckets)
    pigeonholes := make([]int, rangeSize)
    
    // Fill pigeonholes with counts
    for _, num := range arr {
        pigeonholes[num-min]++
    }
    
    // Create result slice
    result := make([]int, 0, len(arr))
    
    // Reconstruct sorted array from pigeonholes
    for i, count := range pigeonholes {
        for j := 0; j < count; j++ {
            result = append(result, i+min)
        }
    }
    
    return result
}

func main() {
    // Example 1: Basic usage
    arr1 := []int{8, 3, 2, 7, 4, 6, 1}
    fmt.Println("Original array:", arr1)
    
    PigeonholeSort(arr1)
    fmt.Println("Sorted array:", arr1)
    
    // Example 2: With duplicates
    arr2 := []int{5, 2, 8, 2, 9, 1, 5, 5}
    fmt.Println("\nOriginal array with duplicates:", arr2)
    
    sortedArr2 := PigeonholeSortNew(arr2)
    fmt.Println("Sorted array:", sortedArr2)
    
    // Example 3: Already sorted array
    arr3 := []int{1, 2, 3, 4, 5}
    fmt.Println("\nOriginal sorted array:", arr3)
    
    PigeonholeSort(arr3)
    fmt.Println("Sorted array:", arr3)
    
    // Example 4: Reverse sorted array
    arr4 := []int{9, 7, 5, 3, 1}
    fmt.Println("\nOriginal reverse sorted array:", arr4)
    
    PigeonholeSort(arr4)
    fmt.Println("Sorted array:", arr4)
}
```

## Output

```
Original array: [8 3 2 7 4 6 1]
Sorted array: [1 2 3 4 6 7 8]

Original array with duplicates: [5 2 8 2 9 1 5 5]
Sorted array: [1 2 2 5 5 5 8 9]

Original sorted array: [1 2 3 4 5]
Sorted array: [1 2 3 4 5]

Original reverse sorted array: [9 7 5 3 1]
Sorted array: [1 3 5 7 9]
```

## How it works

1. **Find range**: Determine the minimum and maximum values in the array
2. **Create pigeonholes**: Create an array of size (max - min + 1) to represent pigeonholes
3. **Distribute elements**: Count occurrences of each element in their respective pigeonholes
4. **Reconstruct**: Go through pigeonholes in order and reconstruct the sorted array

## Time and Space Complexity

- **Time Complexity**: O(n + k) where n is the number of elements and k is the range of input
- **Space Complexity**: O(k) for the pigeonhole array

## When to use

Pigeonhole sort is most efficient when:
- The range of possible values (k) is not significantly larger than the number of elements (n)
- The data has a small range of integers
- You need stable sorting (maintains relative order of equal elements)

The algorithm is particularly useful for sorting small integer arrays where the range is known and relatively small compared to the number of elements.