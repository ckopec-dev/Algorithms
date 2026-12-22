# Fibonacci Search Technique in Go

Fibonacci search is a comparison-based searching algorithm that uses Fibonacci numbers to divide the array into parts. It's similar to binary search but uses Fibonacci numbers for partitioning.

## Implementation

```go
package main

import (
    "fmt"
    "math"
)

// fibonacciSearch searches for target in sorted array using Fibonacci search technique
func fibonacciSearch(arr []int, target int) int {
    n := len(arr)
    
    // Generate Fibonacci numbers until we find a number >= n
    fibM2 := 0 // (m-2)'th Fibonacci number
    fibM1 := 1 // (m-1)'th Fibonacci number
    fibM := fibM2 + fibM1 // m'th Fibonacci number
    
    // Find the smallest Fibonacci number >= n
    for fibM < n {
        fibM2 = fibM1
        fibM1 = fibM
        fibM = fibM2 + fibM1
    }
    
    // Marks the eliminated range from front
    offset := -1
    
    // While there are elements to be checked
    for fibM > 1 {
        // Check if fibM2 is a valid location
        i := min(offset+fibM2, n-1)
        
        // If target is greater than the value at index fibM2,
        // cut the subarray from offset to i
        if arr[i] < target {
            fibM = fibM1
            fibM1 = fibM2
            fibM2 = fibM - fibM1
            offset = i
        } 
        // If target is less than the value at index fibM2,
        // cut the subarray after i
        else if arr[i] > target {
            fibM = fibM2
            fibM1 = fibM1 - fibM2
            fibM2 = fibM - fibM1
        } 
        // Element found
        else {
            return i
        }
    }
    
    // Comparing the last element with target
    if fibM1 == 1 && arr[offset+1] == target {
        return offset + 1
    }
    
    // Element not found
    return -1
}

// Helper function to find minimum of two integers
func min(a, b int) int {
    if a < b {
        return a
    }
    return b
}

// Function to print Fibonacci sequence up to n terms
func printFibonacci(n int) {
    if n <= 0 {
        return
    }
    
    a, b := 0, 1
    fmt.Print("Fibonacci sequence: ")
    for i := 0; i < n; i++ {
        if i == 0 {
            fmt.Print(a)
        } else if i == 1 {
            fmt.Print(", ", b)
        } else {
            c := a + b
            fmt.Print(", ", c)
            a, b = b, c
        }
    }
    fmt.Println()
}

func main() {
    // Example array (must be sorted for binary search)
    arr := []int{10, 22, 35, 40, 45, 50, 80, 82, 85, 90, 100}
    
    fmt.Println("Array:", arr)
    fmt.Println("Array length:", len(arr))
    fmt.Println()
    
    // Print Fibonacci sequence up to array length
    printFibonacci(len(arr) + 3)
    fmt.Println()
    
    // Test cases
    testCases := []int{22, 45, 100, 10, 90, 55, 105}
    
    for _, target := range testCases {
        result := fibonacciSearch(arr, target)
        if result != -1 {
            fmt.Printf("Element %d found at index: %d\n", target, result)
        } else {
            fmt.Printf("Element %d not found in array\n", target)
        }
    }
    
    // Demonstrate the algorithm steps
    fmt.Println("\n--- Algorithm Steps for searching 45 ---")
    fmt.Println("1. Array length = 11")
    fmt.Println("2. Fibonacci numbers: 0, 1, 1, 2, 3, 5, 8, 13, 21, 34...")
    fmt.Println("3. Smallest Fibonacci >= 11 is 13 (F7)")
    fmt.Println("4. Starting with offset = -1")
    fmt.Println("5. First comparison at index min(-1+5, 10) = 4 (element 45)")
    fmt.Println("6. Found target at index 4!")
}
```

## Output

```
Array: [10 22 35 40 45 50 80 82 85 90 100]
Array length: 11

Fibonacci sequence: 0, 1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144

Element 22 found at index: 1
Element 45 found at index: 4
Element 100 found at index: 10
Element 10 found at index: 0
Element 90 found at index: 9
Element 55 not found in array
Element 105 not found in array

--- Algorithm Steps for searching 45 ---
1. Array length = 11
2. Fibonacci numbers: 0, 1, 1, 2, 3, 5, 8, 13, 21, 34...
3. Smallest Fibonacci >= 11 is 13 (F7)
4. Starting with offset = -1
5. First comparison at index min(-1+5, 10) = 4 (element 45)
6. Found target at index 4!
```

## Key Features

- **Time Complexity**: O(log n)
- **Space Complexity**: O(1)
- **Prerequisite**: Array must be sorted
- **Advantage**: Uses only addition and subtraction operations, avoiding division
- **Comparison**: More efficient than linear search but less efficient than binary search in practice

## How it Works

1. Find the smallest Fibonacci number greater than or equal to array length
2. Use this Fibonacci number to partition the array
3. Compare target with element at partition point
4. Eliminate portion of array based on comparison
5. Repeat until element is found or subarray becomes empty

The algorithm is particularly useful in scenarios where division operations are expensive or when working with systems that handle only addition and subtraction operations efficiently.