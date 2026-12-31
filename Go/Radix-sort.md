# Radix Sort Algorithm in Go

Here's a complete implementation of the Radix Sort algorithm in Go:

```go
package main

import (
    "fmt"
    "math"
)

// radixSort sorts an array using the radix sort algorithm
func radixSort(arr []int) {
    if len(arr) <= 1 {
        return
    }
    
    // Find the maximum number to know the number of digits
    max := getMax(arr)
    
    // Do counting sort for every digit
    for exp := 1; max/exp > 0; exp *= 10 {
        countingSortByDigit(arr, exp)
    }
}

// getMax returns the maximum value in the array
func getMax(arr []int) int {
    max := arr[0]
    for i := 1; i < len(arr); i++ {
        if arr[i] > max {
            max = arr[i]
        }
    }
    return max
}

// countingSortByDigit sorts the array based on the digit at the given place value
func countingSortByDigit(arr []int, exp int) {
    n := len(arr)
    output := make([]int, n)
    count := make([]int, 10) // Count array for digits 0-9
    
    // Store count of occurrences of each digit
    for i := 0; i < n; i++ {
        digit := (arr[i] / exp) % 10
        count[digit]++
    }
    
    // Change count[i] to actual position
    for i := 1; i < 10; i++ {
        count[i] += count[i-1]
    }
    
    // Build the output array
    for i := n - 1; i >= 0; i-- {
        digit := (arr[i] / exp) % 10
        output[count[digit]-1] = arr[i]
        count[digit]--
    }
    
    // Copy the output array to arr
    for i := 0; i < n; i++ {
        arr[i] = output[i]
    }
}

// Example usage
func main() {
    // Test case 1
    arr1 := []int{170, 45, 75, 90, 2, 802, 24, 66}
    fmt.Println("Original array:", arr1)
    
    radixSort(arr1)
    fmt.Println("Sorted array:  ", arr1)
    
    // Test case 2
    arr2 := []int{329, 457, 657, 839, 436, 720, 355}
    fmt.Println("\nOriginal array:", arr2)
    
    radixSort(arr2)
    fmt.Println("Sorted array:  ", arr2)
    
    // Test case 3 - edge cases
    arr3 := []int{1}
    fmt.Println("\nOriginal array:", arr3)
    
    radixSort(arr3)
    fmt.Println("Sorted array:  ", arr3)
    
    arr4 := []int{}
    fmt.Println("\nOriginal array:", arr4)
    
    radixSort(arr4)
    fmt.Println("Sorted array:  ", arr4)
}
```

## Output
```
Original array: [170 45 75 90 2 802 24 66]
Sorted array:   [2 24 45 66 75 90 170 802]

Original array: [329 457 657 839 436 720 355]
Sorted array:   [329 355 436 457 657 720 839]

Original array: [1]
Sorted array:   [1]

Original array: []
Sorted array:   []
```

## How it works:

1. **Find Maximum**: First, we find the maximum number to determine how many digits we need to process.

2. **Process Each Digit**: Starting from the least significant digit (units place), we perform counting sort for each digit position.

3. **Counting Sort**: For each digit position, we use counting sort to maintain stability of the sorting.

4. **Repeat**: Continue with higher order digits until we've processed all digits of the maximum number.

## Time Complexity:
- **Best Case**: O(d × n)
- **Average Case**: O(d × n)  
- **Worst Case**: O(d × n)

Where:
- n = number of elements
- d = number of digits in the maximum number

## Space Complexity: O(n + k)
Where k = 10 (for counting array of digits 0-9)

The algorithm is particularly efficient for sorting integers or fixed-length strings where the range of possible values is not significantly larger than the number of elements to be sorted.