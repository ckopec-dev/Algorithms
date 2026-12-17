# Cocktail Shaker Sort in Go

Cocktail shaker sort (also known as bidirectional bubble sort or cocktail sort) is a variation of bubble sort that sorts in both directions on each pass through the list.

```go
package main

import (
    "fmt"
)

// CocktailShakerSort performs cocktail shaker sort on a slice of integers
func CocktailShakerSort(arr []int) {
    if len(arr) <= 1 {
        return
    }
    
    left := 0
    right := len(arr) - 1
    
    for left < right {
        // Forward pass (left to right)
        for i := left; i < right; i++ {
            if arr[i] > arr[i+1] {
                arr[i], arr[i+1] = arr[i+1], arr[i]
            }
        }
        right-- // Reduce the right boundary
        
        // Backward pass (right to left)
        for i := right; i > left; i-- {
            if arr[i] < arr[i-1] {
                arr[i], arr[i-1] = arr[i-1], arr[i]
            }
        }
        left++ // Increase the left boundary
    }
}

// PrintArray helper function to display array elements
func PrintArray(arr []int) {
    fmt.Print("[")
    for i, v := range arr {
        if i > 0 {
            fmt.Print(", ")
        }
        fmt.Print(v)
    }
    fmt.Println("]")
}

func main() {
    // Example 1: Unsorted array
    arr1 := []int{64, 34, 25, 12, 22, 11, 90}
    fmt.Println("Original array:")
    PrintArray(arr1)
    
    CocktailShakerSort(arr1)
    fmt.Println("Sorted array:")
    PrintArray(arr1)
    
    fmt.Println()
    
    // Example 2: Already sorted array
    arr2 := []int{1, 2, 3, 4, 5}
    fmt.Println("Already sorted array:")
    PrintArray(arr2)
    
    CocktailShakerSort(arr2)
    fmt.Println("After sorting:")
    PrintArray(arr2)
    
    fmt.Println()
    
    // Example 3: Reverse sorted array
    arr3 := []int{9, 8, 7, 6, 5, 4, 3, 2, 1}
    fmt.Println("Reverse sorted array:")
    PrintArray(arr3)
    
    CocktailShakerSort(arr3)
    fmt.Println("After sorting:")
    PrintArray(arr3)
}
```

## How it works:

1. **Bidirectional Sorting**: Unlike regular bubble sort that only moves elements forward, cocktail shaker sort alternates between forward and backward passes
2. **Two Passes**:
   - Forward pass: Bubble largest element to the right
   - Backward pass: Bubble smallest element to the left
3. **Boundary Adjustment**: After each pass, the sorted boundaries (left and right) are adjusted
4. **Termination**: The process continues until no more swaps are needed

## Output:
```
Original array:
[64, 34, 25, 12, 22, 11, 90]
Sorted array:
[11, 12, 22, 25, 34, 64, 90]

Already sorted array:
[1, 2, 3, 4, 5]
After sorting:
[1, 2, 3, 4, 5]

Reverse sorted array:
[9, 8, 7, 6, 5, 4, 3, 2, 1]
After sorting:
[1, 2, 3, 4, 5, 6, 7, 8, 9]
```

## Time Complexity:
- **Best Case**: O(n) - when array is already sorted
- **Average Case**: O(n²)
- **Worst Case**: O(n²) - when array is reverse sorted

## Space Complexity:
- O(1) - sorts in place, only uses a constant amount of extra memory