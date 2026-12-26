# Linear Search Algorithm in Go

Here's an implementation of the linear search algorithm in Go:

```go
package main

import "fmt"

// linearSearch searches for target in the array and returns its index
// Returns -1 if target is not found
func linearSearch(arr []int, target int) int {
    for i := 0; i < len(arr); i++ {
        if arr[i] == target {
            return i
        }
    }
    return -1
}

func main() {
    // Example array
    numbers := []int{10, 25, 3, 47, 15, 8, 92, 33}
    
    // Test cases
    fmt.Println("Array:", numbers)
    
    // Search for existing element
    target := 47
    index := linearSearch(numbers, target)
    if index != -1 {
        fmt.Printf("Element %d found at index %d\n", target, index)
    } else {
        fmt.Printf("Element %d not found\n", target)
    }
    
    // Search for non-existing element
    target = 100
    index = linearSearch(numbers, target)
    if index != -1 {
        fmt.Printf("Element %d found at index %d\n", target, index)
    } else {
        fmt.Printf("Element %d not found\n", target)
    }
    
    // Search for first element
    target = 10
    index = linearSearch(numbers, target)
    if index != -1 {
        fmt.Printf("Element %d found at index %d\n", target, index)
    } else {
        fmt.Printf("Element %d not found\n", target)
    }
}
```

## Output:
```
Array: [10 25 3 47 15 8 92 33]
Element 47 found at index 3
Element 100 not found
Element 10 found at index 0
```

## How it works:

1. **Function Definition**: `linearSearch(arr []int, target int) int` takes an integer slice and a target value
2. **Iteration**: Loop through each element of the array from index 0 to length-1
3. **Comparison**: Check if current element equals the target
4. **Return**: If found, return the index; if not found after checking all elements, return -1

## Time Complexity:
- **Best Case**: O(1) - when target is at the first position
- **Average Case**: O(n/2) ≈ O(n)
- **Worst Case**: O(n) - when target is at the last position or not found

## Space Complexity: O(1) - only uses a constant amount of extra space

Linear search is simple to implement and works well for small datasets or unsorted arrays where more complex algorithms like binary search cannot be applied.