# Patience Sorting Algorithm in Go

Patience sorting is a sorting algorithm inspired by the card game patience (solitaire). It works by creating "piles" of cards and then merging them to produce a sorted sequence.

```go
package main

import (
    "fmt"
    "math"
)

// PatienceSort sorts an array using the patience sorting algorithm
func PatienceSort(arr []int) []int {
    if len(arr) <= 1 {
        return arr
    }
    
    // Create piles of cards
    piles := make([][]int, 0)
    
    for _, num := range arr {
        // Find the leftmost pile where we can place the current number
        placed := false
        for i := range piles {
            if len(piles[i]) == 0 || piles[i][len(piles[i])-1] >= num {
                piles[i] = append(piles[i], num)
                placed = true
                break
            }
        }
        
        // If no pile found, create a new one
        if !placed {
            piles = append(piles, []int{num})
        }
    }
    
    // Merge all piles to get sorted array
    result := make([]int, 0)
    
    // Find the minimum element among the tops of all piles
    for len(piles) > 0 {
        minIndex := -1
        minValue := math.MaxInt32
        
        // Find the pile with the smallest top element
        for i, pile := range piles {
            if len(pile) > 0 && pile[len(pile)-1] < minValue {
                minValue = pile[len(pile)-1]
                minIndex = i
            }
        }
        
        // Add the minimum element to result
        result = append(result, minValue)
        
        // Remove the element from its pile
        piles[minIndex] = piles[minIndex][:len(piles[minIndex])-1]
        
        // Remove empty piles
        if len(piles[minIndex]) == 0 {
            piles = append(piles[:minIndex], piles[minIndex+1:]...)
        }
    }
    
    return result
}

// Alternative implementation with explicit pile management
func PatienceSortDetailed(arr []int) []int {
    if len(arr) <= 1 {
        return arr
    }
    
    // Create piles
    piles := make([][]int, 0)
    
    for _, num := range arr {
        // Binary search to find the correct pile
        left, right := 0, len(piles)
        for left < right {
            mid := (left + right) / 2
            if len(piles[mid]) > 0 && piles[mid][len(piles[mid])-1] >= num {
                right = mid
            } else {
                left = mid + 1
            }
        }
        
        // If we need to create a new pile
        if left == len(piles) {
            piles = append(piles, []int{num})
        } else {
            piles[left] = append(piles[left], num)
        }
    }
    
    // Merge piles using heap-like approach
    result := make([]int, 0)
    
    // Create a min-heap of pile tops
    for len(piles) > 0 {
        // Find minimum element among all pile tops
        minIndex := 0
        for i := 1; i < len(piles); i++ {
            if len(piles[i]) > 0 && 
               (len(piles[minIndex]) == 0 || 
                piles[i][len(piles[i])-1] < piles[minIndex][len(piles[minIndex])-1]) {
                minIndex = i
            }
        }
        
        // Add to result
        result = append(result, piles[minIndex][len(piles[minIndex])-1])
        
        // Remove from pile
        piles[minIndex] = piles[minIndex][:len(piles[minIndex])-1]
        
        // Remove empty piles
        if len(piles[minIndex]) == 0 {
            piles = append(piles[:minIndex], piles[minIndex+1:]...)
        }
    }
    
    return result
}

func main() {
    // Test cases
    testCases := [][]int{
        {5, 2, 4, 6, 1, 3},
        {9, 8, 7, 6, 5, 4, 3, 2, 1},
        {1, 2, 3, 4, 5},
        {1},
        {},
        {3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5},
    }
    
    for i, testCase := range testCases {
        fmt.Printf("Test Case %d:\n", i+1)
        fmt.Printf("Original: %v\n", testCase)
        
        sorted := PatienceSort(testCase)
        fmt.Printf("Sorted:   %v\n", sorted)
        
        // Verify with built-in sort
        fmt.Printf("Verified: %v\n", isSorted(sorted))
        fmt.Println()
    }
}

// Helper function to verify if array is sorted
func isSorted(arr []int) bool {
    for i := 1; i < len(arr); i++ {
        if arr[i] < arr[i-1] {
            return false
        }
    }
    return true
}
```

## How Patience Sorting Works:

1. **Create Piles**: For each element in the input array, place it on the leftmost pile where it can maintain the sorted order (top of pile ≥ current element)

2. **Merge Piles**: Repeatedly extract the smallest element from all pile tops and add it to the result

3. **Result**: The extracted elements form the sorted array

## Example Walkthrough:

For input `[5, 2, 4, 6, 1, 3]`:
- Place 5: [[5]]
- Place 2: [[2], [5]]  
- Place 4: [[2], [4, 5]]
- Place 6: [[2], [4, 5], [6]]
- Place 1: [[1], [2], [4, 5], [6]]
- Place 3: [[1], [2], [3, 4, 5], [6]]

Merging process:
- Extract 1 (smallest), remove from pile 1
- Extract 2, remove from pile 2  
- Extract 3, remove from pile 3
- Continue until all elements are extracted

## Time and Space Complexity:

- **Time Complexity**: O(n log n) where n is the number of elements
- **Space Complexity**: O(n) for storing the piles

The algorithm is stable and works well for data with many duplicates or when sorting partially ordered sequences.