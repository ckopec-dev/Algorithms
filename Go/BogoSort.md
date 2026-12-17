# BogoSort Algorithm in Go

BogoSort (also known as "stupid sort") is a highly inefficient sorting algorithm that works by randomly shuffling elements until they happen to be sorted.

```go
package main

import (
    "fmt"
    "math/rand"
    "time"
)

// isSorted checks if the slice is sorted in ascending order
func isSorted(slice []int) bool {
    for i := 0; i < len(slice)-1; i++ {
        if slice[i] > slice[i+1] {
            return false
        }
    }
    return true
}

// shuffle randomly shuffles the elements of the slice
func shuffle(slice []int) {
    for i := len(slice) - 1; i > 0; i-- {
        j := rand.Intn(i + 1)
        slice[i], slice[j] = slice[j], slice[i]
    }
}

// bogoSort sorts the slice using the BogoSort algorithm
func bogoSort(slice []int) {
    for !isSorted(slice) {
        shuffle(slice)
        fmt.Printf("Shuffled: %v\n", slice)
    }
}

func main() {
    // Seed the random number generator
    rand.Seed(time.Now().UnixNano())
    
    // Example array to sort
    arr := []int{3, 1, 4, 1, 5, 9, 2, 6}
    
    fmt.Printf("Original array: %v\n", arr)
    fmt.Println("Starting BogoSort...")
    
    bogoSort(arr)
    
    fmt.Printf("Sorted array: %v\n", arr)
}
```

## How it works:

1. **isSorted()**: Checks if the array is already sorted by comparing adjacent elements
2. **shuffle()**: Randomly shuffles all elements in the array using Fisher-Yates shuffle algorithm
3. **bogoSort()**: Main sorting function that repeatedly shuffles until the array is sorted

## Example Output:
```
Original array: [3 1 4 1 5 9 2 6]
Starting BogoSort...
Shuffled: [6 2 9 5 1 4 1 3]
Shuffled: [1 3 6 2 9 5 1 4]
Shuffled: [1 1 2 3 4 5 6 9]
Sorted array: [1 1 2 3 4 5 6 9]
```

## Important Notes:

- **Time Complexity**: O((n+1)!) in worst case, O(n) in best case
- **Space Complexity**: O(1)
- **Use Case**: This algorithm is purely educational and should never be used in production code
- **Performance**: Extremely slow for any practical use - even small arrays can take a very long time to sort