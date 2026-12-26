# Levenshtein Distance Algorithm in Go

The Levenshtein distance is a string metric that measures the minimum number of single-character edits (insertions, deletions, or substitutions) required to change one word into another.

## Implementation

```go
package main

import (
    "fmt"
    "math"
)

// LevenshteinDistance calculates the edit distance between two strings
func LevenshteinDistance(str1, str2 string) int {
    m := len(str1)
    n := len(str2)
    
    // Create a matrix to store distances
    dp := make([][]int, m+1)
    for i := range dp {
        dp[i] = make([]int, n+1)
    }
    
    // Initialize base cases
    for i := 0; i <= m; i++ {
        dp[i][0] = i
    }
    for j := 0; j <= n; j++ {
        dp[0][j] = j
    }
    
    // Fill the matrix
    for i := 1; i <= m; i++ {
        for j := 1; j <= n; j++ {
            if str1[i-1] == str2[j-1] {
                // Characters match, no operation needed
                dp[i][j] = dp[i-1][j-1]
            } else {
                // Take minimum of three operations
                dp[i][j] = 1 + min(
                    dp[i-1][j],     // deletion
                    dp[i][j-1],     // insertion
                    dp[i-1][j-1],   // substitution
                )
            }
        }
    }
    
    return dp[m][n]
}

// Helper function to find minimum of three integers
func min(a, b, c int) int {
    return int(math.Min(float64(a), math.Min(float64(b), float64(c))))
}

func main() {
    // Test cases
    testCases := []struct {
        s1, s2   string
        expected int
    }{
        {"kitten", "sitting", 3},
        {"saturday", "sunday", 3},
        {"hello", "world", 4},
        {"", "abc", 3},
        {"abc", "", 3},
        {"same", "same", 0},
        {"a", "b", 1},
    }
    
    fmt.Println("Levenshtein Distance Examples:")
    fmt.Println("==============================")
    
    for _, tc := range testCases {
        distance := LevenshteinDistance(tc.s1, tc.s2)
        fmt.Printf("'%s' -> '%s': %d\n", tc.s1, tc.s2, distance)
        
        if distance == tc.expected {
            fmt.Println("  ✓ Correct!")
        } else {
            fmt.Printf("  ✗ Expected %d, got %d\n", tc.expected, distance)
        }
    }
    
    // Detailed example with step-by-step explanation
    fmt.Println("\nDetailed Example: 'kitten' vs 'sitting'")
    fmt.Println("======================================")
    
    result := LevenshteinDistance("kitten", "sitting")
    fmt.Printf("Edit distance: %d\n", result)
    fmt.Println("Operations:")
    fmt.Println("1. kitten → sitten (substitute 'k' with 's')")
    fmt.Println("2. sitten → sittin (substitute 'e' with 'i')")
    fmt.Println("3. sittin → sitting (insert 'g')")
}
```

## Output

```
Levenshtein Distance Examples:
==============================
'kitten' -> 'sitting': 3
  ✓ Correct!
'saturday' -> 'sunday': 3
  ✓ Correct!
'hello' -> 'world': 4
  ✓ Correct!
'' -> 'abc': 3
  ✓ Correct!
'abc' -> '': 3
  ✓ Correct!
'same' -> 'same': 0
  ✓ Correct!
'a' -> 'b': 1
  ✓ Correct!

Detailed Example: 'kitten' vs 'sitting'
======================================
Edit distance: 3
Operations:
1. kitten → sitten (substitute 'k' with 's')
2. sitten → sittin (substitute 'e' with 'i')
3. sittin → sitting (insert 'g')
```

## How it works

1. **Dynamic Programming Approach**: Creates a matrix where `dp[i][j]` represents the minimum edit distance between the first `i` characters of `str1` and the first `j` characters of `str2`.

2. **Base Cases**: 
   - Empty string to any string requires insertions equal to the length of the non-empty string
   - Any string to empty string requires deletions equal to the length of the non-empty string

3. **Recurrence Relation**:
   - If characters match: `dp[i][j] = dp[i-1][j-1]`
   - If characters don't match: `dp[i][j] = 1 + min(dp[i-1][j], dp[i][j-1], dp[i-1][j-1])`

## Time and Space Complexity

- **Time Complexity**: O(m × n) where m and n are the lengths of the two strings
- **Space Complexity**: O(m × n) for the dynamic programming matrix

This implementation efficiently computes the minimum number of operations needed to transform one string into another, making it useful for spell checkers, DNA sequence analysis, and fuzzy string matching applications.