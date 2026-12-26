# Longest Common Subsequence (LCS) Algorithm in Go

Here's a complete implementation of the LCS algorithm using dynamic programming in Go:

```go
package main

import (
    "fmt"
    "max"
)

// lcsLength calculates the length of the longest common subsequence
func lcsLength(x, y string) int {
    m, n := len(x), len(y)
    
    // Create a 2D DP table
    dp := make([][]int, m+1)
    for i := range dp {
        dp[i] = make([]int, n+1)
    }
    
    // Fill the DP table
    for i := 1; i <= m; i++ {
        for j := 1; j <= n; j++ {
            if x[i-1] == y[j-1] {
                dp[i][j] = dp[i-1][j-1] + 1
            } else {
                dp[i][j] = max(dp[i-1][j], dp[i][j-1])
            }
        }
    }
    
    return dp[m][n]
}

// lcsString returns the actual longest common subsequence string
func lcsString(x, y string) string {
    m, n := len(x), len(y)
    
    // Create a 2D DP table
    dp := make([][]int, m+1)
    for i := range dp {
        dp[i] = make([]int, n+1)
    }
    
    // Fill the DP table
    for i := 1; i <= m; i++ {
        for j := 1; j <= n; j++ {
            if x[i-1] == y[j-1] {
                dp[i][j] = dp[i-1][j-1] + 1
            } else {
                dp[i][j] = max(dp[i-1][j], dp[i][j-1])
            }
        }
    }
    
    // Backtrack to find the actual LCS string
    lcs := make([]byte, 0, dp[m][n])
    i, j := m, n
    
    for i > 0 && j > 0 {
        if x[i-1] == y[j-1] {
            lcs = append(lcs, x[i-1])
            i--
            j--
        } else if dp[i-1][j] > dp[i][j-1] {
            i--
        } else {
            j--
        }
    }
    
    // Reverse the string since we built it backwards
    for i, j := 0, len(lcs)-1; i < j; i, j = i+1, j-1 {
        lcs[i], lcs[j] = lcs[j], lcs[i]
    }
    
    return string(lcs)
}

// max returns the maximum of two integers
func max(a, b int) int {
    if a > b {
        return a
    }
    return b
}

func main() {
    // Example 1
    str1 := "ABCDGH"
    str2 := "AEDFHR"
    
    fmt.Printf("String 1: %s\n", str1)
    fmt.Printf("String 2: %s\n", str2)
    fmt.Printf("LCS Length: %d\n", lcsLength(str1, str2))
    fmt.Printf("LCS String: %s\n\n", lcsString(str1, str2))
    
    // Example 2
    str3 := "AGGTAB"
    str4 := "GXTXAYB"
    
    fmt.Printf("String 1: %s\n", str3)
    fmt.Printf("String 2: %s\n", str4)
    fmt.Printf("LCS Length: %d\n", lcsLength(str3, str4))
    fmt.Printf("LCS String: %s\n\n", lcsString(str3, str4))
    
    // Example 3 - Empty strings
    str5 := ""
    str6 := "ABC"
    
    fmt.Printf("String 1: %s\n", str5)
    fmt.Printf("String 2: %s\n", str6)
    fmt.Printf("LCS Length: %d\n", lcsLength(str5, str6))
    fmt.Printf("LCS String: %s\n", lcsString(str5, str6))
}
```

## Output:
```
String 1: ABCDGH
String 2: AEDFHR
LCS Length: 3
LCS String: ADH

String 1: AGGTAB
String 2: GXTXAYB
LCS Length: 4
LCS String: GTAB

String 1: 
String 2: ABC
LCS Length: 0
LCS String: 
```

## Algorithm Explanation:

### Time Complexity: O(m × n)
### Space Complexity: O(m × n)

**How it works:**

1. **Dynamic Programming Table**: Create a 2D table `dp` where `dp[i][j]` represents the length of LCS for substrings `x[0:i]` and `y[0:j]`

2. **Fill the Table**: 
   - If characters match (`x[i-1] == y[j-1]`): `dp[i][j] = dp[i-1][j-1] + 1`
   - If they don't match: `dp[i][j] = max(dp[i-1][j], dp[i][j-1])`

3. **Backtrack**: To find the actual LCS string, trace back through the table from `dp[m][n]` to `dp[0][0]`

4. **Reconstruction**: Build the LCS string by following the path where characters matched

The algorithm correctly handles edge cases like empty strings and provides both the length and the actual subsequence as output.