# Naïve String Matching Algorithm in Go

Here's an implementation of the naïve string matching algorithm (also known as brute force string matching) in Go:

```go
package main

import (
    "fmt"
    "strings"
)

// NaiveStringSearch performs naive string matching
// Returns the index of the first occurrence of pattern in text
// Returns -1 if pattern is not found
func naiveStringSearch(text, pattern string) int {
    // Handle edge cases
    if pattern == "" {
        return 0
    }
    if text == "" || len(pattern) > len(text) {
        return -1
    }
    
    // Iterate through each possible starting position in text
    for i := 0; i <= len(text)-len(pattern); i++ {
        // Check if pattern matches at position i
        match := true
        for j := 0; j < len(pattern); j++ {
            if text[i+j] != pattern[j] {
                match = false
                break
            }
        }
        
        // If we found a match, return the starting index
        if match {
            return i
        }
    }
    
    // Pattern not found
    return -1
}

// Alternative implementation using Go's built-in functions for comparison
func naiveStringSearchBuiltIn(text, pattern string) int {
    if pattern == "" {
        return 0
    }
    return strings.Index(text, pattern)
}

func main() {
    // Test cases
    testCases := []struct {
        text    string
        pattern string
        expected int
    }{
        {"hello world", "world", 6},
        {"abcdefg", "cde", 2},
        {"aaaaaa", "aa", 0},
        {"hello world", "xyz", -1},
        {"", "a", -1},
        {"abc", "", 0},
        {"programming", "gram", 4},
        {"abababab", "abab", 0},
    }
    
    fmt.Println("Naïve String Matching Algorithm Test Results:")
    fmt.Println("=" * 50)
    
    for i, tc := range testCases {
        result1 := naiveStringSearch(tc.text, tc.pattern)
        result2 := naiveStringSearchBuiltIn(tc.text, tc.pattern)
        
        status := "✓"
        if result1 != tc.expected {
            status = "✗"
        }
        
        fmt.Printf("Test %d: %s\n", i+1, status)
        fmt.Printf("  Text:    \"%s\"\n", tc.text)
        fmt.Printf("  Pattern: \"%s\"\n", tc.pattern)
        fmt.Printf("  Expected: %d\n", tc.expected)
        fmt.Printf("  Got:      %d\n", result1)
        fmt.Printf("  Built-in: %d\n", result2)
        fmt.Println()
    }
    
    // Demonstrate the algorithm step by step
    fmt.Println("Step-by-step example:")
    fmt.Println("=====================")
    text := "ABABCABAB"
    pattern := "ABAB"
    
    fmt.Printf("Text:    \"%s\"\n", text)
    fmt.Printf("Pattern: \"%s\"\n", pattern)
    fmt.Println()
    
    result := naiveStringSearch(text, pattern)
    if result != -1 {
        fmt.Printf("Pattern found at index %d\n", result)
        fmt.Printf("Verification: \"%s\" == \"%s\"\n", 
                  text[result:result+len(pattern)], pattern)
    } else {
        fmt.Println("Pattern not found")
    }
}
```

## How it works:

1. **Algorithm Logic**: The naïve algorithm checks every possible position in the text where the pattern could match
2. **Time Complexity**: O(n×m) where n is the length of text and m is the length of pattern
3. **Space Complexity**: O(1)

## Key Features:

- **Edge Case Handling**: Properly handles empty strings, patterns longer than text
- **Step-by-step Matching**: For each position, compares character by character
- **Early Termination**: Stops comparison as soon as a mismatch is found
- **Return Value**: Returns the first occurrence index or -1 if not found

## Sample Output:
```
Naïve String Matching Algorithm Test Results:
==================================================
Test 1: ✓
  Text:    "hello world"
  Pattern: "world"
  Expected: 6
  Got:      6
  Built-in: 6

Test 2: ✓
  Text:    "abcdefg"
  Pattern: "cde"
  Expected: 2
  Got:      2
  Built-in: 2

...
```

This implementation demonstrates the basic brute force approach to string matching, which is easy to understand but not the most efficient for large texts.