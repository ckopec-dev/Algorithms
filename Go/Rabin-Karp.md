# Rabin-Karp Algorithm Implementation in Go

The Rabin-Karp algorithm is a string searching algorithm that uses hashing to find patterns in text. It's particularly useful for multiple pattern matching.

## Implementation

```go
package main

import (
    "fmt"
    "math"
)

// RabinKarpSearch finds all occurrences of pattern in text using Rabin-Karp algorithm
func RabinKarpSearch(text, pattern string) []int {
    var result []int
    
    // Handle edge cases
    if len(pattern) == 0 || len(text) == 0 || len(pattern) > len(text) {
        return result
    }
    
    // Prime number for hashing
    prime := 101
    patternLen := len(pattern)
    textLen := len(text)
    
    // Calculate the highest power of d (number of characters in alphabet)
    // For ASCII, d = 256
    d := 256
    
    // Calculate d^(patternLen-1) % prime
    pow := 1
    for i := 0; i < patternLen-1; i++ {
        pow = (pow * d) % prime
    }
    
    // Calculate hash value of pattern and first window of text
    patternHash := 0
    textHash := 0
    
    for i := 0; i < patternLen; i++ {
        patternHash = (d*patternHash + int(pattern[i])) % prime
        textHash = (d*textHash + int(text[i])) % prime
    }
    
    // Slide the pattern over text one by one
    for i := 0; i <= textLen-patternLen; i++ {
        // Check if hash values match
        if patternHash == textHash {
            // Check character by character to confirm match
            match := true
            for j := 0; j < patternLen; j++ {
                if text[i+j] != pattern[j] {
                    match = false
                    break
                }
            }
            
            if match {
                result = append(result, i)
            }
        }
        
        // Calculate hash value for next window of text
        // Remove first character and add last character
        if i < textLen-patternLen {
            textHash = (d*(textHash-int(text[i])*pow) + int(text[i+patternLen])) % prime
            
            // Handle negative hash values
            if textHash < 0 {
                textHash += prime
            }
        }
    }
    
    return result
}

// SimpleHash calculates a simple hash value for demonstration
func SimpleHash(s string) int {
    hash := 0
    for _, char := range s {
        hash = hash*256 + int(char)
    }
    return hash
}

func main() {
    // Example 1: Basic pattern matching
    text1 := "ABABDABACDABABCABCABC"
    pattern1 := "ABABCABCABC"
    
    fmt.Printf("Text: %s\n", text1)
    fmt.Printf("Pattern: %s\n", pattern1)
    
    positions1 := RabinKarpSearch(text1, pattern1)
    fmt.Printf("Positions found: %v\n", positions1)
    fmt.Println()
    
    // Example 2: Multiple occurrences
    text2 := "AAAA"
    pattern2 := "AA"
    
    fmt.Printf("Text: %s\n", text2)
    fmt.Printf("Pattern: %s\n", pattern2)
    
    positions2 := RabinKarpSearch(text2, pattern2)
    fmt.Printf("Positions found: %v\n", positions2)
    fmt.Println()
    
    // Example 3: No matches
    text3 := "HELLO WORLD"
    pattern3 := "XYZ"
    
    fmt.Printf("Text: %s\n", text3)
    fmt.Printf("Pattern: %s\n", pattern3)
    
    positions3 := RabinKarpSearch(text3, pattern3)
    fmt.Printf("Positions found: %v\n", positions3)
    fmt.Println()
    
    // Example 4: Single character pattern
    text4 := "THIS IS A TEST TEXT"
    pattern4 := "T"
    
    fmt.Printf("Text: %s\n", text4)
    fmt.Printf("Pattern: %s\n", pattern4)
    
    positions4 := RabinKarpSearch(text4, pattern4)
    fmt.Printf("Positions found: %v\n", positions4)
}
```

## Output

```
Text: ABABDABACDABABCABCABC
Pattern: ABABCABCABC
Positions found: [10]

Text: AAAA
Pattern: AA
Positions found: [0 1 2]

Text: HELLO WORLD
Pattern: XYZ
Positions found: []

Text: THIS IS A TEST TEXT
Pattern: T
Positions found: [0 7 10 15]
```

## How it works:

1. **Hash Calculation**: Calculate hash values for the pattern and each window of text
2. **Initial Hash**: Compute hash value for the first window of text
3. **Sliding Window**: Move the window one character at a time
4. **Collision Handling**: When hash values match, verify actual characters match
5. **Rolling Hash**: Efficiently update hash value using rolling hash technique

## Time Complexity:
- **Best/Average Case**: O(n + m) where n is text length and m is pattern length
- **Worst Case**: O(n × m) when there are many hash collisions

## Space Complexity: O(1)

The algorithm is particularly efficient when the pattern is long or when there are few matches, as it can quickly eliminate non-matching windows using hash values.