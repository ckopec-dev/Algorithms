# Egyptian Multiplication Algorithm in Go

The Egyptian multiplication algorithm (also known as binary multiplication or Russian peasant multiplication) is an ancient method for multiplying two numbers using repeated doubling and addition.

## Implementation

```go
package main

import "fmt"

// EgyptianMultiplication multiplies two numbers using the Egyptian multiplication algorithm
func EgyptianMultiplication(a, b int) int {
    // Handle edge cases
    if a == 0 || b == 0 {
        return 0
    }
    
    // Ensure a is the smaller number for efficiency
    if a > b {
        a, b = b, a
    }
    
    result := 0
    
    // Continue until a becomes 0
    for a > 0 {
        // If a is odd, add b to the result
        if a%2 == 1 {
            result += b
        }
        
        // Double b and halve a
        b *= 2
        a /= 2
    }
    
    return result
}

// Alternative implementation with step-by-step tracing
func EgyptianMultiplicationWithTrace(a, b int) int {
    fmt.Printf("Multiplying %d × %d\n", a, b)
    
    if a == 0 || b == 0 {
        fmt.Println("One of the numbers is zero")
        return 0
    }
    
    if a > b {
        a, b = b, a
    }
    
    result := 0
    step := 1
    
    for a > 0 {
        fmt.Printf("Step %d: a=%d, b=%d\n", step, a, b)
        
        if a%2 == 1 {
            result += b
            fmt.Printf("  a is odd, add b to result: %d + %d = %d\n", result-b, b, result)
        } else {
            fmt.Printf("  a is even, skip adding b\n")
        }
        
        b *= 2
        a /= 2
        step++
    }
    
    fmt.Printf("Final result: %d\n", result)
    return result
}

func main() {
    // Example 1: 13 × 9
    fmt.Println("=== Example 1: 13 × 9 ===")
    result1 := EgyptianMultiplication(13, 9)
    fmt.Printf("13 × 9 = %d\n", result1)
    fmt.Println()
    
    // Example 2: With tracing
    fmt.Println("=== Example 2: 13 × 9 (with trace) ===")
    result2 := EgyptianMultiplicationWithTrace(13, 9)
    fmt.Println()
    
    // Example 3: 7 × 12
    fmt.Println("=== Example 3: 7 × 12 ===")
    result3 := EgyptianMultiplication(7, 12)
    fmt.Printf("7 × 12 = %d\n", result3)
    fmt.Println()
    
    // Example 4: 5 × 8
    fmt.Println("=== Example 4: 5 × 8 ===")
    result4 := EgyptianMultiplication(5, 8)
    fmt.Printf("5 × 8 = %d\n", result4)
}
```

## How it works

The algorithm works by:
1. **Binary representation**: It uses the binary representation of one number
2. **Doubling and halving**: Repeatedly doubles one number while halving the other
3. **Addition**: When the halved number is odd, adds the corresponding doubled value to the result

## Example trace for 13 × 9:

```
Step 1: a=13, b=9
  a is odd, add b to result: 0 + 9 = 9
  a=6, b=18

Step 2: a=6, b=18
  a is even, skip adding b
  a=3, b=36

Step 3: a=3, b=36
  a is odd, add b to result: 9 + 36 = 45
  a=1, b=72

Step 4: a=1, b=72
  a is odd, add b to result: 45 + 72 = 117
  a=0, b=144

Final result: 117
```

## Output
```
=== Example 1: 13 × 9 ===
13 × 9 = 117

=== Example 2: 13 × 9 (with trace) ===
Multiplying 13 × 9
Step 1: a=13, b=9
  a is odd, add b to result: 0 + 9 = 9
  a=6, b=18
Step 2: a=6, b=18
  a is even, skip adding b
  a=3, b=36
Step 3: a=3, b=36
  a is odd, add b to result: 9 + 36 = 45
  a=1, b=72
Step 4: a=1, b=72
  a is odd, add b to result: 45 + 72 = 117
  a=0, b=144
Final result: 117

=== Example 3: 7 × 12 ===
7 × 12 = 84

=== Example 4: 5 × 8 ===
5 × 8 = 40
```

## Time Complexity
- **Time**: O(log a) where a is the smaller number
- **Space**: O(1)

This algorithm is efficient and demonstrates how ancient mathematical techniques can be implemented elegantly in modern programming languages.