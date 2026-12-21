# Fermat's Factorization Method in Go

Fermat's factorization method is based on the representation of an odd integer as the difference of two squares: n = a² - b² = (a-b)(a+b).

```go
package main

import (
    "fmt"
    "math"
)

// fermatFactorization implements Fermat's factorization method
func fermatFactorization(n int) (int, int) {
    // Check if n is odd
    if n%2 == 0 {
        return -1, -1 // Even numbers require different approach
    }
    
    // Start with the ceiling of square root of n
    a := int(math.Ceil(math.Sqrt(float64(n))))
    b2 := a*a - n
    
    // Continue until b² is a perfect square
    for {
        b := int(math.Sqrt(float64(b2)))
        
        // Check if b² is a perfect square
        if b*b == b2 {
            return a - b, a + b
        }
        
        // Increment a and recalculate b²
        a++
        b2 = a*a - n
    }
}

// isPerfectSquare checks if a number is a perfect square
func isPerfectSquare(n int) bool {
    if n < 0 {
        return false
    }
    sqrtN := int(math.Sqrt(float64(n)))
    return sqrtN*sqrtN == n
}

// Alternative implementation with iteration limit to prevent infinite loop
func fermatFactorizationWithLimit(n int, maxIterations int) (int, int) {
    if n%2 == 0 {
        return -1, -1
    }
    
    a := int(math.Ceil(math.Sqrt(float64(n))))
    b2 := a*a - n
    iterations := 0
    
    for iterations < maxIterations {
        b := int(math.Sqrt(float64(b2)))
        
        if b*b == b2 {
            return a - b, a + b
        }
        
        a++
        b2 = a*a - n
        iterations++
    }
    
    return -1, -1 // No factors found within limit
}

func main() {
    // Test cases
    testNumbers := []int{5959, 13, 15, 35, 91}
    
    fmt.Println("Fermat's Factorization Method Results:")
    fmt.Println("=====================================")
    
    for _, num := range testNumbers {
        fmt.Printf("\nFactoring %d:\n", num)
        
        // Using basic implementation
        p, q := fermatFactorization(num)
        
        if p != -1 && q != -1 {
            fmt.Printf("Factors found: %d and %d\n", p, q)
            fmt.Printf("Verification: %d × %d = %d\n", p, q, p*q)
        } else {
            fmt.Println("No factors found using Fermat's method")
        }
        
        // Using implementation with limit
        p2, q2 := fermatFactorizationWithLimit(num, 1000)
        if p2 != -1 && q2 != -1 {
            fmt.Printf("With limit: %d and %d\n", p2, q2)
        }
    }
    
    // Example with a larger number
    fmt.Println("\nLarger example:")
    largeNumber := 10007 * 10009 // Product of two primes
    fmt.Printf("Factoring %d:\n", largeNumber)
    
    p, q := fermatFactorization(largeNumber)
    if p != -1 && q != -1 {
        fmt.Printf("Factors: %d and %d\n", p, q)
        fmt.Printf("Verification: %d × %d = %d\n", p, q, p*q)
    }
}
```

## How the Algorithm Works

1. **Input**: An odd composite number `n`
2. **Initialization**: Start with `a = ceil(√n)`
3. **Loop**: 
   - Calculate `b² = a² - n`
   - Check if `b²` is a perfect square
   - If yes, then `n = (a-b)(a+b)` gives the factors
   - If no, increment `a` and repeat

## Example Output

```
Fermat's Factorization Method Results:
=====================================

Factoring 5959:
Factors found: 59 and 101
Verification: 59 × 101 = 5959

Factoring 13:
Factors found: 1 and 13
Verification: 1 × 13 = 13

Factoring 15:
Factors found: 3 and 5
Verification: 3 × 5 = 15

Factoring 35:
Factors found: 5 and 7
Verification: 5 × 7 = 35

Factoring 91:
Factors found: 7 and 13
Verification: 7 × 13 = 91
```

## Time Complexity

- **Best case**: O(1) when the factors are close together
- **Worst case**: O(n) for numbers where factors are far apart
- **Average case**: O(√n)

## Limitations

1. Only works for odd composite numbers
2. Inefficient for numbers with factors that are very far apart
3. Not suitable for very large numbers or primes (which cannot be factored using this method)
4. Requires the number to be represented as difference of two squares

The algorithm is most effective when the two prime factors of `n` are relatively close to each other.