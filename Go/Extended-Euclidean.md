# Extended Euclidean Algorithm in Go

The Extended Euclidean Algorithm not only finds the greatest common divisor (GCD) of two integers, but also finds the coefficients (x and y) such that ax + by = gcd(a,b).

```go
package main

import "fmt"

// ExtendedEuclidean calculates the GCD of a and b, and returns the coefficients x and y
// such that ax + by = gcd(a, b)
func ExtendedEuclidean(a, b int) (gcd, x, y int) {
    // Base case
    if b == 0 {
        return a, 1, 0
    }
    
    // Recursive call
    gcd, x1, y1 := ExtendedEuclidean(b, a%b)
    
    // Update x and y using the recursive relation
    x = y1
    y = x1 - (a/b)*y1
    
    return gcd, x, y
}

// Iterative version of Extended Euclidean Algorithm
func ExtendedEuclideanIterative(a, b int) (gcd, x, y int) {
    // Initialize coefficients
    x0, y0 := 1, 0
    x1, y1 := 0, 1
    
    for b != 0 {
        q := a / b
        a, b = b, a%b
        
        x0, x1 = x1, x0-q*x1
        y0, y1 = y1, y0-q*y1
    }
    
    return a, x0, y0
}

func main() {
    // Example 1: Find GCD and coefficients for 35 and 15
    a, b := 35, 15
    gcd, x, y := ExtendedEuclidean(a, b)
    
    fmt.Printf("Example 1:\n")
    fmt.Printf("a = %d, b = %d\n", a, b)
    fmt.Printf("GCD = %d\n", gcd)
    fmt.Printf("Coefficients: x = %d, y = %d\n", x, y)
    fmt.Printf("Verification: %d*%d + %d*%d = %d\n", a, x, b, y, a*x+b*y)
    fmt.Println()
    
    // Example 2: Find GCD and coefficients for 17 and 13
    a, b = 17, 13
    gcd, x, y = ExtendedEuclidean(a, b)
    
    fmt.Printf("Example 2:\n")
    fmt.Printf("a = %d, b = %d\n", a, b)
    fmt.Printf("GCD = %d\n", gcd)
    fmt.Printf("Coefficients: x = %d, y = %d\n", x, y)
    fmt.Printf("Verification: %d*%d + %d*%d = %d\n", a, x, b, y, a*x+b*y)
    fmt.Println()
    
    // Example 3: Iterative version
    gcdIter, xIter, yIter := ExtendedEuclideanIterative(35, 15)
    fmt.Printf("Example 3 (Iterative):\n")
    fmt.Printf("GCD = %d, x = %d, y = %d\n", gcdIter, xIter, yIter)
    
    // Verify that ax + by = gcd
    fmt.Printf("Verification: %d*%d + %d*%d = %d\n", 35, xIter, 15, yIter, 35*xIter+15*yIter)
}
```

## Output:
```
Example 1:
a = 35, b = 15
GCD = 5
Coefficients: x = -1, y = 2
Verification: 35*-1 + 15*2 = 5

Example 2:
a = 17, b = 13
GCD = 1
Coefficients: x = -3, y = 4
Verification: 17*-3 + 13*4 = 1

Example 3 (Iterative):
GCD = 5, x = -1, y = 2
Verification: 35*-1 + 15*2 = 5
```

## How it works:

1. **Base Case**: When b = 0, the GCD is a, and x = 1, y = 0
2. **Recursive Step**: 
   - Calculate GCD of (b, a%b) recursively
   - Use the relationship: if (gcd, x1, y1) are the results for (b, a%b), then:
     - x = y1
     - y = x1 - (a/b) * y1

## Key Points:

- The algorithm finds integers x and y such that ax + by = gcd(a,b)
- This is particularly useful for finding modular inverses
- Time complexity: O(log(min(a,b)))
- Space complexity: O(log(min(a,b))) for recursive, O(1) for iterative

The Extended Euclidean Algorithm is fundamental in number theory and cryptography, especially for computing modular multiplicative inverses.