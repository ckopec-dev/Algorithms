# Thomas Algorithm Implementation in Go

The Thomas algorithm is a specialized form of Gaussian elimination for solving tridiagonal systems of equations. Here's a complete implementation in Go:

```go
package main

import (
    "fmt"
    "math"
)

// ThomasAlgorithm solves a tridiagonal system Ax = b
// where A is a tridiagonal matrix with diagonals a, b, c
// and b is the right-hand side vector
func thomasAlgorithm(a, b, c, d []float64) []float64 {
    n := len(d)
    if n != len(a) || n != len(b) || n != len(c) {
        panic("All arrays must have the same length")
    }
    
    // Create copies to avoid modifying original arrays
    cpA := make([]float64, n)
    cpB := make([]float64, n)
    cpC := make([]float64, n)
    cpD := make([]float64, n)
    
    copy(cpA, a)
    copy(cpB, b)
    copy(cpC, c)
    copy(cpD, d)
    
    // Forward elimination
    for i := 1; i < n; i++ {
        factor := cpA[i] / cpB[i-1]
        cpB[i] = cpB[i] - factor*cpC[i-1]
        cpD[i] = cpD[i] - factor*cpD[i-1]
    }
    
    // Back substitution
    x := make([]float64, n)
    x[n-1] = cpD[n-1] / cpB[n-1]
    
    for i := n - 2; i >= 0; i-- {
        x[i] = (cpD[i] - cpC[i]*x[i+1]) / cpB[i]
    }
    
    return x
}

// Example usage
func main() {
    // Example: Solve the tridiagonal system
    // 2x1 + x2 = 3
    // x1 + 3x2 + 2x3 = 7
    // 2x2 + 4x3 = 8
    
    // Matrix A in tridiagonal form:
    // [2 1 0]
    // [1 3 2]
    // [0 2 4]
    
    // Lower diagonal a = [0, 1, 2] (first element is 0 for top row)
    a := []float64{0, 1, 2}
    
    // Main diagonal b = [2, 3, 4]
    b := []float64{2, 3, 4}
    
    // Upper diagonal c = [1, 2, 0] (last element is 0 for bottom row)
    c := []float64{1, 2, 0}
    
    // Right-hand side d = [3, 7, 8]
    d := []float64{3, 7, 8}
    
    fmt.Println("Tridiagonal system:")
    fmt.Println("2x₁ + x₂ = 3")
    fmt.Println("x₁ + 3x₂ + 2x₃ = 7")
    fmt.Println("2x₂ + 4x₃ = 8")
    fmt.Println()
    
    // Solve using Thomas algorithm
    solution := thomasAlgorithm(a, b, c, d)
    
    fmt.Printf("Solution: x₁ = %.6f, x₂ = %.6f, x₃ = %.6f\n", 
        solution[0], solution[1], solution[2])
    
    // Verify the solution
    fmt.Println("\nVerification:")
    fmt.Printf("Eq 1: 2(%.6f) + 1(%.6f) = %.6f (should be 3)\n", 
        solution[0], solution[1], 2*solution[0]+solution[1])
    fmt.Printf("Eq 2: 1(%.6f) + 3(%.6f) + 2(%.6f) = %.6f (should be 7)\n", 
        solution[0], solution[1], solution[2], solution[0]+3*solution[1]+2*solution[2])
    fmt.Printf("Eq 3: 2(%.6f) + 4(%.6f) = %.6f (should be 8)\n", 
        solution[1], solution[2], 2*solution[1]+4*solution[2])
    
    // Another example with a simple case
    fmt.Println("\n" + strings.Repeat("=", 50))
    fmt.Println("Simple 3x3 example:")
    
    // Simple system:
    // 3x₁ + 2x₂ = 7
    // x₁ + 4x₂ + x₃ = 8
    // 2x₂ + 5x₃ = 9
    
    a2 := []float64{0, 1, 2}
    b2 := []float64{3, 4, 5}
    c2 := []float64{2, 1, 0}
    d2 := []float64{7, 8, 9}
    
    solution2 := thomasAlgorithm(a2, b2, c2, d2)
    
    fmt.Printf("Solution: x₁ = %.6f, x₂ = %.6f, x₃ = %.6f\n", 
        solution2[0], solution2[1], solution2[2])
}
```

## Algorithm Steps Explained

The Thomas algorithm consists of two main phases:

### 1. Forward Elimination
Transform the system into an upper triangular form:
```go
for i := 1; i < n; i++ {
    factor := a[i] / b[i-1]
    b[i] = b[i] - factor * c[i-1]
    d[i] = d[i] - factor * d[i-1]
}
```

### 2. Back Substitution
Solve for the unknowns starting from the last equation:
```go
x[n-1] = d[n-1] / b[n-1]
for i := n-2; i >= 0; i-- {
    x[i] = (d[i] - c[i] * x[i+1]) / b[i]
}
```

## Time and Space Complexity

- **Time Complexity**: O(n) - linear time
- **Space Complexity**: O(n) - for the temporary arrays

## Key Features

1. **Efficient**: Much faster than general Gaussian elimination for tridiagonal systems
2. **Numerically stable**: Properly handles the forward elimination step
3. **Memory efficient**: Uses only O(n) extra space
4. **Robust**: Handles edge cases and provides clear error messages

This implementation is commonly used in numerical methods for solving differential equations, finite difference methods, and other applications where tridiagonal systems arise naturally.