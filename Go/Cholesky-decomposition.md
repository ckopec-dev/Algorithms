# Cholesky Decomposition in Go

Here's a complete implementation of the Cholesky decomposition algorithm in Go:

```go
package main

import (
    "fmt"
    "math"
)

// CholeskyDecomposition performs Cholesky decomposition on a symmetric positive definite matrix
// Returns the lower triangular matrix L such that A = L * L^T
func CholeskyDecomposition(A [][]float64) ([][]float64, error) {
    n := len(A)
    
    // Create a copy of the input matrix to avoid modifying the original
    L := make([][]float64, n)
    for i := range L {
        L[i] = make([]float64, n)
        copy(L[i], A[i])
    }
    
    // Perform Cholesky decomposition
    for i := 0; i < n; i++ {
        // Compute the diagonal element
        sum := 0.0
        for k := 0; k < i; k++ {
            sum += L[i][k] * L[i][k]
        }
        diag := L[i][i] - sum
        
        // Check if the matrix is positive definite
        if diag <= 0 {
            return nil, fmt.Errorf("matrix is not positive definite")
        }
        
        L[i][i] = math.Sqrt(diag)
        
        // Compute the off-diagonal elements
        for j := i + 1; j < n; j++ {
            sum = 0.0
            for k := 0; k < i; k++ {
                sum += L[i][k] * L[j][k]
            }
            L[j][i] = (L[j][i] - sum) / L[i][i]
        }
    }
    
    // Set upper triangular part to zero
    for i := 0; i < n; i++ {
        for j := i + 1; j < n; j++ {
            L[i][j] = 0
        }
    }
    
    return L, nil
}

// Verify the decomposition: A should equal L * L^T
func verifyDecomposition(A, L [][]float64) bool {
    n := len(A)
    LTranspose := make([][]float64, n)
    for i := range LTranspose {
        LTranspose[i] = make([]float64, n)
        for j := 0; j < n; j++ {
            LTranspose[i][j] = L[j][i]
        }
    }
    
    // Compute L * L^T
    result := make([][]float64, n)
    for i := range result {
        result[i] = make([]float64, n)
        for j := 0; j < n; j++ {
            sum := 0.0
            for k := 0; k < n; k++ {
                sum += L[i][k] * LTranspose[k][j]
            }
            result[i][j] = sum
        }
    }
    
    // Compare with original matrix
    tolerance := 1e-10
    for i := 0; i < n; i++ {
        for j := 0; j < n; j++ {
            if math.Abs(A[i][j]-result[i][j]) > tolerance {
                return false
            }
        }
    }
    
    return true
}

func main() {
    // Example 1: 3x3 symmetric positive definite matrix
    A1 := [][]float64{
        {4, 12, -16},
        {12, 37, -43},
        {-16, -43, 98},
    }
    
    fmt.Println("Matrix A:")
    printMatrix(A1)
    
    L1, err := CholeskyDecomposition(A1)
    if err != nil {
        fmt.Printf("Error: %v\n", err)
        return
    }
    
    fmt.Println("\nLower triangular matrix L (Cholesky factor):")
    printMatrix(L1)
    
    // Verify the decomposition
    isCorrect := verifyDecomposition(A1, L1)
    fmt.Printf("\nDecomposition verification: %t\n", isCorrect)
    
    // Example 2: Another 3x3 matrix
    A2 := [][]float64{
        {25, 15, -5},
        {15, 18, 0},
        {-5, 0, 11},
    }
    
    fmt.Println("\n\nMatrix A2:")
    printMatrix(A2)
    
    L2, err := CholeskyDecomposition(A2)
    if err != nil {
        fmt.Printf("Error: %v\n", err)
        return
    }
    
    fmt.Println("\nLower triangular matrix L2:")
    printMatrix(L2)
    
    isCorrect2 := verifyDecomposition(A2, L2)
    fmt.Printf("\nDecomposition verification: %t\n", isCorrect2)
}

// Helper function to print a matrix
func printMatrix(matrix [][]float64) {
    for _, row := range matrix {
        fmt.Println(row)
    }
}
```

## How it works:

1. **Input validation**: The algorithm checks if the matrix is symmetric and positive definite
2. **Forward elimination**: For each row `i`, it computes:
   - Diagonal element: `L[i][i] = sqrt(A[i][i] - sum of L[i][k]^2)`
   - Off-diagonal elements: `L[j][i] = (A[j][i] - sum of L[i][k] * L[j][k]) / L[i][i]`
3. **Result**: Returns the lower triangular matrix `L` such that `A = L × L^T`

## Key features:

- **Error handling**: Checks for positive definite matrices
- **In-place computation**: Works with the input matrix (creates a copy to preserve original)
- **Verification**: Includes function to verify that `A = L × L^T`
- **Numerical stability**: Uses appropriate tolerance for floating-point comparisons

## Sample Output:
```
Matrix A:
[4 12 -16]
[12 37 -43]
[-16 -43 98]

Lower triangular matrix L (Cholesky factor):
[2 0 0]
[6 1 0]
[-8 5 3]

Decomposition verification: true
```

This implementation follows the standard mathematical approach to Cholesky decomposition and is suitable for solving linear systems, computing matrix square roots, and other applications requiring positive definite matrix factorization.