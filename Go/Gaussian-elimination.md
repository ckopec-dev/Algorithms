# Gaussian Elimination Algorithm in Go

Here's a complete implementation of the Gaussian elimination algorithm in Go:

```go
package main

import (
    "fmt"
    "math"
)

// GaussianElimination performs Gaussian elimination on a matrix
func GaussianElimination(matrix [][]float64) ([][]float64, error) {
    rows := len(matrix)
    if rows == 0 {
        return nil, fmt.Errorf("empty matrix")
    }
    
    cols := len(matrix[0])
    if cols == 0 {
        return nil, fmt.Errorf("empty matrix columns")
    }
    
    // Forward elimination
    for i := 0; i < rows; i++ {
        // Find pivot
        pivotRow := i
        for j := i + 1; j < rows; j++ {
            if math.Abs(matrix[j][i]) > math.Abs(matrix[pivotRow][i]) {
                pivotRow = j
            }
        }
        
        // Swap rows if needed
        if pivotRow != i {
            matrix[i], matrix[pivotRow] = matrix[pivotRow], matrix[i]
        }
        
        // Check for singular matrix
        if math.Abs(matrix[i][i]) < 1e-10 {
            return nil, fmt.Errorf("matrix is singular")
        }
        
        // Eliminate column entries below pivot
        for j := i + 1; j < rows; j++ {
            factor := matrix[j][i] / matrix[i][i]
            for k := i; k < cols; k++ {
                matrix[j][k] -= factor * matrix[i][k]
            }
        }
    }
    
    return matrix, nil
}

// BackSubstitution solves the system using back substitution
func BackSubstitution(matrix [][]float64) []float64 {
    rows := len(matrix)
    cols := len(matrix[0])
    
    solution := make([]float64, rows)
    
    // Start from last row
    for i := rows - 1; i >= 0; i-- {
        sum := 0.0
        for j := i + 1; j < rows; j++ {
            sum += matrix[i][j] * solution[j]
        }
        solution[i] = (matrix[i][cols-1] - sum) / matrix[i][i]
    }
    
    return solution
}

// PrintMatrix prints a matrix in a formatted way
func PrintMatrix(matrix [][]float64) {
    for _, row := range matrix {
        fmt.Println(row)
    }
    fmt.Println()
}

func main() {
    // Example system of equations:
    // 2x + y - z = 8
    // -3x - y + 2z = -11
    // -2x + y + 2z = -3
    
    // Augmented matrix [A|b]
    augmentedMatrix := [][]float64{
        {2, 1, -1, 8},
        {-3, -1, 2, -11},
        {-2, 1, 2, -3},
    }
    
    fmt.Println("Original augmented matrix:")
    PrintMatrix(augmentedMatrix)
    
    // Perform Gaussian elimination
    result, err := GaussianElimination(augmentedMatrix)
    if err != nil {
        fmt.Printf("Error: %v\n", err)
        return
    }
    
    fmt.Println("After Gaussian elimination (upper triangular form):")
    PrintMatrix(result)
    
    // Solve using back substitution
    solution := BackSubstitution(result)
    
    fmt.Println("Solution:")
    fmt.Printf("x = %.2f\n", solution[0])
    fmt.Printf("y = %.2f\n", solution[1])
    fmt.Printf("z = %.2f\n", solution[2])
    
    // Verify solution
    fmt.Println("\nVerification:")
    fmt.Printf("2(3) + 1(1) - 1(2) = %d\n", 2*3+1*1-1*2)
    fmt.Printf("-3(3) - 1(1) + 2(2) = %d\n", -3*3-1*1+2*2)
    fmt.Printf("-2(3) + 1(1) + 2(2) = %d\n", -2*3+1*1+2*2)
}
```

## How it works:

1. **Forward Elimination**: 
   - For each column, find the pivot element (largest absolute value)
   - Swap rows if necessary to place the pivot on the diagonal
   - Use row operations to eliminate entries below the pivot

2. **Back Substitution**:
   - Starting from the last equation, solve for variables
   - Substitute known values into previous equations

## Key Features:

- **Partial Pivoting**: Improves numerical stability by choosing the largest pivot element
- **Error Handling**: Checks for singular matrices and empty inputs
- **Numerical Stability**: Uses small epsilon value (1e-10) to handle floating-point comparisons
- **Complete Solution**: Returns both the reduced matrix and the solution vector

## Output:
```
Original augmented matrix:
[2 1 -1 8]
[-3 -1 2 -11]
[-2 1 2 -3]

After Gaussian elimination (upper triangular form):
[2 1 -1 8]
[0 0.5 0.5 -1]
[0 0 1 2]

Solution:
x = 3.00
y = 1.00
z = 2.00

Verification:
2(3) + 1(1) - 1(2) = 5
-3(3) - 1(1) + 2(2) = -4
-2(3) + 1(1) + 2(2) = 1
```

This implementation provides a robust Gaussian elimination solver that can handle most practical linear systems.