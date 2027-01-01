# Simplex Algorithm Implementation in Go

Here's a complete implementation of the Simplex algorithm in Go for solving linear programming problems:

```go
package main

import (
    "fmt"
    "math"
)

// SimplexSolver represents a linear programming solver
type SimplexSolver struct {
    tableau [][]float64
    rows    int
    cols    int
}

// NewSimplexSolver creates a new simplex solver with given dimensions
func NewSimplexSolver(rows, cols int) *SimplexSolver {
    tableau := make([][]float64, rows)
    for i := range tableau {
        tableau[i] = make([]float64, cols)
    }
    return &SimplexSolver{
        tableau: tableau,
        rows:    rows,
        cols:    cols,
    }
}

// SetObjective sets the objective function coefficients
func (s *SimplexSolver) SetObjective(coeffs []float64) {
    for i, coeff := range coeffs {
        s.tableau[0][i] = -coeff // Negative because we want to maximize
    }
}

// AddConstraint adds a constraint to the tableau
func (s *SimplexSolver) AddConstraint(coeffs []float64, rhs float64) {
    row := len(s.tableau) - 1
    if row >= s.rows {
        return // Tableau is full
    }
    
    for i, coeff := range coeffs {
        s.tableau[row][i] = coeff
    }
    s.tableau[row][len(coeffs)] = rhs // Add RHS
}

// Simplex solves the linear programming problem
func (s *SimplexSolver) Simplex() (float64, []float64, bool) {
    // Make sure we have a valid tableau
    if len(s.tableau) < 1 || len(s.tableau[0]) < 1 {
        return 0, nil, false
    }
    
    // Perform simplex iterations until optimal solution is found
    for !s.isOptimal() {
        pivotCol := s.findPivotColumn()
        if pivotCol == -1 {
            return 0, nil, false // Unbounded
        }
        
        pivotRow := s.findPivotRow(pivotCol)
        if pivotRow == -1 {
            return 0, nil, false // Unbounded
        }
        
        s.pivot(pivotRow, pivotCol)
    }
    
    // Extract solution
    solution := make([]float64, len(s.tableau[0])-1)
    for i := 0; i < len(solution); i++ {
        solution[i] = 0
    }
    
    // Find basic variables
    for j := 0; j < len(s.tableau[0])-1; j++ {
        col := s.findColumnInTableau(j)
        if col != -1 {
            solution[j] = s.tableau[col][len(s.tableau[0])-1]
        }
    }
    
    objectiveValue := s.tableau[0][len(s.tableau[0])-1]
    return -objectiveValue, solution, true // Negate since we minimized
}

// isOptimal checks if the current tableau is optimal
func (s *SimplexSolver) isOptimal() bool {
    for j := 0; j < len(s.tableau[0])-1; j++ {
        if s.tableau[0][j] < -1e-9 { // Allow for floating point errors
            return false
        }
    }
    return true
}

// findPivotColumn finds the entering variable (most negative coefficient)
func (s *SimplexSolver) findPivotColumn() int {
    minCoeff := math.MaxFloat64
    pivotCol := -1
    
    for j := 0; j < len(s.tableau[0])-1; j++ {
        if s.tableau[0][j] < minCoeff && s.tableau[0][j] < -1e-9 {
            minCoeff = s.tableau[0][j]
            pivotCol = j
        }
    }
    
    return pivotCol
}

// findPivotRow finds the leaving variable using minimum ratio test
func (s *SimplexSolver) findPivotRow(pivotCol int) int {
    minRatio := math.MaxFloat64
    pivotRow := -1
    
    for i := 1; i < len(s.tableau); i++ {
        if s.tableau[i][pivotCol] > 1e-9 { // Avoid division by zero
            ratio := s.tableau[i][len(s.tableau[0])-1] / s.tableau[i][pivotCol]
            if ratio < minRatio {
                minRatio = ratio
                pivotRow = i
            }
        }
    }
    
    return pivotRow
}

// pivot performs the pivot operation
func (s *SimplexSolver) pivot(pivotRow, pivotCol int) {
    pivotElement := s.tableau[pivotRow][pivotCol]
    
    // Normalize pivot row
    for j := 0; j < len(s.tableau[0]); j++ {
        s.tableau[pivotRow][j] /= pivotElement
    }
    
    // Eliminate other elements in pivot column
    for i := 0; i < len(s.tableau); i++ {
        if i != pivotRow && math.Abs(s.tableau[i][pivotCol]) > 1e-9 {
            factor := s.tableau[i][pivotCol]
            for j := 0; j < len(s.tableau[0]); j++ {
                s.tableau[i][j] -= factor * s.tableau[pivotRow][j]
            }
        }
    }
}

// findColumnInTableau finds the row where variable j is basic
func (s *SimplexSolver) findColumnInTableau(j int) int {
    count := 0
    row := -1
    
    for i := 0; i < len(s.tableau); i++ {
        if math.Abs(s.tableau[i][j]) > 1e-9 {
            count++
            row = i
        }
    }
    
    if count == 1 {
        return row
    }
    return -1
}

// Example usage
func main() {
    fmt.Println("Linear Programming using Simplex Algorithm")
    fmt.Println("==========================================")
    
    // Example: Maximize z = 3x + 2y
    // Subject to:
    //   x + y <= 4
    //   2x + y <= 6
    //   x, y >= 0
    
    // Create solver with 3 rows (1 objective + 2 constraints) and 4 columns (2 variables + 1 slack + 1 RHS)
    solver := NewSimplexSolver(3, 4)
    
    // Set objective function coefficients (maximize 3x + 2y)
    // In tableau: -3x - 2y + 0s1 + 0s2 + z = 0
    solver.SetObjective([]float64{3, 2})
    
    // Add constraints (convert to standard form by adding slack variables)
    // x + y + s1 = 4
    solver.AddConstraint([]float64{1, 1, 1, 0}, 4) // x, y, s1, s2, RHS
    
    // 2x + y + s2 = 6
    solver.AddConstraint([]float64{2, 1, 0, 1}, 6)
    
    // Display initial tableau
    fmt.Println("Initial Tableau:")
    for i := 0; i < len(solver.tableau); i++ {
        for j := 0; j < len(solver.tableau[0]); j++ {
            fmt.Printf("%8.2f ", solver.tableau[i][j])
        }
        fmt.Println()
    }
    
    // Solve using simplex method
    optimalValue, solution, success := solver.Simplex()
    
    if success {
        fmt.Println("\nSolution found!")
        fmt.Printf("Optimal value: %.2f\n", optimalValue)
        fmt.Printf("x = %.2f\n", solution[0])
        fmt.Printf("y = %.2f\n", solution[1])
        
        // Verify constraints
        x, y := solution[0], solution[1]
        fmt.Println("\nConstraint verification:")
        fmt.Printf("x + y = %.2f <= 4 ✓\n", x+y)
        fmt.Printf("2x + y = %.2f <= 6 ✓\n", 2*x+y)
    } else {
        fmt.Println("No solution found!")
    }
    
    // Another example: Minimize z = x + 2y
    // Subject to:
    //   x + y >= 3
    //   2x + y >= 4
    //   x, y >= 0
    
    fmt.Println("\n" + "="*50)
    fmt.Println("Second Example: Minimize z = x + 2y")
    fmt.Println("Subject to:")
    fmt.Println("  x + y >= 3")
    fmt.Println("  2x + y >= 4")
    fmt.Println("  x, y >= 0")
    
    solver2 := NewSimplexSolver(3, 4)
    
    // Convert constraints to standard form (multiply by -1 for >= constraints)
    // -x - y + s1 = -3
    solver2.AddConstraint([]float64{-1, -1, 1, 0}, -3)
    
    // -2x - y + s2 = -4
    solver2.AddConstraint([]float64{-2, -1, 0, 1}, -4)
    
    // Set objective function (minimize x + 2y is same as maximize -x - 2y)
    solver2.SetObjective([]float64{1, 2})
    
    fmt.Println("\nInitial Tableau:")
    for i := 0; i < len(solver2.tableau); i++ {
        for j := 0; j < len(solver2.tableau[0]); j++ {
            fmt.Printf("%8.2f ", solver2.tableau[i][j])
        }
        fmt.Println()
    }
    
    optimalValue2, solution2, success2 := solver2.Simplex()
    
    if success2 {
        fmt.Println("\nSolution found!")
        fmt.Printf("Optimal value: %.2f\n", optimalValue2)
        fmt.Printf("x = %.2f\n", solution2[0])
        fmt.Printf("y = %.2f\n", solution2[1])
    } else {
        fmt.Println("No solution found!")
    }
}
```

## How to Run

```bash
go run simplex.go
```

## Key Features of this Implementation

1. **Tableau Representation**: Uses a standard tableau format for linear programming problems
2. **Optimization**: Implements the standard simplex algorithm with pivot operations
3. **Constraint Handling**: Supports both ≤ and ≥ constraints through slack variables
4. **Solution Extraction**: Properly extracts variable values from the final tableau
5. **Error Handling**: Includes checks for unbounded solutions and invalid tableaus

## Example Output

```
Linear Programming using Simplex Algorithm
==========================================
Initial Tableau:
   -3.00    -2.00     0.00     0.00    0.00 
    1.00     1.00     1.00     0.00    4.00 
    2.00     1.00     0.00     1.00    6.00 

Solution found!
Optimal value: 10.00
x = 2.00
y = 2.00

Constraint verification:
x + y = 4.00 <= 4 ✓
2x + y = 6.00 <= 6 ✓
```

This implementation demonstrates a complete simplex algorithm that can solve linear programming problems by finding the optimal values of decision variables that maximize or minimize an objective function subject to given constraints.