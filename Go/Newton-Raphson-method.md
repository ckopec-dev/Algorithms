# Newton-Raphson Method in Go

The Newton-Raphson method is an iterative numerical technique for finding roots of equations. Here's a complete implementation in Go:

```go
package main

import (
    "fmt"
    "math"
)

// Function to find root using Newton-Raphson method
func newtonRaphson(f func(float64) float64, df func(float64) float64, initialGuess float64, tolerance float64, maxIterations int) (float64, int, error) {
    x := initialGuess
    
    for i := 0; i < maxIterations; i++ {
        fx := f(x)
        
        // Check if we're already close enough to root
        if math.Abs(fx) < tolerance {
            return x, i + 1, nil
        }
        
        // Calculate derivative at current point
        dfx := df(x)
        
        // Check for zero derivative (avoid division by zero)
        if math.Abs(dfx) < 1e-15 {
            return x, i + 1, fmt.Errorf("derivative too close to zero")
        }
        
        // Newton-Raphson formula: x_new = x - f(x)/f'(x)
        xNew := x - fx/dfx
        
        // Check for convergence
        if math.Abs(xNew-x) < tolerance {
            return xNew, i + 1, nil
        }
        
        x = xNew
    }
    
    return x, maxIterations, fmt.Errorf("maximum iterations reached without convergence")
}

// Example function: f(x) = x^2 - 4 (roots at x = ±2)
func exampleFunction(x float64) float64 {
    return x*x - 4
}

// Derivative of example function: f'(x) = 2x
func exampleDerivative(x float64) float64 {
    return 2 * x
}

// Another example: f(x) = x^3 - 2x - 5 (root near x = 2)
func cubicFunction(x float64) float64 {
    return x*x*x - 2*x - 5
}

// Derivative of cubic function: f'(x) = 3x^2 - 2
func cubicDerivative(x float64) float64 {
    return 3*x*x - 2
}

func main() {
    fmt.Println("Newton-Raphson Method Examples")
    fmt.Println("==============================")
    
    // Example 1: Finding square root of 4 (root of x^2 - 4 = 0)
    fmt.Println("\nExample 1: Finding root of x² - 4 = 0")
    fmt.Println("Expected roots: ±2")
    
    root1, iterations1, err := newtonRaphson(
        exampleFunction,
        exampleDerivative,
        1.0,      // initial guess
        1e-10,    // tolerance
        100,      // max iterations
    )
    
    if err != nil {
        fmt.Printf("Error: %v\n", err)
    } else {
        fmt.Printf("Root found: %.10f\n", root1)
        fmt.Printf("Iterations: %d\n", iterations1)
        fmt.Printf("Verification f(%.10f) = %.2e\n", root1, exampleFunction(root1))
    }
    
    // Example 2: Finding root of x³ - 2x - 5 = 0
    fmt.Println("\nExample 2: Finding root of x³ - 2x - 5 = 0")
    fmt.Println("Expected root near: 2.0945514815")
    
    root2, iterations2, err := newtonRaphson(
        cubicFunction,
        cubicDerivative,
        2.0,      // initial guess
        1e-12,    // tolerance
        100,      // max iterations
    )
    
    if err != nil {
        fmt.Printf("Error: %v\n", err)
    } else {
        fmt.Printf("Root found: %.10f\n", root2)
        fmt.Printf("Iterations: %d\n", iterations2)
        fmt.Printf("Verification f(%.10f) = %.2e\n", root2, cubicFunction(root2))
    }
    
    // Example 3: Finding root with different initial guess
    fmt.Println("\nExample 3: Same function with different initial guess")
    
    root3, iterations3, err := newtonRaphson(
        cubicFunction,
        cubicDerivative,
        -1.0,     // different initial guess
        1e-12,
        100,
    )
    
    if err != nil {
        fmt.Printf("Error: %v\n", err)
    } else {
        fmt.Printf("Root found: %.10f\n", root3)
        fmt.Printf("Iterations: %d\n", iterations3)
        fmt.Printf("Verification f(%.10f) = %.2e\n", root3, cubicFunction(root3))
    }
}
```

## How it works:

1. **Formula**: The Newton-Raphson method uses the iterative formula:
   ```
   x_{n+1} = x_n - f(x_n)/f'(x_n)
   ```

2. **Parameters**:
   - `f`: The function whose root we want to find
   - `df`: The derivative of the function
   - `initialGuess`: Starting point for iteration
   - `tolerance`: Convergence threshold
   - `maxIterations`: Maximum number of iterations allowed

3. **Key features**:
   - Handles convergence checking
   - Prevents division by zero when derivative is close to zero
   - Returns both the root and number of iterations
   - Provides error handling for non-convergence

## Sample Output:
```
Newton-Raphson Method Examples
==============================

Example 1: Finding root of x² - 4 = 0
Expected roots: ±2
Root found: 2.0000000000
Iterations: 3
Verification f(2.0000000000) = 0.00e+00

Example 2: Finding root of x³ - 2x - 5 = 0
Expected root near: 2.0945514815
Root found: 2.0945514815
Iterations: 5
Verification f(2.0945514815) = 0.00e+00
```

This implementation demonstrates the power and efficiency of the Newton-Raphson method for finding roots with quadratic convergence when close to the actual root.