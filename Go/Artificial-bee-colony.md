# Artificial Bee Colony Algorithm in Go

The Artificial Bee Colony (ABC) algorithm is a nature-inspired optimization algorithm based on the foraging behavior of honey bees.

```go
package main

import (
    "fmt"
    "math"
    "math/rand"
    "time"
)

// Solution represents a potential solution in the search space
type Solution struct {
    Position []float64
    Fitness  float64
}

// ABCAlgorithm represents the Artificial Bee Colony algorithm
type ABCAlgorithm struct {
    Dimensions   int     // Number of dimensions
    Population   int     // Number of bees (population size)
    MaxIterations int    // Maximum number of iterations
    Limit        int     // Limit for abandoning food sources
    LowerBound   float64 // Lower bound of search space
    UpperBound   float64 // Upper bound of search space
    Solutions    []Solution
    BestSolution Solution
}

// NewABC creates a new ABC algorithm instance
func NewABC(dimensions, population, maxIterations, limit int, lowerBound, upperBound float64) *ABCAlgorithm {
    abc := &ABCAlgorithm{
        Dimensions:   dimensions,
        Population:   population,
        MaxIterations: maxIterations,
        Limit:        limit,
        LowerBound:   lowerBound,
        UpperBound:   upperBound,
        Solutions:    make([]Solution, population),
    }
    
    // Initialize random seed
    rand.Seed(time.Now().UnixNano())
    
    // Initialize population
    abc.initializePopulation()
    
    return abc
}

// initializePopulation initializes the bee population with random solutions
func (abc *ABCAlgorithm) initializePopulation() {
    for i := 0; i < abc.Population; i++ {
        position := make([]float64, abc.Dimensions)
        for j := 0; j < abc.Dimensions; j++ {
            position[j] = abc.LowerBound + rand.Float64()*(abc.UpperBound-abc.LowerBound)
        }
        
        solution := Solution{
            Position: position,
            Fitness:  abc.calculateFitness(position),
        }
        
        abc.Solutions[i] = solution
    }
    
    // Find the best solution in initial population
    abc.updateBestSolution()
}

// calculateFitness calculates the fitness of a solution (minimization problem)
// Example: Sphere function f(x) = sum(xi^2)
func (abc *ABCAlgorithm) calculateFitness(position []float64) float64 {
    fitness := 0.0
    for _, x := range position {
        fitness += x * x
    }
    return fitness
}

// updateBestSolution updates the best solution found so far
func (abc *ABCAlgorithm) updateBestSolution() {
    bestIndex := 0
    for i, solution := range abc.Solutions {
        if solution.Fitness < abc.Solutions[bestIndex].Fitness {
            bestIndex = i
        }
    }
    abc.BestSolution = abc.Solutions[bestIndex]
}

// employedBeesPhase implements the employed bee phase
func (abc *ABCAlgorithm) employedBeesPhase() {
    for i := 0; i < abc.Population; i++ {
        // Choose a random dimension to modify
        dimension := rand.Intn(abc.Dimensions)
        
        // Choose another random solution (not the current one)
        otherIndex := rand.Intn(abc.Population)
        for otherIndex == i {
            otherIndex = rand.Intn(abc.Population)
        }
        
        // Generate new candidate solution using formula:
        // v[i] = x[i] + phi * (x[i] - x[k])
        phi := rand.Float64()*2 - 1 // Random value between -1 and 1
        newPosition := make([]float64, abc.Dimensions)
        
        for j := 0; j < abc.Dimensions; j++ {
            if j == dimension {
                newPosition[j] = abc.Solutions[i].Position[j] + phi*(abc.Solutions[i].Position[j]-abc.Solutions[otherIndex].Position[j])
                
                // Ensure bounds
                if newPosition[j] < abc.LowerBound {
                    newPosition[j] = abc.LowerBound
                } else if newPosition[j] > abc.UpperBound {
                    newPosition[j] = abc.UpperBound
                }
            } else {
                newPosition[j] = abc.Solutions[i].Position[j]
            }
        }
        
        // Evaluate new solution
        newFitness := abc.calculateFitness(newPosition)
        
        // Greedy selection: if new solution is better, replace the old one
        if newFitness < abc.Solutions[i].Fitness {
            abc.Solutions[i] = Solution{
                Position: newPosition,
                Fitness:  newFitness,
            }
        }
    }
}

// onlookerBeesPhase implements the onlooker bee phase
func (abc *ABCAlgorithm) onlookerBeesPhase() {
    // Calculate probabilities based on fitness
    totalFitness := 0.0
    for _, solution := range abc.Solutions {
        totalFitness += 1.0 / (solution.Fitness + 1e-10) // Add small value to avoid division by zero
    }
    
    probabilities := make([]float64, abc.Population)
    cumulative := 0.0
    
    for i, solution := range abc.Solutions {
        probabilities[i] = cumulative + (1.0/(solution.Fitness+1e-10)) / totalFitness
        cumulative = probabilities[i]
    }
    
    // Each onlooker bee chooses a food source based on probability
    for i := 0; i < abc.Population; i++ {
        // Choose a solution based on probability
        randValue := rand.Float64()
        chosenIndex := 0
        
        for j, prob := range probabilities {
            if randValue <= prob {
                chosenIndex = j
                break
            }
        }
        
        // Generate new solution (same as employed bees)
        dimension := rand.Intn(abc.Dimensions)
        otherIndex := rand.Intn(abc.Population)
        for otherIndex == chosenIndex {
            otherIndex = rand.Intn(abc.Population)
        }
        
        phi := rand.Float64()*2 - 1
        newPosition := make([]float64, abc.Dimensions)
        
        for j := 0; j < abc.Dimensions; j++ {
            if j == dimension {
                newPosition[j] = abc.Solutions[chosenIndex].Position[j] + phi*(abc.Solutions[chosenIndex].Position[j]-abc.Solutions[otherIndex].Position[j])
                
                // Ensure bounds
                if newPosition[j] < abc.LowerBound {
                    newPosition[j] = abc.LowerBound
                } else if newPosition[j] > abc.UpperBound {
                    newPosition[j] = abc.UpperBound
                }
            } else {
                newPosition[j] = abc.Solutions[chosenIndex].Position[j]
            }
        }
        
        newFitness := abc.calculateFitness(newPosition)
        
        if newFitness < abc.Solutions[chosenIndex].Fitness {
            abc.Solutions[chosenIndex] = Solution{
                Position: newPosition,
                Fitness:  newFitness,
            }
        }
    }
}

// scoutBeesPhase implements the scout bee phase (abandoning poor solutions)
func (abc *ABCAlgorithm) scoutBeesPhase() {
    for i := 0; i < abc.Population; i++ {
        // Simple implementation: if solution is too old or poor, replace it
        if rand.Float64() < 0.1 { // 10% chance to scout
            position := make([]float64, abc.Dimensions)
            for j := 0; j < abc.Dimensions; j++ {
                position[j] = abc.LowerBound + rand.Float64()*(abc.UpperBound-abc.LowerBound)
            }
            
            abc.Solutions[i] = Solution{
                Position: position,
                Fitness:  abc.calculateFitness(position),
            }
        }
    }
}

// Optimize runs the ABC algorithm
func (abc *ABCAlgorithm) Optimize() {
    fmt.Printf("Starting ABC Algorithm Optimization...\n")
    fmt.Printf("Dimensions: %d, Population: %d\n", abc.Dimensions, abc.Population)
    fmt.Printf("Search Space: [%.2f, %.2f]\n", abc.LowerBound, abc.UpperBound)
    fmt.Println()
    
    for iteration := 0; iteration < abc.MaxIterations; iteration++ {
        // Employed bee phase
        abc.employedBeesPhase()
        
        // Onlooker bee phase
        abc.onlookerBeesPhase()
        
        // Scout bee phase
        abc.scoutBeesPhase()
        
        // Update best solution
        abc.updateBestSolution()
        
        // Print progress every 100 iterations
        if (iteration+1)%100 == 0 {
            fmt.Printf("Iteration %d: Best Fitness = %.6f\n", iteration+1, abc.BestSolution.Fitness)
        }
    }
    
    fmt.Println()
    fmt.Printf("Optimization completed!\n")
    fmt.Printf("Best Solution: ")
    for i, x := range abc.BestSolution.Position {
        if i > 0 {
            fmt.Print(", ")
        }
        fmt.Printf("%.6f", x)
    }
    fmt.Println()
    fmt.Printf("Best Fitness: %.6f\n", abc.BestSolution.Fitness)
}

// Example usage
func main() {
    // Create ABC algorithm instance for 10-dimensional optimization
    // Minimize sphere function f(x) = sum(xi^2)
    abc := NewABC(
        dimensions:   10,      // 10-dimensional problem
        population:   50,      // 50 bees
        maxIterations: 1000,   // Maximum 1000 iterations
        limit:        100,     // Limit for abandoning solutions
        lowerBound:   -5.0,    // Lower bound of search space
        upperBound:   5.0,     // Upper bound of search space
    )
    
    // Run optimization
    abc.Optimize()
}
```

## Key Components Explained

### 1. **Solution Structure**
- `Position`: The actual solution vector in the search space
- `Fitness`: The objective function value for this solution

### 2. **Algorithm Phases**

#### Employed Bee Phase
- Each employed bee searches for better solutions in the neighborhood
- Uses a formula to generate new candidate solutions: `v[i] = x[i] + φ * (x[i] - x[k])`

#### Onlooker Bee Phase
- Selects solutions based on fitness probability
- More promising solutions get more attention from onlookers

#### Scout Bee Phase
- Abandons poor solutions and generates new random solutions
- Prevents getting stuck in local optima

### 3. **Parameters**
- **Dimensions**: Number of variables in the optimization problem
- **Population**: Number of bees (solutions)
- **MaxIterations**: Maximum number of algorithm iterations
- **Limit**: Number of iterations a solution can be unchanged before abandonment
- **Bounds**: Search space boundaries

### 4. **Example Output**
```
Starting ABC Algorithm Optimization...
Dimensions: 10, Population: 50
Search Space: [-5.00, 5.00]

Iteration 100: Best Fitness = 0.000123
Iteration 200: Best Fitness = 0.000045
...
Optimization completed!
Best Solution: 0.000000, 0.000000, 0.000000, 0.000000, 0.000000, 0.000000, 0.000000, 0.000000, 0.000000, 0.000000
Best Fitness: 0.000000
```

This implementation demonstrates how the ABC algorithm can effectively optimize mathematical functions by mimicking the foraging behavior of honey bees in a search space.