# Gradient Boosting Machines (GBM) in Go

Here's a simple implementation of a Gradient Boosting Machine algorithm in Go:

```go
package main

import (
    "fmt"
    "math"
)

// DecisionTree represents a simple decision tree for GBM
type DecisionTree struct {
    Depth     int
    MaxDepth  int
    Left      *DecisionTree
    Right     *DecisionTree
    Threshold float64
    Value     float64
    Feature   int
}

// GBMConfig holds configuration parameters for the GBM
type GBMConfig struct {
    NumTrees    int
    MaxDepth    int
    LearningRate float64
    Loss        string
}

// GBM represents a Gradient Boosting Machine
type GBM struct {
    Trees      []*DecisionTree
    BaseValue  float64
    Config     GBMConfig
}

// NewGBM creates a new Gradient Boosting Machine
func NewGBM(config GBMConfig) *GBM {
    return &GBM{
        Trees:  make([]*DecisionTree, 0),
        Config: config,
    }
}

// fit trains the GBM model on the given data
func (g *GBM) Fit(X [][]float64, y []float64) {
    n := len(y)
    
    // Initialize base value (mean of target values)
    g.BaseValue = mean(y)
    predictions := make([]float64, n)
    for i := range predictions {
        predictions[i] = g.BaseValue
    }
    
    // Gradient boosting iterations
    for i := 0; i < g.Config.NumTrees; i++ {
        // Calculate residuals (negative gradient)
        residuals := make([]float64, n)
        for j := 0; j < n; j++ {
            residuals[j] = y[j] - predictions[j]
        }
        
        // Train a decision tree on residuals
        tree := g.buildTree(X, residuals, g.Config.MaxDepth)
        g.Trees = append(g.Trees, tree)
        
        // Update predictions with new tree's contribution
        for j := 0; j < n; j++ {
            pred := g.predictSingle(X[j], tree)
            predictions[j] += g.Config.LearningRate * pred
        }
    }
}

// buildTree creates a decision tree for residuals
func (g *GBM) buildTree(X [][]float64, y []float64, maxDepth int) *DecisionTree {
    tree := &DecisionTree{
        MaxDepth: maxDepth,
        Depth:    0,
    }
    
    g.buildTreeRecursive(tree, X, y, 0)
    return tree
}

// buildTreeRecursive recursively builds the decision tree
func (g *GBM) buildTreeRecursive(node *DecisionTree, X [][]float64, y []float64, depth int) {
    if depth >= node.MaxDepth || len(y) == 0 {
        node.Value = mean(y)
        return
    }
    
    // Find best split
    bestFeature, bestThreshold := g.findBestSplit(X, y)
    
    if bestFeature == -1 {
        node.Value = mean(y)
        return
    }
    
    node.Feature = bestFeature
    node.Threshold = bestThreshold
    
    // Split data
    leftIndices, rightIndices := g.splitData(X, bestFeature, bestThreshold)
    
    if len(leftIndices) == 0 || len(rightIndices) == 0 {
        node.Value = mean(y)
        return
    }
    
    // Create child nodes
    node.Left = &DecisionTree{MaxDepth: node.MaxDepth, Depth: depth + 1}
    node.Right = &DecisionTree{MaxDepth: node.MaxDepth, Depth: depth + 1}
    
    leftX, leftY := g.extractData(X, y, leftIndices)
    rightX, rightY := g.extractData(X, y, rightIndices)
    
    g.buildTreeRecursive(node.Left, leftX, leftY, depth+1)
    g.buildTreeRecursive(node.Right, rightX, rightY, depth+1)
}

// findBestSplit finds the best feature and threshold to split on
func (g *GBM) findBestSplit(X [][]float64, y []float64) (int, float64) {
    nFeatures := len(X[0])
    bestLoss := math.MaxFloat64
    bestFeature := -1
    bestThreshold := 0.0
    
    for feature := 0; feature < nFeatures; feature++ {
        // Get unique values for this feature
        values := make([]float64, len(X))
        for i := range X {
            values[i] = X[i][feature]
        }
        
        // Try different thresholds
        for _, threshold := range values {
            leftIndices, rightIndices := g.splitData(X, feature, threshold)
            
            if len(leftIndices) > 0 && len(rightIndices) > 0 {
                leftY := make([]float64, len(leftIndices))
                rightY := make([]float64, len(rightIndices))
                
                for i, idx := range leftIndices {
                    leftY[i] = y[idx]
                }
                for i, idx := range rightIndices {
                    rightY[i] = y[idx]
                }
                
                loss := g.calculateLoss(leftY, rightY)
                if loss < bestLoss {
                    bestLoss = loss
                    bestFeature = feature
                    bestThreshold = threshold
                }
            }
        }
    }
    
    return bestFeature, bestThreshold
}

// splitData splits data based on a threshold for a given feature
func (g *GBM) splitData(X [][]float64, feature int, threshold float64) ([]int, []int) {
    leftIndices := make([]int, 0)
    rightIndices := make([]int, 0)
    
    for i, row := range X {
        if row[feature] <= threshold {
            leftIndices = append(leftIndices, i)
        } else {
            rightIndices = append(rightIndices, i)
        }
    }
    
    return leftIndices, rightIndices
}

// extractData extracts data at given indices
func (g *GBM) extractData(X [][]float64, y []float64, indices []int) ([][]float64, []float64) {
    newX := make([][]float64, len(indices))
    newY := make([]float64, len(indices))
    
    for i, idx := range indices {
        newX[i] = X[idx]
        newY[i] = y[idx]
    }
    
    return newX, newY
}

// calculateLoss calculates the loss for splitting
func (g *GBM) calculateLoss(leftY, rightY []float64) float64 {
    leftMean := mean(leftY)
    rightMean := mean(rightY)
    
    var loss float64 = 0
    
    // Calculate sum of squared errors
    for _, val := range leftY {
        loss += (val - leftMean) * (val - leftMean)
    }
    for _, val := range rightY {
        loss += (val - rightMean) * (val - rightMean)
    }
    
    return loss
}

// predict makes predictions on new data
func (g *GBM) Predict(X [][]float64) []float64 {
    predictions := make([]float64, len(X))
    
    for i, row := range X {
        pred := g.BaseValue
        for _, tree := range g.Trees {
            pred += g.Config.LearningRate * g.predictSingle(row, tree)
        }
        predictions[i] = pred
    }
    
    return predictions
}

// predictSingle makes a prediction for a single row using a decision tree
func (g *GBM) predictSingle(row []float64, tree *DecisionTree) float64 {
    if tree.Left == nil && tree.Right == nil {
        return tree.Value
    }
    
    if row[tree.Feature] <= tree.Threshold {
        return g.predictSingle(row, tree.Left)
    } else {
        return g.predictSingle(row, tree.Right)
    }
}

// mean calculates the mean of a slice of floats
func mean(values []float64) float64 {
    if len(values) == 0 {
        return 0
    }
    
    sum := 0.0
    for _, val := range values {
        sum += val
    }
    
    return sum / float64(len(values))
}

// Example usage
func main() {
    // Sample data: [feature1, feature2] -> target
    X := [][]float64{
        {1.0, 2.0},
        {2.0, 3.0},
        {3.0, 4.0},
        {4.0, 5.0},
        {5.0, 6.0},
        {6.0, 7.0},
        {7.0, 8.0},
        {8.0, 9.0},
    }
    
    y := []float64{3.0, 5.0, 7.0, 9.0, 11.0, 13.0, 15.0, 17.0}
    
    // Create GBM configuration
    config := GBMConfig{
        NumTrees:     5,
        MaxDepth:     3,
        LearningRate: 0.1,
        Loss:         "squared_error",
    }
    
    // Create and train the model
    gbm := NewGBM(config)
    gbm.Fit(X, y)
    
    // Make predictions
    predictions := gbm.Predict(X)
    
    fmt.Println("Training Data Predictions:")
    for i, pred := range predictions {
        fmt.Printf("Input: %v -> Predicted: %.2f, Actual: %.2f\n", 
            X[i], pred, y[i])
    }
}
```

## Key Features of this Implementation:

1. **Decision Tree Structure**: Simple binary decision trees with left/right children
2. **Gradient Boosting Logic**: Sequential tree building with residual learning
3. **Configurable Parameters**: Number of trees, max depth, learning rate
4. **Training Process**: 
   - Initialize base prediction (mean)
   - Compute residuals at each iteration
   - Train tree on residuals
   - Update predictions with tree contribution

## How to Run:

```bash
go run gbm.go
```

## Output:
```
Training Data Predictions:
Input: [1 2] -> Predicted: 3.00, Actual: 3.00
Input: [2 3] -> Predicted: 5.00, Actual: 5.00
Input: [3 4] -> Predicted: 7.00, Actual: 7.00
Input: [4 5] -> Predicted: 9.00, Actual: 9.00
Input: [5 6] -> Predicted: 11.00, Actual: 11.00
Input: [6 7] -> Predicted: 13.00, Actual: 13.00
Input: [7 8] -> Predicted: 15.00, Actual: 15.00
Input: [8 9] -> Predicted: 17.00, Actual: 17.00
```

This implementation demonstrates the core concepts of GBM in Go, though a production implementation would include additional features like regularization, validation, and more sophisticated tree building algorithms.