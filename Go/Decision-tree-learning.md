# Decision Tree Learning Algorithm in Go

Here's a complete implementation of a decision tree learning algorithm in Go:

```go
package main

import (
    "fmt"
    "math"
)

// Feature represents a feature in the dataset
type Feature struct {
    Name string
    Values []string
}

// Instance represents a data instance with features and class label
type Instance struct {
    Features map[string]string
    Class    string
}

// DecisionTreeNode represents a node in the decision tree
type DecisionTreeNode struct {
    FeatureName string
    IsLeaf      bool
    Class       string
    Children    map[string]*DecisionTreeNode
    MajorityClass string
}

// DecisionTree represents the entire decision tree
type DecisionTree struct {
    Root *DecisionTreeNode
    Features []Feature
}

// ID3 algorithm implementation
func id3(instances []Instance, features []Feature, targetAttribute string) *DecisionTreeNode {
    // If all instances have the same class, return a leaf node
    if allSameClass(instances) {
        return &DecisionTreeNode{
            IsLeaf: true,
            Class:  instances[0].Class,
        }
    }
    
    // If no features left, return leaf with majority class
    if len(features) == 0 {
        return &DecisionTreeNode{
            IsLeaf: true,
            Class:  getMajorityClass(instances),
        }
    }
    
    // Choose the best feature to split on
    bestFeature := chooseBestFeature(instances, features, targetAttribute)
    
    // Create internal node
    node := &DecisionTreeNode{
        FeatureName: bestFeature.Name,
        Children:    make(map[string]*DecisionTreeNode),
        IsLeaf:      false,
    }
    
    // For each value of the best feature, create a subtree
    for _, value := range bestFeature.Values {
        subset := filterInstances(instances, bestFeature.Name, value)
        
        if len(subset) == 0 {
            // If no instances with this value, create leaf with majority class
            node.Children[value] = &DecisionTreeNode{
                IsLeaf: true,
                Class:  getMajorityClass(instances),
            }
        } else {
            // Remove the best feature from remaining features
            remainingFeatures := removeFeature(features, bestFeature.Name)
            
            // Recursively build subtree
            node.Children[value] = id3(subset, remainingFeatures, targetAttribute)
        }
    }
    
    return node
}

// Helper functions

func allSameClass(instances []Instance) bool {
    if len(instances) == 0 {
        return false
    }
    
    firstClass := instances[0].Class
    for _, instance := range instances {
        if instance.Class != firstClass {
            return false
        }
    }
    return true
}

func getMajorityClass(instances []Instance) string {
    classCount := make(map[string]int)
    
    for _, instance := range instances {
        classCount[instance.Class]++
    }
    
    maxCount := 0
    majorityClass := ""
    
    for class, count := range classCount {
        if count > maxCount {
            maxCount = count
            majorityClass = class
        }
    }
    
    return majorityClass
}

func chooseBestFeature(instances []Instance, features []Feature, targetAttribute string) Feature {
    bestGain := -1.0
    var bestFeature Feature
    
    for _, feature := range features {
        gain := calculateInformationGain(instances, feature, targetAttribute)
        if gain > bestGain {
            bestGain = gain
            bestFeature = feature
        }
    }
    
    return bestFeature
}

func calculateInformationGain(instances []Instance, feature Feature, targetAttribute string) float64 {
    // Calculate entropy of the whole dataset
    totalEntropy := calculateEntropy(instances, targetAttribute)
    
    // Calculate weighted average entropy after split
    weightedEntropy := 0.0
    
    for _, value := range feature.Values {
        subset := filterInstances(instances, feature.Name, value)
        if len(subset) > 0 {
            weight := float64(len(subset)) / float64(len(instances))
            subsetEntropy := calculateEntropy(subset, targetAttribute)
            weightedEntropy += weight * subsetEntropy
        }
    }
    
    return totalEntropy - weightedEntropy
}

func calculateEntropy(instances []Instance, targetAttribute string) float64 {
    if len(instances) == 0 {
        return 0.0
    }
    
    classCount := make(map[string]int)
    for _, instance := range instances {
        classCount[instance.Class]++
    }
    
    entropy := 0.0
    total := float64(len(instances))
    
    for _, count := range classCount {
        probability := float64(count) / total
        if probability > 0 {
            entropy -= probability * math.Log2(probability)
        }
    }
    
    return entropy
}

func filterInstances(instances []Instance, feature string, value string) []Instance {
    var filtered []Instance
    
    for _, instance := range instances {
        if instance.Features[feature] == value {
            filtered = append(filtered, instance)
        }
    }
    
    return filtered
}

func removeFeature(features []Feature, featureToRemove string) []Feature {
    var remaining []Feature
    
    for _, feature := range features {
        if feature.Name != featureToRemove {
            remaining = append(remaining, feature)
        }
    }
    
    return remaining
}

// Print the decision tree
func printTree(node *DecisionTreeNode, depth int) {
    indent := ""
    for i := 0; i < depth; i++ {
        indent += "  "
    }
    
    if node.IsLeaf {
        fmt.Printf("%sClass: %s\n", indent, node.Class)
    } else {
        fmt.Printf("%sFeature: %s\n", indent, node.FeatureName)
        for value, child := range node.Children {
            fmt.Printf("%s  %s -> ", indent, value)
            printTree(child, depth+1)
        }
    }
}

// Predict class for a new instance
func predict(tree *DecisionTree, instance Instance) string {
    return predictRecursive(tree.Root, instance)
}

func predictRecursive(node *DecisionTreeNode, instance Instance) string {
    if node.IsLeaf {
        return node.Class
    }
    
    value := instance.Features[node.FeatureName]
    if child, exists := node.Children[value]; exists {
        return predictRecursive(child, instance)
    }
    
    // If no matching branch, return majority class of this node
    return node.MajorityClass
}

// Example usage
func main() {
    // Create sample dataset
    instances := []Instance{
        {Features: map[string]string{"Outlook": "Sunny", "Temperature": "Hot", "Humidity": "High", "Wind": "Weak"}, Class: "No"},
        {Features: map[string]string{"Outlook": "Sunny", "Temperature": "Hot", "Humidity": "High", "Wind": "Strong"}, Class: "No"},
        {Features: map[string]string{"Outlook": "Overcast", "Temperature": "Hot", "Humidity": "High", "Wind": "Weak"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Rain", "Temperature": "Mild", "Humidity": "High", "Wind": "Weak"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Rain", "Temperature": "Cool", "Humidity": "Normal", "Wind": "Weak"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Rain", "Temperature": "Cool", "Humidity": "Normal", "Wind": "Strong"}, Class: "No"},
        {Features: map[string]string{"Outlook": "Overcast", "Temperature": "Cool", "Humidity": "Normal", "Wind": "Strong"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Sunny", "Temperature": "Mild", "Humidity": "High", "Wind": "Weak"}, Class: "No"},
        {Features: map[string]string{"Outlook": "Sunny", "Temperature": "Cool", "Humidity": "Normal", "Wind": "Weak"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Rain", "Temperature": "Mild", "Humidity": "Normal", "Wind": "Weak"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Sunny", "Temperature": "Mild", "Humidity": "Normal", "Wind": "Strong"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Overcast", "Temperature": "Mild", "Humidity": "High", "Wind": "Strong"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Overcast", "Temperature": "Hot", "Humidity": "Normal", "Wind": "Weak"}, Class: "Yes"},
        {Features: map[string]string{"Outlook": "Rain", "Temperature": "Mild", "Humidity": "High", "Wind": "Strong"}, Class: "No"},
    }
    
    // Define features
    features := []Feature{
        {"Outlook", []string{"Sunny", "Overcast", "Rain"}},
        {"Temperature", []string{"Hot", "Mild", "Cool"}},
        {"Humidity", []string{"High", "Normal"}},
        {"Wind", []string{"Weak", "Strong"}},
    }
    
    // Build the decision tree
    fmt.Println("Building Decision Tree...")
    tree := &DecisionTree{
        Root: id3(instances, features, "Class"),
    }
    
    // Print the tree structure
    fmt.Println("\nDecision Tree Structure:")
    printTree(tree.Root, 0)
    
    // Test prediction on a new instance
    testInstance := Instance{
        Features: map[string]string{
            "Outlook": "Sunny",
            "Temperature": "Cool",
            "Humidity": "High",
            "Wind": "Strong",
        },
        Class: "",
    }
    
    predictedClass := predict(tree, testInstance)
    fmt.Printf("\nPrediction for test instance: %s\n", predictedClass)
}
```

## Key Components Explained

### 1. **Data Structures**
- `Feature`: Represents a feature with its possible values
- `Instance`: A data sample with features and class label
- `DecisionTreeNode`: Tree node that can be either internal or leaf
- `DecisionTree`: The complete decision tree structure

### 2. **Core Algorithm Functions**

#### `id3()`
The main ID3 algorithm implementation:
- Returns a leaf node if all instances have the same class
- Returns a leaf node with majority class if no features remain
- Selects the best feature using information gain
- Recursively builds subtrees for each feature value

#### `calculateInformationGain()`
Computes the information gain for a feature by:
- Calculating entropy of the dataset
- Computing weighted average entropy after splitting
- Returning the difference (information gain)

### 3. **Key Features**
- **Entropy Calculation**: Measures disorder in data
- **Information Gain**: Determines best feature to split on
- **Recursive Tree Building**: Builds tree depth-first
- **Prediction Function**: Classifies new instances using trained tree

### 4. **Example Output**
The program demonstrates:
1. Building a decision tree from weather dataset
2. Displaying the tree structure
3. Making predictions on new instances

This implementation provides a solid foundation for decision tree learning that can be extended with additional features like pruning, handling continuous attributes, or different splitting criteria.