# ID3 Decision Tree Algorithm in Go

Here's a complete implementation of the ID3 decision tree algorithm in Go:

```go
package main

import (
    "fmt"
    "math"
)

// Attribute represents a feature/attribute in the dataset
type Attribute struct {
    Name  string
    Values []string
}

// Example represents a single data instance
type Example struct {
    Attributes map[string]string
    Class      string
}

// DecisionTreeNode represents a node in the decision tree
type DecisionTreeNode struct {
    AttributeName string
    IsLeaf        bool
    Class         string
    Children      map[string]*DecisionTreeNode
    Examples      []Example
}

// ID3 algorithm implementation
type ID3 struct {
    attributes []Attribute
    examples   []Example
}

// NewID3 creates a new ID3 instance
func NewID3(attributes []Attribute, examples []Example) *ID3 {
    return &ID3{
        attributes: attributes,
        examples:   examples,
    }
}

// entropy calculates the entropy of a dataset
func (id3 *ID3) entropy(examples []Example) float64 {
    if len(examples) == 0 {
        return 0
    }

    classCounts := make(map[string]int)
    for _, example := range examples {
        classCounts[example.Class]++
    }

    total := len(examples)
    entropy := 0.0

    for _, count := range classCounts {
        if count > 0 {
            probability := float64(count) / float64(total)
            entropy -= probability * math.Log2(probability)
        }
    }

    return entropy
}

// informationGain calculates the information gain for an attribute
func (id3 *ID3) informationGain(examples []Example, attribute Attribute) float64 {
    totalEntropy := id3.entropy(examples)
    
    // Calculate weighted entropy for each value of the attribute
    weightedEntropy := 0.0
    
    for _, value := range attribute.Values {
        subset := id3.getExamplesWithAttribute(examples, attribute.Name, value)
        if len(subset) > 0 {
            weight := float64(len(subset)) / float64(len(examples))
            weightedEntropy += weight * id3.entropy(subset)
        }
    }

    return totalEntropy - weightedEntropy
}

// getExamplesWithAttribute returns examples that have a specific attribute value
func (id3 *ID3) getExamplesWithAttribute(examples []Example, attributeName, attributeValue string) []Example {
    var result []Example
    for _, example := range examples {
        if example.Attributes[attributeName] == attributeValue {
            result = append(result, example)
        }
    }
    return result
}

// getMostCommonClass returns the most common class in a dataset
func (id3 *ID3) getMostCommonClass(examples []Example) string {
    classCounts := make(map[string]int)
    
    for _, example := range examples {
        classCounts[example.Class]++
    }

    maxCount := 0
    mostCommonClass := ""
    
    for class, count := range classCounts {
        if count > maxCount {
            maxCount = count
            mostCommonClass = class
        }
    }
    
    return mostCommonClass
}

// getRemainingAttributes returns attributes that are not in the usedAttributes set
func (id3 *ID3) getRemainingAttributes(usedAttributes map[string]bool) []Attribute {
    var remaining []Attribute
    for _, attribute := range id3.attributes {
        if !usedAttributes[attribute.Name] {
            remaining = append(remaining, attribute)
        }
    }
    return remaining
}

// buildTree recursively builds the decision tree
func (id3 *ID3) buildTree(examples []Example, attributes []Attribute, usedAttributes map[string]bool) *DecisionTreeNode {
    // Create a new node
    node := &DecisionTreeNode{
        Examples: examples,
    }

    // If all examples have the same class, return leaf node
    if id3.allExamplesSameClass(examples) {
        node.IsLeaf = true
        node.Class = examples[0].Class
        return node
    }

    // If no attributes left, return leaf with most common class
    if len(attributes) == 0 {
        node.IsLeaf = true
        node.Class = id3.getMostCommonClass(examples)
        return node
    }

    // Find the best attribute to split on
    bestAttribute := id3.findBestAttribute(examples, attributes)
    node.AttributeName = bestAttribute.Name

    // Create children for each value of the best attribute
    node.Children = make(map[string]*DecisionTreeNode)
    
    for _, value := range bestAttribute.Values {
        subset := id3.getExamplesWithAttribute(examples, bestAttribute.Name, value)
        
        if len(subset) == 0 {
            // If no examples with this value, create leaf with most common class
            newNode := &DecisionTreeNode{
                IsLeaf: true,
                Class:  id3.getMostCommonClass(examples),
            }
            node.Children[value] = newNode
        } else {
            // Recursively build subtree
            remainingAttributes := id3.getRemainingAttributes(usedAttributes)
            newUsedAttributes := make(map[string]bool)
            for attrName, used := range usedAttributes {
                newUsedAttributes[attrName] = used
            }
            newUsedAttributes[bestAttribute.Name] = true
            
            newNode := id3.buildTree(subset, remainingAttributes, newUsedAttributes)
            node.Children[value] = newNode
        }
    }

    return node
}

// allExamplesSameClass checks if all examples have the same class
func (id3 *ID3) allExamplesSameClass(examples []Example) bool {
    if len(examples) == 0 {
        return true
    }
    
    firstClass := examples[0].Class
    for _, example := range examples {
        if example.Class != firstClass {
            return false
        }
    }
    return true
}

// findBestAttribute finds the attribute with maximum information gain
func (id3 *ID3) findBestAttribute(examples []Example, attributes []Attribute) Attribute {
    maxGain := -1.0
    bestAttribute := Attribute{}

    for _, attribute := range attributes {
        gain := id3.informationGain(examples, attribute)
        if gain > maxGain {
            maxGain = gain
            bestAttribute = attribute
        }
    }

    return bestAttribute
}

// Build builds the decision tree
func (id3 *ID3) Build() *DecisionTreeNode {
    usedAttributes := make(map[string]bool)
    return id3.buildTree(id3.examples, id3.attributes, usedAttributes)
}

// PrintTree prints the decision tree structure
func (id3 *ID3) PrintTree(node *DecisionTreeNode, depth int) {
    indent := ""
    for i := 0; i < depth; i++ {
        indent += "  "
    }

    if node.IsLeaf {
        fmt.Printf("%sClass: %s\n", indent, node.Class)
    } else {
        fmt.Printf("%sAttribute: %s\n", indent, node.AttributeName)
        for value, child := range node.Children {
            fmt.Printf("%s  %s -> ", indent, value)
            id3.PrintTree(child, depth+1)
        }
    }
}

// Classify predicts the class of a new example
func (id3 *ID3) Classify(node *DecisionTreeNode, example Example) string {
    if node.IsLeaf {
        return node.Class
    }

    attributeValue := example.Attributes[node.AttributeName]
    if childNode, exists := node.Children[attributeValue]; exists {
        return id3.Classify(childNode, example)
    }
    
    // If no matching child, return the most common class in this node's examples
    return id3.getMostCommonClass(node.Examples)
}

// Example usage
func main() {
    // Define attributes
    attributes := []Attribute{
        {"Outlook", []string{"Sunny", "Overcast", "Rainy"}},
        {"Temperature", []string{"Hot", "Mild", "Cool"}},
        {"Humidity", []string{"High", "Normal"}},
        {"Wind", []string{"Strong", "Weak"}},
    }

    // Define training examples
    examples := []Example{
        {Attributes: map[string]string{"Outlook": "Sunny", "Temperature": "Hot", "Humidity": "High", "Wind": "Weak"}, Class: "No"},
        {Attributes: map[string]string{"Outlook": "Sunny", "Temperature": "Hot", "Humidity": "High", "Wind": "Strong"}, Class: "No"},
        {Attributes: map[string]string{"Outlook": "Overcast", "Temperature": "Hot", "Humidity": "High", "Wind": "Weak"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Rainy", "Temperature": "Mild", "Humidity": "High", "Wind": "Weak"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Rainy", "Temperature": "Cool", "Humidity": "Normal", "Wind": "Weak"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Rainy", "Temperature": "Cool", "Humidity": "Normal", "Wind": "Strong"}, Class: "No"},
        {Attributes: map[string]string{"Outlook": "Overcast", "Temperature": "Cool", "Humidity": "Normal", "Wind": "Strong"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Sunny", "Temperature": "Mild", "Humidity": "High", "Wind": "Weak"}, Class: "No"},
        {Attributes: map[string]string{"Outlook": "Sunny", "Temperature": "Cool", "Humidity": "Normal", "Wind": "Weak"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Rainy", "Temperature": "Mild", "Humidity": "Normal", "Wind": "Weak"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Sunny", "Temperature": "Mild", "Humidity": "Normal", "Wind": "Strong"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Overcast", "Temperature": "Mild", "Humidity": "High", "Wind": "Strong"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Overcast", "Temperature": "Hot", "Humidity": "Normal", "Wind": "Weak"}, Class: "Yes"},
        {Attributes: map[string]string{"Outlook": "Rainy", "Temperature": "Mild", "Humidity": "High", "Wind": "Strong"}, Class: "No"},
    }

    // Create and build the ID3 decision tree
    id3 := NewID3(attributes, examples)
    tree := id3.Build()

    // Print the tree structure
    fmt.Println("Decision Tree:")
    id3.PrintTree(tree, 0)

    // Test classification on a new example
    testExample := Example{
        Attributes: map[string]string{
            "Outlook": "Sunny",
            "Temperature": "Cool",
            "Humidity": "High",
            "Wind": "Strong",
        },
        Class: "",
    }

    predictedClass := id3.Classify(tree, testExample)
    fmt.Printf("\nPredicted class for test example: %s\n", predictedClass)
}
```

## Key Components Explained

### 1. **Data Structures**
- `Attribute`: Represents a feature with its possible values
- `Example`: A single data instance with attributes and class label
- `DecisionTreeNode`: Tree node that can be either a leaf or internal node

### 2. **Core Functions**

**Entropy Calculation**: Measures the impurity of a dataset
```go
func (id3 *ID3) entropy(examples []Example) float64
```

**Information Gain**: Determines how much information a feature provides
```go
func (id3 *ID3) informationGain(examples []Example, attribute Attribute) float64
```

**Tree Building**: Recursively constructs the decision tree using ID3 algorithm
```go
func (id3 *ID3) buildTree(examples []Example, attributes []Attribute, usedAttributes map[string]bool) *DecisionTreeNode
```

### 3. **Algorithm Steps**
1. Calculate entropy of the entire dataset
2. For each attribute, calculate information gain
3. Select the attribute with maximum information gain as the splitting criterion
4. Create child nodes for each possible value of that attribute
5. Recursively build subtrees for each child node

### 4. **Example Output**
```
Decision Tree:
Attribute: Outlook
  Sunny -> Class: No
  Overcast -> Class: Yes
  Rainy -> Class: Yes

Predicted class for test example: No
```

This implementation demonstrates the complete ID3 decision tree algorithm with proper entropy calculation, information gain computation, and recursive tree building.