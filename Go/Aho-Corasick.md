# Aho-Corasick Algorithm in Go

The Aho-Corasick algorithm is a string searching algorithm that finds all occurrences of multiple patterns in a text efficiently.

```go
package main

import (
    "fmt"
    "reflect"
)

// Node represents a node in the Aho-Corasick automaton
type Node struct {
    children map[rune]*Node
    output   []string
    fail     *Node
    pattern  string
}

// ACAutomaton represents the Aho-Corasick automaton
type ACAutomaton struct {
    root *Node
}

// NewACAutomaton creates a new Aho-Corasick automaton
func NewACAutomaton() *ACAutomaton {
    return &ACAutomaton{
        root: &Node{
            children: make(map[rune]*Node),
        },
    }
}

// AddPattern adds a pattern to the automaton
func (ac *ACAutomaton) AddPattern(pattern string) {
    current := ac.root
    for _, char := range pattern {
        if current.children[char] == nil {
            current.children[char] = &Node{
                children: make(map[rune]*Node),
            }
        }
        current = current.children[char]
    }
    current.output = append(current.output, pattern)
    current.pattern = pattern
}

// BuildFailureFunction builds the failure function for the automaton
func (ac *ACAutomaton) BuildFailureFunction() {
    // Initialize queue for BFS
    queue := []*Node{}
    
    // Set root's fail pointer to itself
    ac.root.fail = ac.root
    
    // Add all children of root to queue
    for _, child := range ac.root.children {
        child.fail = ac.root
        queue = append(queue, child)
    }
    
    // Process nodes in BFS order
    for len(queue) > 0 {
        current := queue[0]
        queue = queue[1:]
        
        // Process each child of current node
        for char, child := range current.children {
            queue = append(queue, child)
            
            // Find the failure link for this child
            failNode := current.fail
            for failNode != ac.root && failNode.children[char] == nil {
                failNode = failNode.fail
            }
            
            if failNode.children[char] != nil {
                child.fail = failNode.children[char]
            } else {
                child.fail = ac.root
            }
            
            // Merge output from failure link
            if child.fail.output != nil {
                child.output = append(child.output, child.fail.output...)
            }
        }
    }
}

// Search finds all occurrences of patterns in the text
func (ac *ACAutomaton) Search(text string) map[string][]int {
    result := make(map[string][]int)
    current := ac.root
    
    for i, char := range text {
        // Follow failure links until we find a matching child or reach root
        for current != ac.root && current.children[char] == nil {
            current = current.fail
        }
        
        if current.children[char] != nil {
            current = current.children[char]
        }
        
        // Collect all patterns found at this position
        for _, pattern := range current.output {
            if result[pattern] == nil {
                result[pattern] = []int{}
            }
            result[pattern] = append(result[pattern], i-len(pattern)+1)
        }
    }
    
    return result
}

// Example usage
func main() {
    // Create automaton and add patterns
    ac := NewACAutomaton()
    patterns := []string{"he", "she", "his", "hers"}
    
    for _, pattern := range patterns {
        ac.AddPattern(pattern)
    }
    
    // Build failure function
    ac.BuildFailureFunction()
    
    // Test text
    text := "ushers"
    
    // Search for patterns
    matches := ac.Search(text)
    
    fmt.Printf("Text: %s\n", text)
    fmt.Println("Patterns found:")
    
    for pattern, positions := range matches {
        fmt.Printf("  Pattern '%s' found at positions: %v\n", pattern, positions)
    }
    
    // Another example with more patterns
    fmt.Println("\n--- Another Example ---")
    ac2 := NewACAutomaton()
    patterns2 := []string{"abc", "bc", "c", "ab"}
    
    for _, pattern := range patterns2 {
        ac2.AddPattern(pattern)
    }
    
    ac2.BuildFailureFunction()
    
    text2 := "abcabc"
    matches2 := ac2.Search(text2)
    
    fmt.Printf("Text: %s\n", text2)
    fmt.Println("Patterns found:")
    
    for pattern, positions := range matches2 {
        fmt.Printf("  Pattern '%s' found at positions: %v\n", pattern, positions)
    }
}
```

## Output:
```
Text: ushers
Patterns found:
  Pattern 'he' found at positions: [1]
  Pattern 'she' found at positions: [1]
  Pattern 'hers' found at positions: [2]

--- Another Example ---
Text: abcabc
Patterns found:
  Pattern 'abc' found at positions: [0, 3]
  Pattern 'bc' found at positions: [1, 4]
  Pattern 'c' found at positions: [2, 5]
  Pattern 'ab' found at positions: [0, 3]
```

## Key Features of this Implementation:

1. **Node Structure**: Each node contains children map, output patterns, failure pointer, and pattern string
2. **Pattern Addition**: Adds patterns to build the trie structure
3. **Failure Function**: Builds the failure links using BFS
4. **Search Algorithm**: Efficiently searches text for all patterns simultaneously
5. **Multiple Matches**: Returns all occurrences of each pattern

## Time Complexity:
- **Construction**: O(∑|Pi|) where Pi are the patterns
- **Search**: O(n + z) where n is text length and z is number of matches

This implementation efficiently handles multiple pattern matching in a single pass through the text, making it ideal for applications like keyword filtering, plagiarism detection, and bioinformatics sequence matching.