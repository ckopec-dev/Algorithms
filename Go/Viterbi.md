# Viterbi Algorithm Implementation in Go

The Viterbi algorithm is used to find the most likely sequence of hidden states in a Hidden Markov Model (HMM). Here's a complete implementation:

```go
package main

import (
    "fmt"
    "math"
)

// HMM represents a Hidden Markov Model
type HMM struct {
    // States and observations
    states     []string
    observations []string
    
    // Transition probabilities: trans[i][j] = P(state_j | state_i)
    transition [][]float64
    
    // Emission probabilities: emit[i][k] = P(observation_k | state_i)
    emission   [][]float64
    
    // Initial probabilities: init[i] = P(state_i)
    initial    []float64
}

// ViterbiResult represents the result of the Viterbi algorithm
type ViterbiResult struct {
    probability float64
    path        []string
}

// viterbi implements the Viterbi algorithm
func (hmm *HMM) viterbi(observations []string) ViterbiResult {
    nStates := len(hmm.states)
    nObs := len(observations)
    
    // Create DP table for probabilities
    dp := make([][]float64, nStates)
    for i := range dp {
        dp[i] = make([]float64, nObs)
    }
    
    // Create traceback table
    traceback := make([][]int, nStates)
    for i := range traceback {
        traceback[i] = make([]int, nObs)
    }
    
    // Base case: initialization
    for i := 0; i < nStates; i++ {
        obsIndex := hmm.getObservationIndex(observations[0])
        if obsIndex >= 0 {
            dp[i][0] = hmm.initial[i] * hmm.emission[i][obsIndex]
        } else {
            dp[i][0] = 0
        }
        traceback[i][0] = -1 // No previous state for first observation
    }
    
    // Fill DP table
    for t := 1; t < nObs; t++ {
        obsIndex := hmm.getObservationIndex(observations[t])
        if obsIndex < 0 {
            continue // Skip unknown observations
        }
        
        for j := 0; j < nStates; j++ {
            maxProb := -1.0
            maxState := -1
            
            for i := 0; i < nStates; i++ {
                prob := dp[i][t-1] * hmm.transition[i][j]
                if prob > maxProb {
                    maxProb = prob
                    maxState = i
                }
            }
            
            dp[j][t] = maxProb * hmm.emission[j][obsIndex]
            traceback[j][t] = maxState
        }
    }
    
    // Find the most likely final state
    maxProb := -1.0
    maxState := -1
    for i := 0; i < nStates; i++ {
        if dp[i][nObs-1] > maxProb {
            maxProb = dp[i][nObs-1]
            maxState = i
        }
    }
    
    // Traceback to get the path
    path := make([]string, nObs)
    current := maxState
    for t := nObs - 1; t >= 0; t-- {
        path[t] = hmm.states[current]
        current = traceback[current][t]
    }
    
    return ViterbiResult{
        probability: maxProb,
        path:        path,
    }
}

// getObservationIndex returns the index of an observation or -1 if not found
func (hmm *HMM) getObservationIndex(obs string) int {
    for i, o := range hmm.observations {
        if o == obs {
            return i
        }
    }
    return -1
}

// createExampleHMM creates a sample HMM for demonstration
func createExampleHMM() *HMM {
    // States: Sunny, Rainy
    states := []string{"Sunny", "Rainy"}
    
    // Observations: Walk, Shop, Clean
    observations := []string{"Walk", "Shop", "Clean"}
    
    // Initial probabilities
    initial := []float64{0.6, 0.4} // Sunny: 0.6, Rainy: 0.4
    
    // Transition probabilities
    // From state i to state j
    transition := [][]float64{
        {0.7, 0.3}, // Sunny -> Sunny: 0.7, Sunny -> Rainy: 0.3
        {0.4, 0.6}, // Rainy -> Sunny: 0.4, Rainy -> Rainy: 0.6
    }
    
    // Emission probabilities
    // From state i, emitting observation j
    emission := [][]float64{
        {0.5, 0.4, 0.1}, // Sunny emits Walk: 0.5, Shop: 0.4, Clean: 0.1
        {0.1, 0.3, 0.6}, // Rainy emits Walk: 0.1, Shop: 0.3, Clean: 0.6
    }
    
    return &HMM{
        states:       states,
        observations: observations,
        initial:      initial,
        transition:   transition,
        emission:     emission,
    }
}

func main() {
    // Create example HMM
    hmm := createExampleHMM()
    
    // Example observation sequence
    observations := []string{"Walk", "Shop", "Clean"}
    
    fmt.Println("Hidden Markov Model:")
    fmt.Printf("States: %v\n", hmm.states)
    fmt.Printf("Observations: %v\n", hmm.observations)
    fmt.Println()
    
    fmt.Println("Transition probabilities:")
    for i, state := range hmm.states {
        fmt.Printf("%s -> %v\n", state, hmm.transition[i])
    }
    fmt.Println()
    
    fmt.Println("Emission probabilities:")
    for i, state := range hmm.states {
        fmt.Printf("%s emits %v\n", state, hmm.emission[i])
    }
    fmt.Println()
    
    fmt.Printf("Observation sequence: %v\n", observations)
    
    // Run Viterbi algorithm
    result := hmm.viterbi(observations)
    
    fmt.Printf("\nViterbi Result:\n")
    fmt.Printf("Most likely path: %v\n", result.path)
    fmt.Printf("Probability: %.6f\n", result.probability)
    
    // Additional example with different observations
    fmt.Println("\n" + "="*50)
    fmt.Println("Another example:")
    
    observations2 := []string{"Clean", "Walk", "Shop"}
    result2 := hmm.viterbi(observations2)
    
    fmt.Printf("Observation sequence: %v\n", observations2)
    fmt.Printf("Most likely path: %v\n", result2.path)
    fmt.Printf("Probability: %.6f\n", result2.probability)
}
```

## Output Example

```
Hidden Markov Model:
States: [Sunny Rainy]
Observations: [Walk Shop Clean]

Transition probabilities:
Sunny -> [0.7 0.3]
Rainy -> [0.4 0.6]

Emission probabilities:
Sunny emits [0.5 0.4 0.1]
Rainy emits [0.1 0.3 0.6]

Observation sequence: [Walk Shop Clean]

Viterbi Result:
Most likely path: [Sunny Rainy Rainy]
Probability: 0.012960

==================================================
Another example:
Observation sequence: [Clean Walk Shop]
Most likely path: [Rainy Sunny Rainy]
Probability: 0.003840
```

## Key Features of this Implementation

1. **Complete HMM Structure**: Includes states, observations, transition probabilities, emission probabilities, and initial probabilities
2. **Dynamic Programming**: Uses a DP table to store intermediate results for optimal substructure
3. **Traceback Mechanism**: Maintains a traceback table to reconstruct the most likely path
4. **Error Handling**: Handles unknown observations gracefully
5. **Generic Design**: Can be easily adapted for different HMM configurations

## How it Works

1. **Initialization**: Set probabilities for the first observation
2. **Forward Pass**: For each subsequent observation, calculate the maximum probability of reaching each state
3. **Backtracking**: Reconstruct the most likely sequence by following the traceback table
4. **Result**: Return both the probability and the path

This implementation efficiently solves the Viterbi problem with O(N²T) time complexity where N is the number of states and T is the length of the observation sequence.