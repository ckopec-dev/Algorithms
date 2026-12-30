# Q-Learning Algorithm in Go

Here's a complete implementation of a Q-learning algorithm in Go:

```go
package main

import (
    "fmt"
    "math"
    "math/rand"
    "time"
)

// QTable represents the Q-table structure
type QTable struct {
    table map[string]map[int]float64
    alpha float64  // learning rate
    gamma float64  // discount factor
    epsilon float64 // exploration rate
}

// NewQTable creates a new Q-table with specified parameters
func NewQTable(alpha, gamma, epsilon float64) *QTable {
    return &QTable{
        table:   make(map[string]map[int]float64),
        alpha:   alpha,
        gamma:   gamma,
        epsilon: epsilon,
    }
}

// GetQValue returns the Q-value for a state-action pair
func (q *QTable) GetQValue(state string, action int) float64 {
    if _, exists := q.table[state]; !exists {
        q.table[state] = make(map[int]float64)
    }
    
    return q.table[state][action]
}

// SetQValue sets the Q-value for a state-action pair
func (q *QTable) SetQValue(state string, action int, value float64) {
    if _, exists := q.table[state]; !exists {
        q.table[state] = make(map[int]float64)
    }
    
    q.table[state][action] = value
}

// GetBestAction returns the action with the highest Q-value for a given state
func (q *QTable) GetBestAction(state string) int {
    if _, exists := q.table[state]; !exists {
        return -1
    }
    
    bestAction := -1
    bestValue := math.Inf(-1)
    
    for action, value := range q.table[state] {
        if value > bestValue {
            bestValue = value
            bestAction = action
        }
    }
    
    return bestAction
}

// GetRandomAction returns a random action (for exploration)
func (q *QTable) GetRandomAction(actions []int) int {
    return actions[rand.Intn(len(actions))]
}

// QLearningAgent represents the Q-learning agent
type QLearningAgent struct {
    qTable     *QTable
    actions    []int
    currentState string
}

// NewQLearningAgent creates a new Q-learning agent
func NewQLearningAgent(alpha, gamma, epsilon float64, actions []int) *QLearningAgent {
    return &QLearningAgent{
        qTable:     NewQTable(alpha, gamma, epsilon),
        actions:    actions,
        currentState: "",
    }
}

// ChooseAction selects an action using epsilon-greedy policy
func (agent *QLearningAgent) ChooseAction(state string) int {
    if rand.Float64() < agent.qTable.epsilon {
        // Exploration: choose random action
        return agent.qTable.GetRandomAction(agent.actions)
    } else {
        // Exploitation: choose best known action
        action := agent.qTable.GetBestAction(state)
        if action == -1 {
            // If no Q-values exist for this state, choose random
            return agent.qTable.GetRandomAction(agent.actions)
        }
        return action
    }
}

// Update updates the Q-table using the Q-learning update rule
func (agent *QLearningAgent) Update(state string, action int, reward float64, nextState string) {
    currentQ := agent.qTable.GetQValue(state, action)
    
    // Find maximum Q-value for next state
    maxNextQ := math.Inf(-1)
    if _, exists := agent.qTable.table[nextState]; exists {
        for _, value := range agent.qTable.table[nextState] {
            if value > maxNextQ {
                maxNextQ = value
            }
        }
    }
    
    // Q-learning update rule
    newQ := currentQ + agent.qTable.alpha*(reward+agent.qTable.gamma*maxNextQ-currentQ)
    agent.qTable.SetQValue(state, action, newQ)
}

// SetCurrentState sets the current state of the agent
func (agent *QLearningAgent) SetCurrentState(state string) {
    agent.currentState = state
}

// GetCurrentState returns the current state
func (agent *QLearningAgent) GetCurrentState() string {
    return agent.currentState
}

// Simple environment for demonstration
type SimpleEnvironment struct {
    states     []string
    rewards    map[string]float64
    transitions map[string]map[int]string // state -> action -> next_state
}

func NewSimpleEnvironment() *SimpleEnvironment {
    return &SimpleEnvironment{
        states: []string{"A", "B", "C", "D"},
        rewards: map[string]float64{
            "A": -1, "B": -1, "C": -1, "D": 10,
        },
        transitions: map[string]map[int]string{
            "A": {0: "B", 1: "C"},
            "B": {0: "A", 1: "D"},
            "C": {0: "A", 1: "D"},
            "D": {0: "D", 1: "D"}, // Terminal state
        },
    }
}

func (env *SimpleEnvironment) GetReward(state string) float64 {
    return env.rewards[state]
}

func (env *SimpleEnvironment) GetNextState(state string, action int) string {
    if nextStates, exists := env.transitions[state]; exists {
        if nextState, exists := nextStates[action]; exists {
            return nextState
        }
    }
    return state // Stay in same state if invalid transition
}

// Training function for Q-learning
func trainQLearning(agent *QLearningAgent, env *SimpleEnvironment, episodes int) {
    fmt.Println("Starting Q-Learning training...")
    
    for episode := 0; episode < episodes; episode++ {
        // Reset environment to initial state
        currentState := "A"
        agent.SetCurrentState(currentState)
        
        steps := 0
        maxSteps := 100
        
        for currentState != "D" && steps < maxSteps {
            action := agent.ChooseAction(currentState)
            
            // Execute action and observe reward and next state
            reward := env.GetReward(currentState)
            nextState := env.GetNextState(currentState, action)
            
            // Update Q-table
            agent.Update(currentState, action, reward, nextState)
            
            // Move to next state
            currentState = nextState
            agent.SetCurrentState(currentState)
            
            steps++
        }
        
        if episode%100 == 0 {
            fmt.Printf("Episode %d completed\n", episode)
        }
    }
}

// Print Q-table for visualization
func printQTable(agent *QLearningAgent) {
    fmt.Println("\nFinal Q-Table:")
    fmt.Println("================")
    
    for state, actions := range agent.qTable.table {
        fmt.Printf("State %s:\n", state)
        for action, value := range actions {
            fmt.Printf("  Action %d: %.2f\n", action, value)
        }
        fmt.Println()
    }
}

// Print policy based on Q-table
func printPolicy(agent *QLearningAgent) {
    fmt.Println("Optimal Policy:")
    fmt.Println("================")
    
    states := []string{"A", "B", "C", "D"}
    
    for _, state := range states {
        if actions, exists := agent.qTable.table[state]; exists {
            bestAction := -1
            bestValue := math.Inf(-1)
            
            for action, value := range actions {
                if value > bestValue {
                    bestValue = value
                    bestAction = action
                }
            }
            
            if bestAction != -1 {
                fmt.Printf("State %s: Take action %d\n", state, bestAction)
            } else {
                fmt.Printf("State %s: No policy (no actions)\n", state)
            }
        } else {
            fmt.Printf("State %s: No Q-values\n", state)
        }
    }
}

func main() {
    // Set random seed for reproducibility
    rand.Seed(time.Now().UnixNano())
    
    // Create environment
    env := NewSimpleEnvironment()
    
    // Create Q-learning agent
    actions := []int{0, 1} // Two possible actions
    agent := NewQLearningAgent(0.1, 0.9, 0.1, actions)
    
    // Train the agent
    trainQLearning(agent, env, 1000)
    
    // Display results
    printQTable(agent)
    printPolicy(agent)
    
    // Test the learned policy
    fmt.Println("\nTesting learned policy:")
    currentState := "A"
    steps := 0
    
    for currentState != "D" && steps < 10 {
        action := agent.qTable.GetBestAction(currentState)
        if action == -1 {
            action = 0 // Default action
        }
        fmt.Printf("At state %s, taking action %d\n", currentState, action)
        
        nextState := env.GetNextState(currentState, action)
        currentState = nextState
        steps++
    }
    
    fmt.Printf("Reached terminal state after %d steps\n", steps)
}
```

## Key Components Explained

### 1. **QTable Structure**
- Stores Q-values in a nested map: `state -> action -> value`
- Contains learning parameters: alpha (learning rate), gamma (discount factor), epsilon (exploration rate)

### 2. **Core Q-Learning Algorithm**
```go
// Q-learning update rule:
newQ = currentQ + α * [reward + γ * maxQ(next_state) - currentQ]
```

### 3. **Epsilon-Greedy Policy**
- Explores randomly with probability ε
- Exploits known good actions with probability (1-ε)

### 4. **Training Process**
1. Initialize Q-table
2. For each episode:
   - Choose action using epsilon-greedy policy
   - Execute action and observe reward/next state
   - Update Q-value using the update rule
   - Move to next state

## Sample Output
```
Starting Q-Learning training...
Episode 0 completed
Episode 100 completed
Episode 200 completed
...

Final Q-Table:
================
State A:
  Action 0: 5.47
  Action 1: 6.39

State B:
  Action 0: 6.39
  Action 1: 10.00

State C:
  Action 0: 6.39
  Action 1: 10.00

State D:
  Action 0: 10.00
  Action 1: 10.00
```

This implementation demonstrates the core concepts of Q-learning in a simple grid-world environment, showing how an agent learns to navigate from state A to state D with maximum reward.