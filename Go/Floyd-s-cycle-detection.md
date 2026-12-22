# Floyd's Cycle Detection Algorithm in Go

Floyd's Cycle Detection Algorithm (also known as the "Tortoise and Hare" algorithm) is used to detect cycles in linked lists. Here's an implementation in Go:

```go
package main

import "fmt"

// ListNode represents a node in a linked list
type ListNode struct {
    Val  int
    Next *ListNode
}

// hasCycle detects if there's a cycle in the linked list
func hasCycle(head *ListNode) bool {
    // Handle edge cases: empty list or single node
    if head == nil || head.Next == nil {
        return false
    }
    
    // Initialize two pointers
    slow := head      // Tortoise - moves one step at a time
    fast := head      // Hare - moves two steps at a time
    
    // Traverse the list
    for fast != nil && fast.Next != nil {
        slow = slow.Next        // Move slow pointer one step
        fast = fast.Next.Next   // Move fast pointer two steps
        
        // If they meet, there's a cycle
        if slow == fast {
            return true
        }
    }
    
    // If we reach here, no cycle exists
    return false
}

// detectCycle finds the starting node of the cycle (if exists)
func detectCycle(head *ListNode) *ListNode {
    if head == nil || head.Next == nil {
        return nil
    }
    
    // Phase 1: Detect if cycle exists
    slow := head
    fast := head
    
    for fast != nil && fast.Next != nil {
        slow = slow.Next
        fast = fast.Next.Next
        
        if slow == fast {
            break // Cycle detected
        }
    }
    
    // If no cycle found
    if fast == nil || fast.Next == nil {
        return nil
    }
    
    // Phase 2: Find the start of the cycle
    // Move one pointer to head, keep other at meeting point
    slow = head
    for slow != fast {
        slow = slow.Next
        fast = fast.Next
    }
    
    return slow // This is the start of the cycle
}

// Helper function to create a linked list with cycle for testing
func createCycleList() *ListNode {
    // Create nodes: 1 -> 2 -> 3 -> 4 -> 2 (cycle back to node 2)
    head := &ListNode{Val: 1}
    node2 := &ListNode{Val: 2}
    node3 := &ListNode{Val: 3}
    node4 := &ListNode{Val: 4}
    
    head.Next = node2
    node2.Next = node3
    node3.Next = node4
    node4.Next = node2 // Creates cycle back to node2
    
    return head
}

// Helper function to create a normal linked list without cycle
func createNormalList() *ListNode {
    head := &ListNode{Val: 1}
    node2 := &ListNode{Val: 2}
    node3 := &ListNode{Val: 3}
    node4 := &ListNode{Val: 4}
    
    head.Next = node2
    node2.Next = node3
    node3.Next = node4
    
    return head
}

func main() {
    // Test with cycle list
    fmt.Println("Testing with cycle list:")
    cycleList := createCycleList()
    hasCycleResult := hasCycle(cycleList)
    fmt.Printf("Has cycle: %t\n", hasCycleResult)
    
    cycleStart := detectCycle(cycleList)
    if cycleStart != nil {
        fmt.Printf("Cycle starts at node with value: %d\n", cycleStart.Val)
    }
    
    // Test with normal list
    fmt.Println("\nTesting with normal list:")
    normalList := createNormalList()
    hasCycleResult2 := hasCycle(normalList)
    fmt.Printf("Has cycle: %t\n", hasCycleResult2)
    
    cycleStart2 := detectCycle(normalList)
    if cycleStart2 != nil {
        fmt.Printf("Cycle starts at node with value: %d\n", cycleStart2.Val)
    } else {
        fmt.Println("No cycle found")
    }
}
```

## How the Algorithm Works

### Phase 1 - Cycle Detection:
1. Use two pointers: `slow` (tortoise) and `fast` (hare)
2. `slow` moves one step at a time
3. `fast` moves two steps at a time
4. If there's a cycle, they will eventually meet

### Phase 2 - Finding Cycle Start:
1. When they meet, reset one pointer to the head
2. Move both pointers one step at a time
3. The point where they meet again is the start of the cycle

## Time and Space Complexity

- **Time Complexity**: O(n) where n is the number of nodes
- **Space Complexity**: O(1) - only using two pointers

## Output Example
```
Testing with cycle list:
Has cycle: true
Cycle starts at node with value: 2

Testing with normal list:
Has cycle: false
No cycle found
```