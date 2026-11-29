# Floyd's Cycle Detection Algorithm in Fortran

Here's an implementation of Floyd's cycle detection algorithm (also known as the "tortoise and hare" algorithm) in Fortran:

```fortran
program floyd_cycle_detection
    implicit none
    integer, parameter :: MAX_NODES = 100
    integer :: head
    integer :: i, j, k
    integer :: slow_ptr, fast_ptr
    
    ! Example linked list structure
    integer :: next(MAX_NODES)
    logical :: visited(MAX_NODES)
    
    ! Initialize the linked list with a cycle
    ! List: 1 -> 2 -> 3 -> 4 -> 5 -> 3 (cycle back to node 3)
    next(1) = 2
    next(2) = 3
    next(3) = 4
    next(4) = 5
    next(5) = 3  ! Creates cycle: 5 -> 3
    
    head = 1
    
    ! Floyd's Cycle Detection Algorithm
    slow_ptr = head
    fast_ptr = head
    
    ! Phase 1: Detect if there's a cycle
    do while (fast_ptr /= 0 .and. next(fast_ptr) /= 0)
        slow_ptr = next(slow_ptr)
        fast_ptr = next(next(fast_ptr))
        
        if (slow_ptr == fast_ptr) then
            print *, "Cycle detected!"
            ! Phase 2: Find the start of the cycle
            slow_ptr = head
            do while (slow_ptr /= fast_ptr)
                slow_ptr = next(slow_ptr)
                fast_ptr = next(fast_ptr)
            end do
            print *, "Start of cycle is node:", slow_ptr
            return
        end if
    end do
    
    print *, "No cycle detected"
    
end program floyd_cycle_detection
```

## How it works:

1. **Phase 1 - Cycle Detection**: 
   - Uses two pointers moving at different speeds
   - Slow pointer moves one step at a time
   - Fast pointer moves two steps at a time
   - If there's a cycle, they will eventually meet

2. **Phase 2 - Find Cycle Start**:
   - Reset slow pointer to head
   - Move both pointers one step at a time
   - The point where they meet is the start of the cycle

## Key Features:

- Uses integer array `next` to represent linked list structure
- Handles edge cases like empty lists or no cycles
- Returns the starting node of the cycle when found
- Demonstrates the classic O(n) time complexity and O(1) space complexity

The algorithm is commonly used in graph theory, linked list analysis, and detecting loops in computational problems.