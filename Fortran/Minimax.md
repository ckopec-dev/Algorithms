# Minimax Algorithm in Fortran

Here's a complete implementation of the Minimax algorithm in Fortran for a simple game tree:

```fortran
program minimax_example
    implicit none
    integer, parameter :: MAX_DEPTH = 4
    integer, parameter :: MAX_CHILDREN = 4
    integer :: game_tree(0:MAX_DEPTH, 1:MAX_CHILDREN)
    integer :: best_move
    integer :: alpha, beta
    
    ! Initialize game tree (example values)
    call initialize_game_tree()
    
    ! Display the game tree
    call display_tree()
    
    ! Run minimax algorithm
    write(*,*) 'Running Minimax Algorithm...'
    best_move = minimax(0, 0, .true., -1000, 1000)
    
    write(*,*) 'Best move value:', best_move
    write(*,*) 'Best move index:', best_move
    
contains

    subroutine initialize_game_tree()
        ! Initialize a sample game tree
        ! Level 0: root node (value = 0)
        game_tree(0,1) = 0
        
        ! Level 1: 3 children
        game_tree(1,1) = 3
        game_tree(1,2) = 5
        game_tree(1,3) = 2
        
        ! Level 2: 9 children (3*3)
        game_tree(2,1) = 2
        game_tree(2,2) = 3
        game_tree(2,3) = 4
        game_tree(2,4) = 1
        game_tree(2,5) = 6
        game_tree(2,6) = 7
        game_tree(2,7) = 8
        game_tree(2,8) = 9
        game_tree(2,9) = 5
        
        ! Level 3: 27 children (3*9)
        game_tree(3,1) = 3
        game_tree(3,2) = 4
        game_tree(3,3) = 5
        game_tree(3,4) = 6
        game_tree(3,5) = 7
        game_tree(3,6) = 8
        game_tree(3,7) = 9
        game_tree(3,8) = 10
        game_tree(3,9) = 11
        game_tree(3,10) = 12
        game_tree(3,11) = 13
        game_tree(3,12) = 14
        game_tree(3,13) = 15
        game_tree(3,14) = 16
        game_tree(3,15) = 17
        game_tree(3,16) = 18
        game_tree(3,17) = 19
        game_tree(3,18) = 20
        game_tree(3,19) = 21
        game_tree(3,20) = 22
        game_tree(3,21) = 23
        game_tree(3,22) = 24
        game_tree(3,23) = 25
        game_tree(3,24) = 26
        game_tree(3,25) = 27
        game_tree(3,26) = 28
        game_tree(3,27) = 29
        
        ! Terminal nodes (level 4)
        game_tree(4,1) = 3
        game_tree(4,2) = 5
        game_tree(4,3) = 2
        game_tree(4,4) = 6
        game_tree(4,5) = 8
        game_tree(4,6) = 9
        game_tree(4,7) = 1
        game_tree(4,8) = 4
        game_tree(4,9) = 7
        game_tree(4,10) = 3
        game_tree(4,11) = 6
        game_tree(4,12) = 9
        game_tree(4,13) = 2
        game_tree(4,14) = 5
        game_tree(4,15) = 8
        game_tree(4,16) = 1
        game_tree(4,17) = 4
        game_tree(4,18) = 7
        game_tree(4,19) = 3
        game_tree(4,20) = 6
        game_tree(4,21) = 9
        game_tree(4,22) = 2
        game_tree(4,23) = 5
        game_tree(4,24) = 8
        game_tree(4,25) = 1
        game_tree(4,26) = 4
        game_tree(4,27) = 7
    end subroutine initialize_game_tree

    function minimax(depth, node_index, is_maximizing, alpha, beta) result(value)
        implicit none
        integer, intent(in) :: depth, node_index, alpha, beta
        logical, intent(in) :: is_maximizing
        integer :: value, child_index, temp_value
        
        ! Base case: if we've reached maximum depth or terminal node
        if (depth == MAX_DEPTH) then
            value = game_tree(depth, node_index)
            return
        end if
        
        if (is_maximizing) then
            value = -1000
            
            ! Explore all children
            do child_index = 1, 3  ! Assuming 3 children per node
                temp_value = minimax(depth + 1, child_index, .false., alpha, beta)
                value = max(value, temp_value)
                alpha = max(alpha, value)
                
                ! Alpha-beta pruning
                if (beta <= alpha) then
                    exit  ! Prune remaining branches
                end if
            end do
            
        else
            value = 1000
            
            ! Explore all children
            do child_index = 1, 3  ! Assuming 3 children per node
                temp_value = minimax(depth + 1, child_index, .true., alpha, beta)
                value = min(value, temp_value)
                beta = min(beta, value)
                
                ! Alpha-beta pruning
                if (beta <= alpha) then
                    exit  ! Prune remaining branches
                end if
            end do
        end if
        
    end function minimax

    subroutine display_tree()
        implicit none
        integer :: i, j
        
        write(*,*) 'Game Tree Structure:'
        write(*,*) '===================='
        
        do i = 0, MAX_DEPTH
            write(*,*) 'Level ', i, ':'
            do j = 1, min(3**i, size(game_tree, 2))
                if (game_tree(i,j) /= 0) then
                    write(*,'(A,I1,A,I4)') '  Node ', j, ' = ', game_tree(i,j)
                end if
            end do
            write(*,*)
        end do
    end subroutine display_tree

end program minimax_example
```

## Key Features of this Implementation:

### 1. **Core Minimax Function**
- Recursive implementation with alpha-beta pruning
- Alternates between maximizing and minimizing players
- Handles depth tracking for game tree traversal

### 2. **Alpha-Beta Pruning**
- Implements early termination when branches are guaranteed to be worse
- Improves performance significantly over basic minimax

### 3. **Game Tree Structure**
- Uses a 2D array to represent the game tree
- Each level has up to 3 children (customizable)
- Terminal nodes contain actual game values

### 4. **Parameters**
- `MAX_DEPTH`: Maximum depth of the game tree
- `MAX_CHILDREN`: Maximum number of children per node
- Uses integer arrays for efficient memory usage

### 5. **Usage Example**
The program initializes a sample game tree and demonstrates the minimax algorithm running from the root node to determine the optimal move.

This implementation provides a solid foundation that can be adapted for specific game applications like tic-tac-toe, chess, or other turn-based games.