# Skip List Search Algorithm in Fortran

Here's an implementation of a skip list search algorithm in Fortran:

```fortran
program skip_list_search_example
    implicit none
    
    ! Skip list node structure
    type :: node
        integer :: key
        integer :: value
        type(node), pointer :: forward(:)  ! Array of pointers to next nodes at different levels
    end type node
    
    ! Skip list parameters
    integer, parameter :: MAX_LEVEL = 16
    integer, parameter :: P = 4  ! Probability factor (P = 1/4)
    
    ! Global variables
    type(node), pointer :: header
    integer :: current_level
    
    ! Function prototypes
    integer function random_level()
        implicit none
    end function random_level
    
    ! Initialize skip list
    call init_skip_list()
    
    ! Search for some keys
    call search_and_display(5)
    call search_and_display(15)
    call search_and_display(25)
    call search_and_display(35)
    
    ! Cleanup
    call cleanup_skip_list()
    
contains
    
    subroutine init_skip_list()
        implicit none
        integer :: i
        
        ! Create header node
        allocate(header)
        header%key = -1
        header%value = -1
        allocate(header%forward(MAX_LEVEL))
        
        ! Initialize all forward pointers to null
        do i = 1, MAX_LEVEL
            nullify(header%forward(i))
        end do
        
        current_level = 1
    end subroutine init_skip_list
    
    function skip_list_search(key) result(found)
        implicit none
        integer, intent(in) :: key
        logical :: found
        type(node), pointer :: current
        integer :: i
        
        ! Start from the highest level
        current => header
        
        ! Search from top to bottom
        do i = current_level, 1, -1
            ! Move forward while key is greater than current node's key
            do while (associated(current%forward(i)) .and. &
                     current%forward(i)%key < key)
                current => current%forward(i)
            end do
        end do
        
        ! Move one step forward to check if we found the key
        current => current%forward(1)
        
        ! Check if we found the key
        found = associated(current) .and. current%key == key
    end function skip_list_search
    
    subroutine search_and_display(key)
        implicit none
        integer, intent(in) :: key
        logical :: found
        
        found = skip_list_search(key)
        
        if (found) then
            write(*,*) "Key ", key, " found in skip list"
        else
            write(*,*) "Key ", key, " not found in skip list"
        end if
    end subroutine search_and_display
    
    function random_level() result(level)
        implicit none
        integer :: level
        integer :: rand_val
        
        level = 1
        do while (level < MAX_LEVEL)
            ! Generate random number between 0 and P-1
            rand_val = mod(int(1000.0 * rand()), P)  ! Simple pseudo-random generator
            if (rand_val == 0) then
                level = level + 1
            else
                exit
            end if
        end do
    end function random_level
    
    subroutine cleanup_skip_list()
        implicit none
        type(node), pointer :: current, next_node
        integer :: i
        
        ! Simple cleanup - in practice, you'd need to free all nodes
        ! This is a simplified version for demonstration
        deallocate(header%forward)
        deallocate(header)
    end subroutine cleanup_skip_list
    
end program skip_list_search_example
```

## Key Features of this Implementation:

### 1. **Node Structure**
```fortran
type :: node
    integer :: key
    integer :: value
    type(node), pointer :: forward(:)  ! Array of pointers to next nodes at different levels
end type node
```

### 2. **Search Algorithm Logic**
- Starts from the highest level in the skip list
- Traverses horizontally until finding a node with key greater than target
- Moves down to the next level
- Continues until reaching the bottom level
- Compares final position with target key

### 3. **Time Complexity**
- **Average Case**: O(log n)
- **Worst Case**: O(n)

### 4. **Space Complexity**
- O(n log n) for the skip list structure

### 5. **Key Functions**
- `skip_list_search()`: Main search routine
- `random_level()`: Determines node level during insertion
- `init_skip_list()`: Initializes the skip list structure

This implementation demonstrates the core concept of skip list search where you navigate through multiple levels of the data structure to efficiently find elements, similar to how you might search through a multi-level index.