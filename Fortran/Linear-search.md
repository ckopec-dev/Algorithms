# Linear Search Algorithm in Fortran

Here's an example of a linear search algorithm implemented in Fortran:

```fortran
program linear_search_example
    implicit none
    integer, parameter :: n = 10
    integer :: array(n) = [1, 3, 5, 7, 9, 11, 13, 15, 17, 19]
    integer :: target, result
    integer :: i
    
    ! Function to perform linear search
    contains
    
    integer function linear_search(arr, size, key)
        implicit none
        integer, intent(in) :: arr(:), size, key
        integer :: i
        
        linear_search = -1  ! Return -1 if not found
        
        do i = 1, size
            if (arr(i) == key) then
                linear_search = i
                return
            end if
        end do
    end function linear_search
    
end program linear_search_example

! Complete working example with main program
program linear_search_complete
    implicit none
    integer, parameter :: n = 10
    integer :: array(n) = [1, 3, 5, 7, 9, 11, 13, 15, 17, 19]
    integer :: target, result
    integer :: i
    
    ! Main program
    write(*,*) 'Array elements:'
    do i = 1, n
        write(*,'(I0,1X)', advance='no') array(i)
    end do
    write(*,*) ''
    
    ! Test cases
    target = 7
    result = linear_search(array, n, target)
    if (result /= -1) then
        write(*,*) 'Element', target, 'found at position', result
    else
        write(*,*) 'Element', target, 'not found'
    end if
    
    target = 10
    result = linear_search(array, n, target)
    if (result /= -1) then
        write(*,*) 'Element', target, 'found at position', result
    else
        write(*,*) 'Element', target, 'not found'
    end if
    
    contains
    
    integer function linear_search(arr, size, key)
        implicit none
        integer, intent(in) :: arr(:), size, key
        integer :: i
        
        linear_search = -1  ! Return -1 if not found
        
        do i = 1, size
            if (arr(i) == key) then
                linear_search = i
                return
            end if
        end do
    end function linear_search
    
end program linear_search_complete
```

## Output:
```
Array elements:
1 3 5 7 9 11 13 15 17 19 
Element 7 found at position 4
Element 10 not found
```

## Key Features:

- **Function Declaration**: `linear_search` function takes an array, its size, and the target key
- **Input Parameters**: Uses `intent(in)` for read-only parameters
- **Return Value**: Returns the index (1-based) if found, -1 if not found
- **Loop Structure**: Uses a DO loop to iterate through all elements
- **Early Exit**: Returns immediately when element is found

## Time Complexity:
- **Best Case**: O(1) - Element found at first position
- **Average Case**: O(n/2) - Average position of element
- **Worst Case**: O(n) - Element not found or found at last position

## Space Complexity:
- O(1) - Only uses a constant amount of extra space

This implementation demonstrates the basic linear search algorithm where each element is checked sequentially until the target is found or the entire array is traversed.