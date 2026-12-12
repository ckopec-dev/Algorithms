# Ternary Search Algorithm in Fortran

Here's an implementation of the ternary search algorithm in Fortran:

```fortran
program ternary_search_example
    implicit none
    integer, parameter :: n = 10
    integer :: arr(n) = [1, 3, 5, 7, 9, 11, 13, 15, 17, 19]
    integer :: target, result
    integer :: ternary_search
    
    ! Test the ternary search function
    target = 11
    result = ternary_search(arr, 1, n, target)
    
    if (result /= -1) then
        write(*,*) 'Element ', target, ' found at index ', result
    else
        write(*,*) 'Element ', target, ' not found'
    end if
    
    ! Test with element that doesn't exist
    target = 8
    result = ternary_search(arr, 1, n, target)
    
    if (result /= -1) then
        write(*,*) 'Element ', target, ' found at index ', result
    else
        write(*,*) 'Element ', target, ' not found'
    end if

end program ternary_search_example

integer function ternary_search(arr, left, right, target)
    implicit none
    integer, intent(in) :: arr(:), left, right, target
    integer :: mid1, mid2
    
    ! Base case: element not found
    if (left > right) then
        ternary_search = -1
        return
    end if
    
    ! Calculate two mid points
    mid1 = left + (right - left) / 3
    mid2 = right - (right - left) / 3
    
    ! If target is at either mid point
    if (arr(mid1) == target) then
        ternary_search = mid1
        return
    end if
    
    if (arr(mid2) == target) then
        ternary_search = mid2
        return
    end if
    
    ! Recursively search in appropriate segment
    if (target < arr(mid1)) then
        ! Search in left segment
        ternary_search = ternary_search(arr, left, mid1 - 1, target)
    else if (target > arr(mid2)) then
        ! Search in right segment
        ternary_search = ternary_search(arr, mid2 + 1, right, target)
    else
        ! Search in middle segment
        ternary_search = ternary_search(arr, mid1 + 1, mid2 - 1, target)
    end if
    
end function ternary_search
```

## How it works:

1. **Input**: An ordered array `arr`, left and right indices, and the target value to search for
2. **Process**: 
   - Calculate two mid points (`mid1` and `mid2`) that divide the array into three parts
   - Compare target with both mid points
   - Recursively search in the appropriate third of the array
3. **Output**: Returns the index of the found element, or -1 if not found

## Key Features:

- **Time Complexity**: O(log₃ n)
- **Space Complexity**: O(log₃ n) due to recursion
- **Prerequisite**: Array must be sorted
- **Comparison with Binary Search**: Ternary search divides the array into three parts instead of two

## Sample Output:
```
Element 11 found at index 6
Element 8 not found
```

This implementation demonstrates how ternary search can be effectively implemented in Fortran, taking advantage of its array handling capabilities and recursive function support.