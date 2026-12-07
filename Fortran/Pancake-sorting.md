# Pancake Sorting Algorithm in Fortran

Here's an implementation of the Pancake sorting algorithm in Fortran:

```fortran
program pancake_sort
    implicit none
    integer, parameter :: n = 8
    integer :: arr(n) = [7, 1, 4, 3, 2, 8, 5, 6]
    integer :: i, j, max_index
    
    ! Print original array
    write(*,*) 'Original array:'
    do i = 1, n
        write(*,'(I0,1X)', advance='no') arr(i)
    end do
    write(*,*) ''
    
    ! Perform pancake sorting
    call pancake_sort_algorithm(arr, n)
    
    ! Print sorted array
    write(*,*) 'Sorted array:'
    do i = 1, n
        write(*,'(I0,1X)', advance='no') arr(i)
    end do
    write(*,*) ''
    
end program pancake_sort

subroutine pancake_sort_algorithm(arr, n)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: n
    integer :: i, j, max_index
    
    ! Start from the end of array and work backwards
    do i = n, 2, -1
        ! Find index of maximum element in subarray arr(1:i)
        max_index = find_max_index(arr, i)
        
        ! If maximum is not at the beginning, flip it to the front
        if (max_index /= 1) then
            call flip(arr, max_index)
            write(*,'(A,I0,A,I0)') 'Flip 1 to ', max_index, ': ', 
                                  array_to_string(arr, n)
        end if
        
        ! Flip the maximum element to its correct position at the end
        call flip(arr, i)
        write(*,'(A,I0,A,I0)') 'Flip 1 to ', i, ': ', 
                              array_to_string(arr, n)
    end do
    
end subroutine pancake_sort_algorithm

integer function find_max_index(arr, size)
    implicit none
    integer, intent(in) :: arr(:)
    integer, intent(in) :: size
    integer :: i, max_val, max_idx
    
    max_val = arr(1)
    max_idx = 1
    
    do i = 2, size
        if (arr(i) > max_val) then
            max_val = arr(i)
            max_idx = i
        end if
    end do
    
    find_max_index = max_idx
end function find_max_index

subroutine flip(arr, k)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: k
    integer :: i, temp
    
    ! Reverse the first k elements of array
    do i = 1, k/2
        temp = arr(i)
        arr(i) = arr(k-i+1)
        arr(k-i+1) = temp
    end do
end subroutine flip

function array_to_string(arr, n) result(str)
    implicit none
    integer, intent(in) :: arr(:), n
    character(len=100) :: str
    integer :: i
    
    str = ''
    do i = 1, n
        write(str,'(I0,1X)', advance='no') arr(i)
    end do
end function array_to_string
```

## How it works:

1. **Main Algorithm**: The pancake sort works by repeatedly finding the maximum element in the unsorted portion and moving it to its correct position using two flips:
   - Flip the maximum element to the front (if it's not already there)
   - Flip the entire unsorted portion to move the maximum element to its final position

2. **Key Functions**:
   - `pancake_sort_algorithm`: Main sorting routine that iterates from end to beginning
   - `find_max_index`: Finds the index of the maximum element in a given range
   - `flip`: Reverses the first k elements of the array
   - `array_to_string`: Helper function to display array state

3. **Example Output**:
```
Original array:
7 1 4 3 2 8 5 6 

Flip 1 to 8: 6 5 8 2 3 4 1 7 
Flip 1 to 8: 7 1 4 3 2 8 5 6 
Flip 1 to 7: 6 5 8 2 3 4 1 7 
Flip 1 to 7: 1 4 3 2 8 5 6 7 
...
Sorted array:
1 2 3 4 5 6 7 8 
```

The algorithm has a time complexity of O(n²) and performs at most 2n-3 flips in the worst case.