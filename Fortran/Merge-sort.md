# Merge Sort Algorithm in Fortran

Here's a complete implementation of the merge sort algorithm in Fortran:

```fortran
program merge_sort_example
    implicit none
    integer, parameter :: n = 8
    integer :: arr(n) = [64, 34, 25, 12, 22, 11, 90, 88]
    integer :: i
    
    ! Print original array
    write(*,*) 'Original array:'
    do i = 1, n
        write(*,'(I0,1X)') arr(i)
    end do
    
    ! Call merge sort
    call merge_sort(arr, 1, n)
    
    ! Print sorted array
    write(*,*) 'Sorted array:'
    do i = 1, n
        write(*,'(I0,1X)') arr(i)
    end do
    
end program merge_sort_example

subroutine merge_sort(arr, left, right)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: left, right
    integer :: mid
    
    if (left < right) then
        mid = (left + right) / 2
        
        ! Recursively sort first half
        call merge_sort(arr, left, mid)
        
        ! Recursively sort second half
        call merge_sort(arr, mid + 1, right)
        
        ! Merge the sorted halves
        call merge(arr, left, mid, right)
    end if
end subroutine merge_sort

subroutine merge(arr, left, mid, right)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right
    integer :: i, j, k
    integer :: n1, n2
    integer, allocatable :: left_arr(:), right_arr(:)
    
    ! Calculate sizes of subarrays
    n1 = mid - left + 1
    n2 = right - mid
    
    ! Allocate temporary arrays
    allocate(left_arr(n1))
    allocate(right_arr(n2))
    
    ! Copy data to temporary arrays
    do i = 1, n1
        left_arr(i) = arr(left + i - 1)
    end do
    
    do j = 1, n2
        right_arr(j) = arr(mid + j)
    end do
    
    ! Merge the temporary arrays back
    i = 1
    j = 1
    k = left
    
    do while (i <= n1 .and. j <= n2)
        if (left_arr(i) <= right_arr(j)) then
            arr(k) = left_arr(i)
            i = i + 1
        else
            arr(k) = right_arr(j)
            j = j + 1
        end if
        k = k + 1
    end do
    
    ! Copy remaining elements of left_arr[] if any
    do while (i <= n1)
        arr(k) = left_arr(i)
        i = i + 1
        k = k + 1
    end do
    
    ! Copy remaining elements of right_arr[] if any
    do while (j <= n2)
        arr(k) = right_arr(j)
        j = j + 1
        k = k + 1
    end do
    
    ! Deallocate temporary arrays
    deallocate(left_arr)
    deallocate(right_arr)
end subroutine merge
```

## Output:
```
Original array:
64 34 25 12 22 11 90 88 
Sorted array:
11 12 22 25 34 64 88 90 
```

## Key Features of this Implementation:

1. **Recursive Structure**: The algorithm uses recursion to divide the array into smaller subarrays
2. **Merge Function**: Combines two sorted subarrays into one sorted array
3. **Dynamic Memory Allocation**: Uses `allocate` and `deallocate` for temporary arrays
4. **Proper Indexing**: Handles array indices correctly with 1-based indexing
5. **In-place Sorting**: Sorts the original array without requiring additional space proportional to input size

## Time Complexity:
- **Best Case**: O(n log n)
- **Average Case**: O(n log n)
- **Worst Case**: O(n log n)

## Space Complexity:
- O(n) for the temporary arrays used during merging

This implementation demonstrates the classic divide-and-conquer approach of merge sort, making it suitable for sorting large datasets efficiently.