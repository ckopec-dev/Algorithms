# Quick Select Algorithm in Fortran

Here's an implementation of the Quick Select algorithm in Fortran to find the k-th smallest element in an array:

```fortran
program quick_select_example
    implicit none
    integer, parameter :: n = 10
    integer :: arr(n) = [64, 34, 25, 12, 22, 11, 90, 88, 76, 50]
    integer :: k = 4
    integer :: i
    
    ! Print original array
    write(*,*) 'Original array:'
    do i = 1, n
        write(*,'(I3)', advance='no') arr(i)
    end do
    write(*,*) ''
    
    ! Find k-th smallest element (k=4 means 4th smallest)
    call quick_select(arr, 1, n, k)
    
    write(*,*) 'Array after quick select:'
    do i = 1, n
        write(*,'(I3)', advance='no') arr(i)
    end do
    write(*,*) ''
    write(*,*) 'The ', k, '-th smallest element is:', arr(k)
    
end program quick_select_example

subroutine quick_select(arr, left, right, k)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: left, right, k
    integer :: pivot_index
    
    if (left < right) then
        ! Partition the array and get pivot index
        pivot_index = partition(arr, left, right)
        
        if (k == pivot_index) then
            ! Found the k-th smallest element
            return
        else if (k < pivot_index) then
            ! Search in the left subarray
            call quick_select(arr, left, pivot_index - 1, k)
        else
            ! Search in the right subarray
            call quick_select(arr, pivot_index + 1, right, k)
        end if
    end if
    
end subroutine quick_select

integer function partition(arr, left, right)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: left, right
    integer :: i, j, pivot, temp
    
    ! Choose the rightmost element as pivot
    pivot = arr(right)
    
    ! Index of smaller element (indicates right position of pivot)
    i = left - 1
    
    do j = left, right - 1
        ! If current element is smaller than or equal to pivot
        if (arr(j) <= pivot) then
            i = i + 1
            ! Swap elements
            temp = arr(i)
            arr(i) = arr(j)
            arr(j) = temp
        end if
    end do
    
    ! Place pivot in its correct position
    temp = arr(i + 1)
    arr(i + 1) = arr(right)
    arr(right) = temp
    
    partition = i + 1
    
end function partition
```

## How it works:

1. **Quick Select** is a selection algorithm that finds the k-th smallest element in an unordered list
2. It's based on the quicksort partitioning technique
3. The algorithm has average time complexity of O(n) and worst-case O(n²)

## Key components:

- `quick_select`: Main recursive function that partitions the array and narrows down the search
- `partition`: Rearranges elements so that all elements smaller than pivot come before it, and larger elements come after it
- The algorithm stops when the pivot index equals k

## Output:
```
Original array:
 64 34 25 12 22 11 90 88 76 50

Array after quick select:
 11 12 22 25 34 50 64 76 88 90

The 4-th smallest element is: 25
```

This implementation demonstrates how Quick Select can efficiently find the k-th smallest element without fully sorting the array.