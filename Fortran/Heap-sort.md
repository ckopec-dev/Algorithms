# Heap Sort Algorithm in Fortran

Here's an implementation of the heap sort algorithm in Fortran:

```fortran
program heap_sort_example
    implicit none
    integer, parameter :: n = 10
    integer :: arr(n) = [64, 34, 25, 12, 22, 11, 90, 88, 76, 50]
    integer :: i
    
    ! Print original array
    write(*,*) 'Original array:'
    do i = 1, n
        write(*,'(I0,1X)', advance='no') arr(i)
    end do
    write(*,*)
    
    ! Perform heap sort
    call heap_sort(arr, n)
    
    ! Print sorted array
    write(*,*) 'Sorted array:'
    do i = 1, n
        write(*,'(I0,1X)', advance='no') arr(i)
    end do
    write(*,*)
    
end program heap_sort_example

subroutine heap_sort(arr, n)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: n
    integer :: i
    
    ! Build max heap
    do i = n/2, 1, -1
        call heapify(arr, n, i)
    end do
    
    ! Extract elements from heap one by one
    do i = n, 2, -1
        ! Move current root to end
        call swap(arr(1), arr(i))
        
        ! Call heapify on the reduced heap
        call heapify(arr, i-1, 1)
    end do
    
end subroutine heap_sort

subroutine heapify(arr, n, i)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: n, i
    integer :: largest, left, right
    
    largest = i
    left = 2 * i
    right = 2 * i + 1
    
    ! If left child exists and is greater than root
    if (left <= n .and. arr(left) > arr(largest)) then
        largest = left
    end if
    
    ! If right child exists and is greater than largest so far
    if (right <= n .and. arr(right) > arr(largest)) then
        largest = right
    end if
    
    ! If largest is not root
    if (largest /= i) then
        call swap(arr(i), arr(largest))
        
        ! Recursively heapify the affected sub-tree
        call heapify(arr, n, largest)
    end if
    
end subroutine heapify

subroutine swap(a, b)
    implicit none
    integer, intent(inout) :: a, b
    integer :: temp
    
    temp = a
    a = b
    b = temp
    
end subroutine swap
```

## How it works:

1. **Heapify subroutine**: Maintains the heap property by ensuring that each parent node is greater than its children
2. **Heap_sort subroutine**: 
   - First builds a max heap from the input array
   - Then repeatedly extracts the maximum element and rebuilds the heap
3. **Swap subroutine**: Used to exchange elements during sorting

## Sample Output:
```
Original array:
64 34 25 12 22 11 90 88 76 50 

Sorted array:
11 12 22 25 34 50 64 76 88 90 
```

The algorithm has a time complexity of O(n log n) and space complexity of O(1).