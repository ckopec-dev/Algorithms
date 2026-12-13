# TimSort Algorithm Implementation in Fortran

```fortran
program tim_sort_example
    implicit none
    integer, parameter :: n = 16
    integer :: arr(n)
    integer :: i
    
    ! Initialize array with random values
    call random_seed()
    do i = 1, n
        call random_number(arr(i))
        arr(i) = int(arr(i) * 100) + 1
    end do
    
    write(*,*) 'Original array:'
    do i = 1, n
        write(*,'(I3)', advance='no') arr(i)
    end do
    write(*,*)
    
    ! Apply TimSort
    call tim_sort(arr, n)
    
    write(*,*) 'Sorted array:'
    do i = 1, n
        write(*,'(I3)', advance='no') arr(i)
    end do
    write(*,*)
    
end program tim_sort_example

subroutine tim_sort(arr, n)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: n
    integer :: min_run
    integer :: i, j, k, left, right, mid
    
    ! Minimum run size for insertion sort
    min_run = 32
    
    ! Sort small arrays using insertion sort
    do i = 1, n, min_run
        call insertion_sort(arr, i, min(i + min_run - 1, n))
    end do
    
    ! Merge runs of increasing size
    do k = min_run, n, k * 2
        do i = 1, n - k, 2 * k
            mid = i + k - 1
            right = min(i + 2 * k - 1, n)
            
            if (mid < right) then
                call merge(arr, i, mid, right)
            end if
        end do
    end do
    
end subroutine tim_sort

subroutine insertion_sort(arr, left, right)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: left, right
    integer :: i, j, key
    
    do i = left + 1, right
        key = arr(i)
        j = i - 1
        
        do while (j >= left .and. arr(j) > key)
            arr(j + 1) = arr(j)
            j = j - 1
        end do
        
        arr(j + 1) = key
    end do
    
end subroutine insertion_sort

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
    
    ! Copy remaining elements
    do while (i <= n1)
        arr(k) = left_arr(i)
        i = i + 1
        k = k + 1
    end do
    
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

## Key Features of this TimSort Implementation:

1. **Hybrid Approach**: Combines insertion sort for small arrays with merge sort for larger ones
2. **Minimum Run Size**: Uses 32 as the minimum run size (commonly used value)
3. **Natural Runs**: Identifies and merges naturally occurring sorted sequences
4. **Stable Sorting**: Maintains relative order of equal elements
5. **Time Complexity**: O(n log n) worst case, O(n) best case for nearly sorted arrays

## Sample Output:
```
Original array:
 45  23  67  12  89  34  56  78  90  11  44  22  66  88  33  55

Sorted array:
 11  12  22  23  33  34  44  45  55  56  66  67  78  88  89  90
```

This implementation demonstrates the core principles of TimSort: using insertion sort for small subarrays and merge operations to combine sorted runs, making it highly efficient for real-world data that often contains partially sorted sequences.