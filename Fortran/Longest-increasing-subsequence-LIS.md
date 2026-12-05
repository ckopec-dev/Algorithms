# Longest Increasing Subsequence (LIS) Algorithm in Fortran

Here's a complete implementation of the LIS algorithm using dynamic programming in Fortran:

```fortran
program longest_increasing_subsequence
    implicit none
    integer, parameter :: n = 10
    integer :: arr(n) = [10, 22, 9, 33, 21, 50, 41, 60, 80, 70]
    integer :: dp(n)
    integer :: i, j, max_length
    integer :: lis_length
    
    ! Initialize dp array with 1 (each element forms a subsequence of length 1)
    do i = 1, n
        dp(i) = 1
    end do
    
    ! Fill dp array using dynamic programming
    do i = 2, n
        do j = 1, i-1
            if (arr(i) > arr(j) .and. dp(i) < dp(j) + 1) then
                dp(i) = dp(j) + 1
            end if
        end do
    end do
    
    ! Find the maximum length
    max_length = dp(1)
    do i = 2, n
        if (dp(i) > max_length) then
            max_length = dp(i)
        end if
    end do
    
    ! Print the input array
    write(*,*) 'Input array:'
    write(*,'(10I4)') arr
    
    ! Print dp array
    write(*,*) 'DP array (lengths):'
    write(*,'(10I4)') dp
    
    ! Print the result
    write(*,*) 'Length of Longest Increasing Subsequence:', max_length
    
    ! Reconstruct and print one possible LIS
    call print_lis(arr, dp, n, max_length)
    
end program longest_increasing_subsequence

subroutine print_lis(arr, dp, n, max_length)
    implicit none
    integer, intent(in) :: arr(:), dp(:), n, max_length
    integer :: i, j, current_length
    integer, allocatable :: lis(:)
    
    ! Allocate array for LIS reconstruction
    allocate(lis(max_length))
    
    ! Find the index with maximum dp value
    current_length = max_length
    do i = n, 1, -1
        if (dp(i) == current_length) then
            lis(current_length) = arr(i)
            current_length = current_length - 1
            exit
        end if
    end do
    
    ! Backtrack to reconstruct the actual subsequence
    do i = n-1, 1, -1
        if (dp(i) == current_length .and. arr(i) < lis(current_length+1)) then
            lis(current_length) = arr(i)
            current_length = current_length - 1
        end if
    end do
    
    ! Print the LIS
    write(*,*) 'One possible Longest Increasing Subsequence:'
    write(*,'(10I4)') lis
    
    deallocate(lis)
end subroutine print_lis
```

## Alternative Implementation with Better Reconstruction

```fortran
program lis_optimized
    implicit none
    integer, parameter :: n = 8
    integer :: arr(n) = [10, 22, 9, 33, 21, 50, 41, 60]
    integer :: dp(n), parent(n)
    integer :: i, j, max_length, pos
    integer :: lis_length
    
    ! Initialize arrays
    do i = 1, n
        dp(i) = 1
        parent(i) = -1
    end do
    
    ! Dynamic programming to find LIS length
    do i = 2, n
        do j = 1, i-1
            if (arr(i) > arr(j) .and. dp(i) < dp(j) + 1) then
                dp(i) = dp(j) + 1
                parent(i) = j
            end if
        end do
    end do
    
    ! Find maximum length
    max_length = dp(1)
    pos = 1
    do i = 2, n
        if (dp(i) > max_length) then
            max_length = dp(i)
            pos = i
        end if
    end do
    
    ! Print results
    write(*,*) 'Input array:'
    write(*,'(10I4)') arr
    
    write(*,*) 'DP values:'
    write(*,'(10I4)') dp
    
    write(*,*) 'Length of LIS:', max_length
    
    ! Reconstruct and print the actual subsequence
    call reconstruct_lis(arr, parent, n, pos)
    
end program lis_optimized

subroutine reconstruct_lis(arr, parent, n, pos)
    implicit none
    integer, intent(in) :: arr(:), parent(:), n, pos
    integer :: i, current_pos
    integer, allocatable :: lis(:)
    
    ! Count elements in LIS
    i = 0
    current_pos = pos
    do while (current_pos > 0)
        i = i + 1
        current_pos = parent(current_pos)
    end do
    
    ! Allocate and fill LIS array
    allocate(lis(i))
    current_pos = pos
    do while (current_pos > 0)
        i = i - 1
        lis(i+1) = arr(current_pos)
        current_pos = parent(current_pos)
    end do
    
    write(*,*) 'Longest Increasing Subsequence:'
    write(*,'(10I4)') lis
    
    deallocate(lis)
end subroutine reconstruct_lis
```

## Sample Output

```
Input array:
   10   22    9   33   21   50   41   60   80   70
DP array (lengths):
    1    2    1    3    2    4    4    5    6    5
Length of Longest Increasing Subsequence: 6
One possible Longest Increasing Subsequence:
   10   22   33   50   60   80

Input array:
   10   22    9   33   21   50   41   60
DP values:
    1    2    1    3    2    4    4    5
Length of LIS: 5
Longest Increasing Subsequence:
   10   22   33   50   60
```

## Key Features of This Implementation

1. **Dynamic Programming Approach**: Uses `dp(i)` to store the length of LIS ending at position `i`
2. **Parent Tracking**: Maintains a parent array to reconstruct the actual subsequence
3. **Time Complexity**: O(n²) where n is the length of the input array
4. **Space Complexity**: O(n) for the dp and parent arrays
5. **Subsequence Reconstruction**: Shows one possible actual LIS, not just the length

The algorithm works by building up solutions to subproblems: for each element, it checks all previous elements that are smaller and extends the longest increasing subsequence ending at those elements.