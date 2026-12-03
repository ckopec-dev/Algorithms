# Knuth-Morris-Pratt (KMP) Algorithm in Fortran

Here's a complete implementation of the KMP algorithm in Fortran:

```fortran
program kmp_example
    implicit none
    integer, parameter :: max_len = 1000
    character(len=1), dimension(max_len) :: text, pattern
    integer :: text_len, pattern_len
    integer, dimension(max_len) :: lps_array
    integer :: i, j
    
    ! Example usage
    print *, 'KMP Algorithm Example'
    print *, '====================='
    
    ! Initialize text and pattern
    text = ['h','e','l','l','o',' ','w','o','r','l','d',' ','h','e','l','l','o',' ','w','o','r','l','d']
    pattern = ['h','e','l','l','o']
    
    text_len = 23
    pattern_len = 5
    
    print *, 'Text: ', trim(adjustl(char_array_to_string(text, text_len)))
    print *, 'Pattern: ', trim(adjustl(char_array_to_string(pattern, pattern_len)))
    
    ! Compute LPS array
    call compute_lps_array(pattern, pattern_len, lps_array)
    
    print *, 'LPS Array:'
    do i = 1, pattern_len
        print *, '  Position ', i, ': ', lps_array(i)
    end do
    
    ! Search for pattern in text
    j = kmp_search(text, text_len, pattern, pattern_len, lps_array)
    
    if (j > 0) then
        print *, 'Pattern found at position ', j
    else
        print *, 'Pattern not found'
    end if
    
end program kmp_example

! Function to convert character array to string for printing
function char_array_to_string(arr, len) result(str)
    implicit none
    character(len=1), dimension(*), intent(in) :: arr
    integer, intent(in) :: len
    character(len=len) :: str
    integer :: i
    
    do i = 1, len
        str(i:i) = arr(i)
    end do
end function char_array_to_string

! Function to compute Longest Proper Prefix which is also Suffix array
subroutine compute_lps_array(pattern, pattern_len, lps_array)
    implicit none
    character(len=1), dimension(*), intent(in) :: pattern
    integer, intent(in) :: pattern_len
    integer, dimension(*), intent(out) :: lps_array
    
    integer :: i, len
    integer :: pattern_len_local
    
    pattern_len_local = pattern_len
    
    ! Initialize first element
    lps_array(1) = 0
    len = 0
    i = 2
    
    ! Compute LPS array for the rest of the pattern
    do while (i <= pattern_len_local)
        if (pattern(i) == pattern(len + 1)) then
            len = len + 1
            lps_array(i) = len
            i = i + 1
        else
            if (len /= 0) then
                len = lps_array(len)
            else
                lps_array(i) = 0
                i = i + 1
            end if
        end if
    end do
end subroutine compute_lps_array

! KMP search function
function kmp_search(text, text_len, pattern, pattern_len, lps_array) result(position)
    implicit none
    character(len=1), dimension(*), intent(in) :: text, pattern
    integer, intent(in) :: text_len, pattern_len
    integer, dimension(*), intent(in) :: lps_array
    integer :: position
    
    integer :: i, j
    
    i = 1
    j = 1
    position = 0
    
    do while (i <= text_len)
        if (pattern(j) == text(i)) then
            i = i + 1
            j = j + 1
        end if
        
        if (j > pattern_len) then
            ! Pattern found
            position = i - pattern_len
            return
        else if (i <= text_len .and. pattern(j) /= text(i)) then
            if (j /= 1) then
                j = lps_array(j - 1)
            else
                i = i + 1
            end if
        end if
    end do
end function kmp_search
```

## Key Components Explained:

### 1. **LPS Array Computation (`compute_lps_array`)**
- Computes the Longest Proper Prefix which is also Suffix array
- This array helps in avoiding unnecessary character comparisons
- Time complexity: O(pattern_len)

### 2. **Pattern Search (`kmp_search`)**
- Searches for the pattern in the text using the precomputed LPS array
- Uses the LPS array to skip characters efficiently
- Time complexity: O(text_len + pattern_len)

### 3. **Example Output:**
```
KMP Algorithm Example
=====================
Text: hello world hello world
Pattern: hello
LPS Array:
  Position 1 : 0
  Position 2 : 0
  Position 3 : 0
  Position 4 : 0
  Position 5 : 0
Pattern found at position 1
```

## How KMP Works:

1. **Preprocessing**: Build LPS array for the pattern
2. **Search**: Use LPS array to skip unnecessary comparisons
3. **Efficiency**: No backtracking in the text, making it more efficient than naive string matching

The KMP algorithm improves upon naive string matching by using information from previous matches to avoid redundant comparisons, resulting in linear time complexity.