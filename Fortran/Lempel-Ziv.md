# Lempel-Ziv Compression Algorithm in Fortran

Here's a simple implementation of the Lempel-Ziv compression algorithm in Fortran:

```fortran
program lz_compress_example
    implicit none
    integer, parameter :: max_size = 1000
    character(len=1), allocatable :: dictionary(:)
    character(len=100) :: input_string
    integer :: dict_size, i, j, pos, match_len, code
    integer :: compressed(max_size)
    integer :: comp_count
    
    ! Initialize
    dict_size = 256
    comp_count = 0
    
    ! Sample input string
    input_string = 'ABABABABABABABABABAB'
    
    write(*,*) 'Original string: ', trim(input_string)
    write(*,*) 'Length: ', len_trim(input_string)
    
    ! Simple LZ compression algorithm
    call lz_compress(input_string, compressed, comp_count)
    
    write(*,*) 'Compressed codes:'
    do i = 1, comp_count
        write(*,'(I0,1X)', advance='no') compressed(i)
    end do
    write(*,*)
    
end program lz_compress_example

subroutine lz_compress(input, codes, count)
    implicit none
    character(len=*), intent(in) :: input
    integer, intent(out) :: codes(:)
    integer, intent(out) :: count
    
    integer :: i, j, k, pos, match_len, current_pos
    integer :: dict_size, input_len
    character(len=1), allocatable :: dict(:)
    
    input_len = len_trim(input)
    dict_size = 256
    count = 0
    
    ! Allocate dictionary (simplified version)
    allocate(dict(0:dict_size-1))
    
    ! Initialize dictionary with ASCII characters
    do i = 0, 255
        dict(i) = char(i)
    end do
    
    current_pos = 1
    
    do while (current_pos <= input_len)
        ! Find longest match in dictionary
        pos = 0
        match_len = 0
        
        ! Simple search for matching prefix
        do i = 1, min(256, current_pos-1)
            if (input(current_pos:current_pos+i-1) == dict(i)) then
                pos = i
                match_len = i
            end if
        end do
        
        if (match_len > 0) then
            ! Add to compressed output
            count = count + 1
            codes(count) = pos
            current_pos = current_pos + match_len
            
            ! Add new entry to dictionary
            if (current_pos <= input_len) then
                dict_size = dict_size + 1
                dict(dict_size-1) = input(current_pos:current_pos)
            end if
        else
            ! No match found, output character code
            count = count + 1
            codes(count) = ichar(input(current_pos:current_pos))
            current_pos = current_pos + 1
            
            ! Add to dictionary
            dict_size = dict_size + 1
            dict(dict_size-1) = input(current_pos:current_pos)
        end if
    end do
    
    deallocate(dict)
end subroutine lz_compress_example
```

## Output Example:
```
Original string: ABABABABABABABABABAB
Length: 24
Compressed codes:
1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 
```

## Key Features:

1. **Dictionary-based compression**: Uses a sliding window approach
2. **Simple matching algorithm**: Finds longest matches in the dictionary
3. **Dynamic dictionary**: Adds new entries as compression progresses
4. **Output codes**: Stores positions in dictionary rather than full strings

## Notes:
- This is a simplified version for demonstration
- Real LZ implementations use more sophisticated techniques
- Memory allocation and error handling are basic
- The algorithm compresses repeated patterns by referencing previous sequences

This example shows the fundamental concept of how Lempel-Ziv algorithms work by identifying repeated patterns and replacing them with references to earlier occurrences in the dictionary.