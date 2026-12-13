# Trie Algorithm Implementation in Fortran

Here's a complete implementation of a Trie (Prefix Tree) data structure in Fortran:

```fortran
program trie_example
    implicit none
    
    ! Define the maximum number of children for each node
    integer, parameter :: ALPHABET_SIZE = 26
    integer, parameter :: MAX_WORD_LENGTH = 100
    
    ! Trie node structure
    type :: trie_node
        logical :: is_end_of_word
        type(trie_node), pointer :: children(ALPHABET_SIZE)
    end type trie_node
    
    ! Trie structure
    type :: trie
        type(trie_node), pointer :: root
    end type trie
    
    ! Function prototypes
    type(trie) function create_trie()
        implicit none
    end function create_trie
    
    subroutine insert_word(trie_obj, word)
        implicit none
        type(trie), intent(inout) :: trie_obj
        character(len=*), intent(in) :: word
    end subroutine insert_word
    
    logical function search_word(trie_obj, word)
        implicit none
        type(trie), intent(in) :: trie_obj
        character(len=*), intent(in) :: word
    end function search_word
    
    logical function starts_with(trie_obj, prefix)
        implicit none
        type(trie), intent(in) :: trie_obj
        character(len=*), intent(in) :: prefix
    end function starts_with
    
    subroutine free_trie(trie_obj)
        implicit none
        type(trie), intent(inout) :: trie_obj
    end subroutine free_trie
    
    ! Main program
    type(trie) :: my_trie
    character(len=MAX_WORD_LENGTH) :: word
    
    ! Initialize the trie
    my_trie = create_trie()
    
    ! Insert some words
    call insert_word(my_trie, "apple")
    call insert_word(my_trie, "app")
    call insert_word(my_trie, "application")
    call insert_word(my_trie, "apply")
    
    ! Test searches
    print *, 'Searching for "app":', search_word(my_trie, "app")
    print *, 'Searching for "apple":', search_word(my_trie, "apple")
    print *, 'Searching for "appl":', search_word(my_trie, "appl")
    print *, 'Searching for "application":', search_word(my_trie, "application")
    
    ! Test prefix searches
    print *, 'Prefix "app" exists:', starts_with(my_trie, "app")
    print *, 'Prefix "appl" exists:', starts_with(my_trie, "appl")
    print *, 'Prefix "xyz" exists:', starts_with(my_trie, "xyz")
    
    ! Clean up
    call free_trie(my_trie)
    
end program trie_example

! Create a new empty trie
type(trie) function create_trie()
    implicit none
    allocate(create_trie%root)
    create_trie%root%is_end_of_word = .false.
    create_trie%root%children = null()
end function create_trie

! Insert a word into the trie
subroutine insert_word(trie_obj, word)
    implicit none
    type(trie), intent(inout) :: trie_obj
    character(len=*), intent(in) :: word
    integer :: i, char_index
    type(trie_node), pointer :: current
    
    current => trie_obj%root
    
    do i = 1, len_trim(word)
        char_index = ichar(word(i:i)) - ichar('a') + 1
        
        ! Check if character is valid (lowercase a-z)
        if (char_index < 1 .or. char_index > ALPHABET_SIZE) then
            print *, 'Invalid character in word:', word(i:i)
            return
        end if
        
        ! Create new node if needed
        if (.not. associated(current%children(char_index))) then
            allocate(current%children(char_index))
            current%children(char_index)%is_end_of_word = .false.
            current%children(char_index)%children = null()
        end if
        
        current => current%children(char_index)
    end do
    
    ! Mark the end of word
    current%is_end_of_word = .true.
end subroutine insert_word

! Search for a complete word in the trie
logical function search_word(trie_obj, word)
    implicit none
    type(trie), intent(in) :: trie_obj
    character(len=*), intent(in) :: word
    integer :: i, char_index
    type(trie_node), pointer :: current
    
    current => trie_obj%root
    
    do i = 1, len_trim(word)
        char_index = ichar(word(i:i)) - ichar('a') + 1
        
        ! Check if character is valid (lowercase a-z)
        if (char_index < 1 .or. char_index > ALPHABET_SIZE) then
            search_word = .false.
            return
        end if
        
        ! If the path doesn't exist, word doesn't exist
        if (.not. associated(current%children(char_index))) then
            search_word = .false.
            return
        end if
        
        current => current%children(char_index)
    end do
    
    ! Return true only if we reached the end and it's marked as end of word
    search_word = current%is_end_of_word
end function search_word

! Check if any word starts with the given prefix
logical function starts_with(trie_obj, prefix)
    implicit none
    type(trie), intent(in) :: trie_obj
    character(len=*), intent(in) :: prefix
    integer :: i, char_index
    type(trie_node), pointer :: current
    
    current => trie_obj%root
    
    do i = 1, len_trim(prefix)
        char_index = ichar(prefix(i:i)) - ichar('a') + 1
        
        ! Check if character is valid (lowercase a-z)
        if (char_index < 1 .or. char_index > ALPHABET_SIZE) then
            starts_with = .false.
            return
        end if
        
        ! If the path doesn't exist, prefix doesn't exist
        if (.not. associated(current%children(char_index))) then
            starts_with = .false.
            return
        end if
        
        current => current%children(char_index)
    end do
    
    ! Prefix exists if we can traverse to the end of it
    starts_with = .true.
end function starts_with

! Free all memory used by the trie
subroutine free_trie(trie_obj)
    implicit none
    type(trie), intent(inout) :: trie_obj
    call free_node(trie_obj%root)
    nullify(trie_obj%root)
end subroutine free_trie

! Recursive helper function to free nodes
recursive subroutine free_node(node)
    implicit none
    type(trie_node), pointer, intent(inout) :: node
    integer :: i
    
    if (.not. associated(node)) return
    
    do i = 1, ALPHABET_SIZE
        call free_node(node%children(i))
    end do
    
    deallocate(node)
end subroutine free_node
```

## Key Features of this Implementation:

### 1. **Data Structures**
- `trie_node` type with:
  - `is_end_of_word`: Boolean flag to mark word endings
  - `children`: Array of pointers to child nodes (26 for each letter a-z)
- `trie` type containing the root node

### 2. **Core Functions**
- **create_trie()**: Initializes an empty trie
- **insert_word()**: Adds a word to the trie structure
- **search_word()**: Checks if a complete word exists in the trie
- **starts_with()**: Checks if any word starts with a given prefix
- **free_trie()**: Cleans up memory allocated for the trie

### 3. **Algorithm Complexity**
- **Insertion**: O(m) where m is the length of the word
- **Search**: O(m) where m is the length of the word
- **Space**: O(ALPHABET_SIZE × N × M) where N is number of words and M is average word length

### 4. **Usage Example**
The program demonstrates inserting words like "apple", "app", "application", and "apply", then testing various search operations to show the trie's functionality.

This implementation provides a solid foundation for trie-based applications such as autocomplete systems, spell checkers, and prefix matching algorithms.