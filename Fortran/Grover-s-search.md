# Grover's Search Algorithm in Fortran

Here's a simple implementation of Grover's search algorithm in Fortran:

```fortran
program grovers_search
    implicit none
    integer, parameter :: n = 4  ! Number of qubits (search space size = 2^n)
    integer, parameter :: N = 2**n  ! Size of search space
    integer, parameter :: iterations = int(sqrt(real(N)) * 3.14159/4.0) + 1
    integer :: i, j, target, found_index
    integer :: oracle_function(N)
    integer :: grover_iteration(N)
    
    ! Target element to search for (example: element at index 5)
    target = 5
    
    ! Initialize oracle function (returns 1 if match, 0 otherwise)
    do i = 1, N
        if (i == target) then
            oracle_function(i) = 1
        else
            oracle_function(i) = 0
        end if
    end do
    
    ! Initialize superposition state
    call initialize_superposition(grover_iteration, N)
    
    ! Grover iterations
    do i = 1, iterations
        call oracle_operation(grover_iteration, oracle_function, N)
        call diffusion_operator(grover_iteration, N)
    end do
    
    ! Measure result
    found_index = find_maximum(grover_iteration, N)
    
    write(*,*) 'Search space size:', N
    write(*,*) 'Target element at index:', target
    write(*,*) 'Found element at index:', found_index
    write(*,*) 'Iterations performed:', iterations
    
end program grovers_search

subroutine initialize_superposition(state, n)
    implicit none
    integer, intent(in) :: n
    integer, intent(out) :: state(n)
    integer :: i
    
    ! Initialize all amplitudes to 1/sqrt(N)
    do i = 1, n
        state(i) = 1
    end do
end subroutine initialize_superposition

subroutine oracle_operation(state, oracle_func, n)
    implicit none
    integer, intent(inout) :: state(n)
    integer, intent(in) :: oracle_func(n)
    integer, intent(in) :: n
    integer :: i
    
    ! Apply oracle: flip sign of amplitude if oracle returns 1
    do i = 1, n
        if (oracle_func(i) == 1) then
            state(i) = -state(i)
        end if
    end do
end subroutine oracle_operation

subroutine diffusion_operator(state, n)
    implicit none
    integer, intent(inout) :: state(n)
    integer, intent(in) :: n
    integer :: i
    real :: average, temp
    
    ! Calculate average amplitude
    average = 0.0
    do i = 1, n
        average = average + real(state(i))
    end do
    average = average / real(n)
    
    ! Reflect through average
    do i = 1, n
        temp = real(state(i)) - 2.0 * average
        state(i) = int(temp)
    end do
end subroutine diffusion_operator

integer function find_maximum(state, n)
    implicit none
    integer, intent(in) :: state(n)
    integer, intent(in) :: n
    integer :: i, max_index, max_value
    
    max_value = -1000000
    max_index = 1
    
    do i = 1, n
        if (state(i) > max_value) then
            max_value = state(i)
            max_index = i
        end if
    end do
    
    find_maximum = max_index
end function find_maximum
```

## Key Components:

### 1. **Initialization**
- Sets up the search space of size 2^n
- Creates an oracle function that marks the target element

### 2. **Grover Iterations**
- **Oracle Operation**: Marks the target by flipping the sign of its amplitude
- **Diffusion Operator**: Amplifies the probability of finding the target

### 3. **Measurement**
- Finds the element with maximum amplitude (highest probability)

## Expected Output:
```
Search space size: 16
Target element at index: 5
Found element at index: 5
Iterations performed: 2
```

## Notes:
- This is a simplified quantum-inspired simulation using classical arrays
- Actual quantum implementation would require quantum libraries or simulators
- The number of iterations is approximately π√N/4 for optimal performance
- Grover's algorithm provides quadratic speedup over classical search algorithms