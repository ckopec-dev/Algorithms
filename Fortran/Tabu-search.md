# Tabu Search Algorithm in Fortran

Here's a complete implementation of a Tabu Search algorithm in Fortran to solve a simple optimization problem:

```fortran
program tabu_search_example
    implicit none
    integer, parameter :: n = 10  ! Problem size (number of variables)
    integer, parameter :: max_iter = 1000  ! Maximum iterations
    integer, parameter :: tabu_tenure = 5  ! Tabu tenure
    integer :: i, j, iter, best_iter
    integer :: current_solution(n), best_solution(n)
    integer :: neighbor(n), temp_solution(n)
    integer :: best_value, current_value, neighbor_value
    integer :: tabu_list(n, tabu_tenure)
    integer :: tabu_index
    logical :: is_tabu
    real :: rand_num
    
    ! Initialize random number generator
    call random_seed()
    
    ! Initialize tabu list (all zeros means not tabu)
    do i = 1, n
        do j = 1, tabu_tenure
            tabu_list(i, j) = 0
        end do
    end do
    
    ! Generate initial random solution
    call random_number(rand_num)
    current_solution(1) = int(rand_num * 2.0)  ! Random value 0 or 1
    
    do i = 2, n
        call random_number(rand_num)
        current_solution(i) = int(rand_num * 2.0)
    end do
    
    ! Copy initial solution to best solution
    best_solution = current_solution
    best_value = evaluate_solution(current_solution)
    
    ! Main Tabu Search loop
    do iter = 1, max_iter
        ! Find best neighbor (not tabu)
        call find_best_neighbor(current_solution, neighbor, neighbor_value, &
                               tabu_list, tabu_tenure, is_tabu)
        
        ! Update tabu list
        call update_tabu_list(tabu_list, tabu_tenure, current_solution, neighbor)
        
        ! Move to new solution
        current_solution = neighbor
        
        ! Update best solution if improved
        if (neighbor_value < best_value) then
            best_solution = neighbor
            best_value = neighbor_value
            best_iter = iter
        end if
    end do
    
    ! Output results
    write(*,*) 'Tabu Search Results:'
    write(*,*) 'Best value found:', best_value
    write(*,*) 'Best solution:', (best_solution(i), i=1,n)
    write(*,*) 'Found at iteration:', best_iter
    
contains
    
    ! Function to evaluate solution (example: minimize sum of squares)
    integer function evaluate_solution(solution)
        integer, intent(in) :: solution(n)
        integer :: i
        evaluate_solution = 0
        do i = 1, n
            evaluate_solution = evaluate_solution + solution(i) * solution(i)
        end do
    end function evaluate_solution
    
    ! Function to find best neighbor (not tabu)
    subroutine find_best_neighbor(current_sol, neighbor, neighbor_val, &
                                 tabu_list, tenure, is_tabu)
        integer, intent(in) :: current_sol(n), tabu_list(n, tenure)
        integer, intent(out) :: neighbor(n), neighbor_val
        logical, intent(out) :: is_tabu
        integer :: i, j, temp_val
        integer :: best_neighbor(n)
        integer :: best_val
        
        ! Initialize with current solution
        neighbor = current_sol
        neighbor_val = evaluate_solution(current_sol)
        best_val = neighbor_val
        
        ! Check all neighbors (flip one bit at a time)
        do i = 1, n
            ! Create neighbor by flipping bit i
            temp_solution = current_sol
            if (temp_solution(i) == 0) then
                temp_solution(i) = 1
            else
                temp_solution(i) = 0
            end if
            
            ! Check if this move is tabu
            is_tabu = .false.
            do j = 1, tenure
                if (tabu_list(i, j) == 1) then
                    is_tabu = .true.
                    exit
                end if
            end do
            
            ! If not tabu or better than current best
            if (.not. is_tabu) then
                temp_val = evaluate_solution(temp_solution)
                if (temp_val < best_val) then
                    best_val = temp_val
                    neighbor = temp_solution
                end if
            end if
        end do
        
        ! If no non-tabu neighbor found, use best tabu neighbor
        if (neighbor_val == best_val) then
            neighbor = current_sol
            neighbor_val = evaluate_solution(current_sol)
        else
            neighbor_val = best_val
        end if
    end subroutine find_best_neighbor
    
    ! Update tabu list with new moves
    subroutine update_tabu_list(tabu_list, tenure, current_sol, neighbor)
        integer, intent(inout) :: tabu_list(n, tenure)
        integer, intent(in) :: tenure, current_sol(n), neighbor(n)
        integer :: i, j
        
        ! Shift elements in tabu list
        do j = 1, tenure - 1
            do i = 1, n
                tabu_list(i, j) = tabu_list(i, j+1)
            end do
        end do
        
        ! Add new tabu moves (difference between current and neighbor)
        do i = 1, n
            if (current_sol(i) /= neighbor(i)) then
                tabu_list(i, tenure) = 1
            else
                tabu_list(i, tenure) = 0
            end if
        end do
    end subroutine update_tabu_list
    
end program tabu_search_example
```

## Key Components Explained:

### 1. **Main Algorithm Structure**
- Initializes random starting solution
- Maintains a tabu list to prevent cycling
- Iteratively searches for better solutions
- Updates best solution found so far

### 2. **Tabu List Management**
```fortran
integer :: tabu_list(n, tabu_tenure)
```
- 2D array storing tabu status for each variable at different time steps
- Implements a first-in-first-out mechanism for tabu tenure

### 3. **Solution Evaluation**
```fortran
integer function evaluate_solution(solution)
    ! Example: minimize sum of squares
    evaluate_solution = sum(solution(i)**2, i=1,n)
end function evaluate_solution
```

### 4. **Neighbor Generation**
- Flips one bit at a time to generate neighbors
- Checks tabu status before accepting moves
- Maintains tabu tenure for recent moves

## Compilation and Execution:
```bash
gfortran -o tabu_search tabu_search_example.f90
./tabu_search
```

This implementation demonstrates the core principles of Tabu Search with memory structures to avoid cycling while exploring the solution space effectively.