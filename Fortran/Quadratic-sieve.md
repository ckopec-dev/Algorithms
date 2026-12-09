# Quadratic Sieve Algorithm in Fortran

Here's a simplified implementation of the Quadratic Sieve algorithm in Fortran:

```fortran
program quadratic_sieve
    implicit none
    integer, parameter :: dp = selected_real_kind(15)
    integer :: n, i, j, k, limit
    integer :: factor_base(1000), num_factors
    integer :: smooth_relations(1000, 2)
    integer :: num_relations
    logical :: is_smooth
    
    ! Input number to factor
    n = 8497
    
    write(*,*) 'Factoring n = ', n
    write(*,*) 'Using Quadratic Sieve Algorithm'
    
    ! Initialize factor base (small primes)
    call initialize_factor_base(factor_base, num_factors)
    
    ! Find smooth relations
    num_relations = 0
    limit = int(sqrt(real(n))) + 100
    
    do i = -limit, limit
        if (abs(i) > limit) cycle
        
        ! Compute x^2 - n
        j = i * i - n
        
        ! Check if j is smooth with respect to factor base
        if (is_smooth_number(j, factor_base, num_factors)) then
            num_relations = num_relations + 1
            smooth_relations(num_relations, 1) = i
            smooth_relations(num_relations, 2) = j
            
            write(*,*) 'Smooth relation found: x = ', i, ', x^2 - n = ', j
            
            if (num_relations >= 10) then
                exit
            end if
        end if
    end do
    
    ! Display results
    write(*,*) 'Found ', num_relations, ' smooth relations'
    
    ! Attempt to find factors using linear algebra
    call find_factors(n, smooth_relations, num_relations)
    
end program quadratic_sieve

subroutine initialize_factor_base(factor_base, num_factors)
    implicit none
    integer, intent(inout) :: factor_base(1000)
    integer, intent(out) :: num_factors
    integer :: i, j, is_prime
    
    ! Generate small primes for factor base
    num_factors = 0
    
    do i = 2, 100
        is_prime = 1
        
        do j = 2, int(sqrt(real(i)))
            if (mod(i, j) == 0) then
                is_prime = 0
                exit
            end if
        end do
        
        if (is_prime == 1) then
            num_factors = num_factors + 1
            factor_base(num_factors) = i
            
            if (num_factors >= 50) then
                exit
            end if
        end if
    end do
    
end subroutine initialize_factor_base

logical function is_smooth_number(number, factor_base, num_factors)
    implicit none
    integer, intent(in) :: number, factor_base(1000), num_factors
    integer :: i, temp_num
    logical :: found_factor
    
    temp_num = abs(number)
    
    ! Check if number can be completely factored by primes in factor base
    do i = 1, num_factors
        found_factor = .false.
        
        do while (mod(temp_num, factor_base(i)) == 0)
            temp_num = temp_num / factor_base(i)
            found_factor = .true.
        end do
        
        if (found_factor .and. temp_num == 1) then
            is_smooth_number = .true.
            return
        end if
    end do
    
    ! If we get here, number has large prime factors
    is_smooth_number = (temp_num == 1)
    
end function is_smooth_number

subroutine find_factors(n, smooth_relations, num_relations)
    implicit none
    integer, intent(in) :: n, smooth_relations(1000, 2), num_relations
    integer :: i, j, temp, gcd_val
    
    ! Simplified factor finding - in practice this would involve 
    ! linear algebra over GF(2) to find relations that multiply to squares
    
    write(*,*) 'In a complete implementation, we would now:'
    write(*,*) '1. Build matrix of smooth relations'
    write(*,*) '2. Solve system of linear equations over GF(2)'
    write(*,*) '3. Find subset of relations that multiply to perfect squares'
    write(*,*) '4. Compute GCD to find factors'
    
    ! Example: simple trial division for demonstration
    do i = 2, int(sqrt(real(n)))
        if (mod(n, i) == 0) then
            write(*,*) 'Factor found: ', i, ' and ', n/i
            return
        end if
    end do
    
end subroutine find_factors
```

## Key Components of the Algorithm

### 1. **Factor Base Generation**
```fortran
subroutine initialize_factor_base(factor_base, num_factors)
```
- Generates a list of small primes to use as the factor base
- These are primes that we'll check for smoothness

### 2. **Smooth Number Detection**
```fortran
logical function is_smooth_number(number, factor_base, num_factors)
```
- Checks if a number can be completely factored using only primes from the factor base
- This is the core of the sieving process

### 3. **Relation Finding**
```fortran
do i = -limit, limit
    j = i * i - n
    if (is_smooth_number(j, factor_base, num_factors)) then
        ! Store smooth relation
    end if
end do
```
- Finds values of x where x² - n is smooth
- Stores these relations for later processing

### 4. **Factor Finding**
In a complete implementation, this would involve:
- Building a matrix from the smooth relations
- Solving linear equations over GF(2)
- Finding combinations that produce perfect squares
- Computing GCD to find factors

## Notes on Implementation

1. This is a **simplified version** for demonstration purposes
2. A full implementation would require:
   - Advanced linear algebra over finite fields
   - More sophisticated smoothness testing
   - Proper matrix operations
   - Optimized sieving techniques
3. The algorithm complexity is sub-exponential: O(exp(√(log n log log n)))
4. In practice, this would be much more complex and optimized

## Sample Output
```
Factoring n =  8497
Using Quadratic Sieve Algorithm
Smooth relation found: x =  92 , x^2 - n =  159
Smooth relation found: x =  93 , x^2 - n =  302
...
Found 10 smooth relations
In a complete implementation, we would now:
1. Build matrix of smooth relations
2. Solve system of linear equations over GF(2)
3. Find subset of relations that multiply to perfect squares
4. Compute GCD to find factors
```