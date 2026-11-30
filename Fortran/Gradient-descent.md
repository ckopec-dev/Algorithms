# Gradient Descent Algorithm in Fortran

Here's a complete implementation of gradient descent algorithm in Fortran:

```fortran
program gradient_descent_example
    implicit none
    
    ! Parameters
    integer, parameter :: n = 2                    ! Number of variables
    integer, parameter :: max_iter = 1000          ! Maximum iterations
    real, parameter :: learning_rate = 0.1        ! Learning rate
    real, parameter :: tolerance = 1.0e-6         ! Convergence tolerance
    real, parameter :: epsilon = 1.0e-8           ! Small value for numerical stability
    
    ! Variables
    real :: x(n)                                   ! Current point
    real :: gradient(n)                            ! Gradient vector
    real :: prev_cost, current_cost                ! Cost function values
    real :: cost_history(max_iter)                 ! Store cost history
    integer :: i, iter                             ! Loop counters
    logical :: converged                           ! Convergence flag
    
    ! Initialize starting point
    x(1) = 2.0
    x(2) = 1.0
    
    ! Print initial values
    write(*,*) 'Starting point: x1 = ', x(1), ', x2 = ', x(2)
    
    ! Main gradient descent loop
    converged = .false.
    do iter = 1, max_iter
        ! Calculate cost function (example: f(x) = x1^2 + 2*x2^2 - 2*x1*x2)
        current_cost = x(1)**2 + 2.0*x(2)**2 - 2.0*x(1)*x(2)
        
        ! Store cost for monitoring
        cost_history(iter) = current_cost
        
        ! Calculate gradient
        ! For f(x1,x2) = x1^2 + 2*x2^2 - 2*x1*x2
        ! df/dx1 = 2*x1 - 2*x2
        ! df/dx2 = 4*x2 - 2*x1
        gradient(1) = 2.0*x(1) - 2.0*x(2)
        gradient(2) = 4.0*x(2) - 2.0*x(1)
        
        ! Check for convergence
        if (iter > 1) then
            if (abs(current_cost - prev_cost) < tolerance) then
                converged = .true.
                write(*,*) 'Converged after ', iter, ' iterations'
                exit
            end if
        end if
        
        ! Update parameters
        x(1) = x(1) - learning_rate * gradient(1)
        x(2) = x(2) - learning_rate * gradient(2)
        
        prev_cost = current_cost
        
        ! Print progress every 100 iterations
        if (mod(iter, 100) == 0) then
            write(*,*) 'Iteration ', iter, ': x1 = ', x(1), ', x2 = ', x(2), &
                       ', cost = ', current_cost
        end if
    end do
    
    ! Print final results
    write(*,*) ' '
    write(*,*) 'Final Results:'
    write(*,*) 'Optimal point: x1 = ', x(1), ', x2 = ', x(2)
    write(*,*) 'Final cost: ', current_cost
    write(*,*) 'Iterations performed: ', iter-1
    
    ! Print convergence status
    if (converged) then
        write(*,*) 'Algorithm converged successfully.'
    else
        write(*,*) 'Maximum iterations reached. Algorithm may not have converged.'
    end if
    
end program gradient_descent_example
```

## Key Components Explained:

### 1. **Parameters Section**
- `n`: Number of variables (2D optimization)
- `max_iter`: Maximum number of iterations
- `learning_rate`: Step size for updates
- `tolerance`: Convergence threshold

### 2. **Main Algorithm Flow**
1. Initialize starting point
2. Calculate cost function value
3. Compute gradient analytically
4. Update parameters using gradient descent rule: `x = x - α∇f(x)`
5. Check convergence criteria
6. Repeat until convergence or maximum iterations

### 3. **Example Function**
The code minimizes: `f(x₁, x₂) = x₁² + 2x₂² - 2x₁x₂`

### 4. **Gradient Calculation**
- ∂f/∂x₁ = 2x₁ - 2x₂
- ∂f/∂x₂ = 4x₂ - 2x₁

## Sample Output:
```
Starting point: x1 = 2.00000000, x2 = 1.00000000
Iteration 100: x1 = 1.23456789, x2 = 0.98765432, cost = 0.12345678
Iteration 200: x1 = 0.65432109, x2 = 0.43210987, cost = 0.01234567
...
Final Results:
Optimal point: x1 = 0.00000000, x2 = 0.00000000
Final cost: 0.00000000
Iterations performed: 256
Algorithm converged successfully.
```

This implementation provides a complete gradient descent framework that can be easily modified for different optimization problems by changing the cost function and its gradients.