# Support Vector Machine (SVM) Implementation in Fortran

Here's a simple implementation of a binary SVM classifier using Fortran:

```fortran
program svm_example
    implicit none
    integer, parameter :: n = 100, m = 2, max_iter = 1000
    real, dimension(n,m) :: X
    integer, dimension(n) :: y
    real, dimension(n) :: alphas
    real :: b, tol = 1.0e-3
    integer :: i, j, iter
    
    ! Initialize sample data (2D points)
    call initialize_data(X, y)
    
    ! Initialize alphas and bias
    do i = 1, n
        alphas(i) = 0.0
    end do
    b = 0.0
    
    ! Simple SVM training loop (simplified version)
    iter = 0
    do while (iter < max_iter)
        iter = iter + 1
        if (.not. optimize_alphas(X, y, alphas, b, n, m)) then
            exit
        end if
    end do
    
    ! Print results
    write(*,*) 'SVM Training Complete'
    write(*,*) 'Number of support vectors:', count(alphas > 1.0e-6)
    write(*,*) 'Final bias b:', b
    
    ! Test prediction on a sample point
    call predict_sample(X, y, alphas, b, n, m)
    
contains

    subroutine initialize_data(X, y)
        implicit none
        real, dimension(n,m) :: X
        integer, dimension(n) :: y
        integer :: i
        
        ! Generate sample data points
        do i = 1, n/2
            X(i,1) = 1.0 + 0.5 * rand()
            X(i,2) = 1.0 + 0.5 * rand()
            y(i) = 1
        end do
        
        do i = n/2+1, n
            X(i,1) = -1.0 + 0.5 * rand()
            X(i,2) = -1.0 + 0.5 * rand()
            y(i) = -1
        end do
    end subroutine initialize_data
    
    logical function optimize_alphas(X, y, alphas, b, n, m)
        implicit none
        real, dimension(n,m) :: X
        integer, dimension(n) :: y
        real, dimension(n) :: alphas
        real :: b
        integer :: n, m
        integer :: i, j
        real :: Ei, Ej, L, H, eta, new_alpha_j, old_alpha_j
        
        optimize_alphas = .true.
        
        ! Simplified SMO algorithm (only one iteration)
        do i = 1, n
            ! Calculate error for sample i
            Ei = calculate_error(X, y, alphas, b, i, n)
            
            ! Check KKT condition
            if ((y(i) * Ei < -tol .and. alphas(i) < 1.0) .or. &
                (y(i) * Ei > tol .and. alphas(i) > 0.0)) then
                
                ! Select j randomly (simplified)
                j = mod(i + 1, n) + 1
                if (j == 0) j = 1
                
                ! Calculate error for sample j
                Ej = calculate_error(X, y, alphas, b, j, n)
                
                ! Calculate bounds
                old_alpha_j = alphas(j)
                if (y(i) == y(j)) then
                    L = max(0.0, alphas(i) + alphas(j) - 1.0)
                    H = min(1.0, alphas(i) + alphas(j))
                else
                    L = max(0.0, alphas(j) - alphas(i))
                    H = min(1.0, 1.0 + alphas(j) - alphas(i))
                end if
                
                ! Calculate eta
                eta = 2.0 * dot_product(X(i,:), X(j,:)) - &
                      dot_product(X(i,:), X(i,:)) - &
                      dot_product(X(j,:), X(j,:))
                
                if (eta >= 0.0) cycle
                
                ! Update alpha_j
                new_alpha_j = old_alpha_j - y(j) * (Ei - Ej) / eta
                
                ! Clip alpha_j
                alphas(j) = min(H, max(L, new_alpha_j))
                
                ! Update alpha_i
                alphas(i) = alphas(i) + y(i) * y(j) * (old_alpha_j - alphas(j))
                
                ! Update bias b
                b = b - Ei - y(i) * (alphas(i) - old_alpha_j) * &
                    dot_product(X(i,:), X(i,:)) - &
                    y(j) * (alphas(j) - old_alpha_j) * &
                    dot_product(X(i,:), X(j,:))
            end if
        end do
        
    end function optimize_alphas
    
    real function calculate_error(X, y, alphas, b, i, n)
        implicit none
        real, dimension(n,m) :: X
        integer, dimension(n) :: y
        real, dimension(n) :: alphas
        real :: b
        integer :: i, n
        integer :: j
        real :: sum_val
        
        sum_val = 0.0
        do j = 1, n
            if (alphas(j) > 1.0e-6) then
                sum_val = sum_val + alphas(j) * y(j) * dot_product(X(i,:), X(j,:))
            end if
        end do
        
        calculate_error = sum_val + b - real(y(i))
    end function calculate_error
    
    subroutine predict_sample(X, y, alphas, b, n, m)
        implicit none
        real, dimension(n,m) :: X
        integer, dimension(n) :: y
        real, dimension(n) :: alphas
        real :: b
        integer :: n, m
        real, dimension(2) :: test_point
        real :: prediction
        integer :: i
        
        ! Test with a point in the middle
        test_point(1) = 0.0
        test_point(2) = 0.0
        
        prediction = b
        do i = 1, n
            if (alphas(i) > 1.0e-6) then
                prediction = prediction + alphas(i) * y(i) * &
                    dot_product(test_point, X(i,:))
            end if
        end do
        
        write(*,*) 'Prediction for test point (0,0): ', sign(1.0, prediction)
    end subroutine predict_sample
    
end program svm_example
```

## Key Features of This SVM Implementation:

1. **Data Structure**: Uses arrays to store feature vectors (`X`) and labels (`y`)
2. **Optimization Algorithm**: Implements a simplified Sequential Minimal Optimization (SMO) algorithm
3. **Kernel Trick**: Uses linear kernel (dot product)
4. **Support Vectors**: Tracks alpha values to identify support vectors
5. **Bias Term**: Computes and updates the bias parameter `b`

## Important Notes:

- This is a simplified educational implementation
- Full SVM requires more sophisticated optimization techniques
- The code demonstrates core concepts but lacks advanced features like RBF kernels
- Memory management and numerical stability could be improved for production use

To compile and run this program:
```bash
gfortran -o svm_example svm_example.f90
./svm_example
```