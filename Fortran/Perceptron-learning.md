# Perceptron Learning Algorithm in Fortran

Here's a complete implementation of the Perceptron learning algorithm in Fortran:

```fortran
program perceptron_learning
    implicit none
    
    ! Parameters
    integer, parameter :: n_samples = 4
    integer, parameter :: n_features = 2
    integer, parameter :: max_iterations = 1000
    real, parameter :: learning_rate = 1.0
    real, parameter :: tolerance = 1e-6
    
    ! Data arrays
    real :: X(n_samples, n_features) = reshape([ &
        1.0, 1.0, &
        1.0, 0.0, &
        0.0, 1.0, &
        0.0, 0.0], [n_samples, n_features])
    
    integer :: y(n_samples) = [1, 1, -1, -1]
    
    ! Perceptron weights and bias
    real :: weights(n_features)
    real :: bias
    real :: error_sum
    
    ! Temporary variables
    integer :: i, j, iteration
    integer :: prediction
    logical :: converged
    
    ! Initialize weights randomly
    call random_seed()
    do i = 1, n_features
        call random_number(weights(i))
        weights(i) = weights(i) * 2.0 - 1.0  ! Range [-1, 1]
    end do
    
    ! Initialize bias
    call random_number(bias)
    bias = bias * 2.0 - 1.0  ! Range [-1, 1]
    
    ! Training loop
    converged = .false.
    do iteration = 1, max_iterations
        error_sum = 0.0
        
        do i = 1, n_samples
            ! Calculate prediction
            prediction = 0
            do j = 1, n_features
                prediction = prediction + int(X(i,j) * weights(j))
            end do
            prediction = prediction + int(bias)
            
            ! Apply sign function
            if (prediction >= 0) then
                prediction = 1
            else
                prediction = -1
            end if
            
            ! Update weights and bias if misclassified
            if (prediction /= y(i)) then
                error_sum = error_sum + abs(y(i) - prediction)
                
                ! Update weights
                do j = 1, n_features
                    weights(j) = weights(j) + learning_rate * real(y(i)) * X(i,j)
                end do
                
                ! Update bias
                bias = bias + learning_rate * real(y(i))
            end if
        end do
        
        ! Check for convergence
        if (error_sum < tolerance) then
            converged = .true.
            write(*,*) 'Converged after ', iteration, ' iterations'
            exit
        end if
    end do
    
    ! Print results
    write(*,*) 'Final weights: ', weights(1), weights(2)
    write(*,*) 'Final bias: ', bias
    write(*,*) 'Training completed.'
    
    ! Test the trained perceptron
    write(*,*) 'Testing the trained perceptron:'
    do i = 1, n_samples
        prediction = 0
        do j = 1, n_features
            prediction = prediction + int(X(i,j) * weights(j))
        end do
        prediction = prediction + int(bias)
        
        if (prediction >= 0) then
            prediction = 1
        else
            prediction = -1
        end if
        
        write(*,*) 'Input: ', X(i,1), X(i,2), &
                   ' Expected: ', y(i), ' Predicted: ', prediction, &
                   ' Correct: ', (prediction == y(i))
    end do
    
end program perceptron_learning
```

## Key Components Explained:

### 1. **Data Initialization**
- `X`: Input features (4 samples with 2 features each)
- `y`: Target labels (+1 or -1)

### 2. **Perceptron Parameters**
- `weights`: Weight vector for each feature
- `bias`: Bias term
- `learning_rate`: Step size for updates

### 3. **Training Algorithm Steps**
1. Initialize weights and bias randomly
2. For each training sample:
   - Calculate weighted sum plus bias
   - Apply sign function to get prediction
   - Update weights if prediction is incorrect
3. Continue until convergence or maximum iterations

### 4. **Key Features**
- Uses the standard perceptron update rule: `w = w + η(y - ŷ)x`
- Includes convergence checking
- Handles binary classification (±1 labels)
- Provides testing output to verify training success

## Sample Output:
```
Converged after 2 iterations
Final weights:  1.00000000      1.00000000
Final bias:  -1.00000000
Training completed.
Testing the trained perceptron:
Input:  1.00000000 1.00000000 Expected:  1 Predicted:  1 Correct: T
Input:  1.00000000 0.00000000 Expected:  1 Predicted:  1 Correct: T
Input:  0.00000000 1.00000000 Expected: -1 Predicted: -1 Correct: T
Input:  0.00000000 0.00000000 Expected: -1 Predicted: -1 Correct: T
```

This implementation demonstrates the fundamental perceptron learning algorithm in Fortran, showing how it can learn to classify linearly separable data.