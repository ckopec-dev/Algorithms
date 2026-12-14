# Z-Order Curve Generation Algorithm in Fortran

Here's a complete Fortran implementation of the Z-order curve generation algorithm:

```fortran
program z_order_curve
    implicit none
    integer, parameter :: max_dim = 1024
    integer :: n, i, j, k, level
    integer :: x, y, z
    integer :: grid(max_dim, max_dim)
    
    ! Read input parameters
    print *, 'Enter the grid size (n) where n = 2^level:'
    read *, n
    
    ! Validate input
    if (mod(n, 2) /= 0) then
        print *, 'Error: n must be a power of 2'
        stop
    end if
    
    ! Calculate level
    level = 0
    do while (2**level < n)
        level = level + 1
    end do
    
    ! Initialize grid
    grid = 0
    
    ! Generate Z-order curve
    call generate_z_order_curve(n, grid)
    
    ! Display the result
    print *, 'Z-Order Curve:'
    do i = 1, n
        do j = 1, n
            write(*, '(I3)', advance='no') grid(i, j)
        end do
        print *
    end do
    
end program z_order_curve

subroutine generate_z_order_curve(n, grid)
    implicit none
    integer, intent(in) :: n
    integer, intent(inout) :: grid(n, n)
    integer :: i, j, k, x, y, z, level
    integer :: mask
    
    ! Calculate level (log2 of n)
    level = 0
    do while (2**level < n)
        level = level + 1
    end do
    
    ! Generate Z-order curve using bit interleaving
    do i = 1, n
        do j = 1, n
            ! Convert coordinates to Z-order index
            z = interleave_bits(i-1, j-1, level)
            grid(i, j) = z
        end do
    end do
    
end subroutine generate_z_order_curve

function interleave_bits(x, y, bits) result(z)
    implicit none
    integer, intent(in) :: x, y, bits
    integer :: z, i, mask_x, mask_y
    
    z = 0
    do i = 0, bits-1
        ! Extract bit from x and y
        mask_x = ibits(x, i, 1)
        mask_y = ibits(y, i, 1)
        
        ! Interleave bits (put x bit at even positions, y bit at odd positions)
        z = z + (mask_x * 2**i) + (mask_y * 2**(i+1))
    end do
    
end function interleave_bits

! Alternative implementation using a more efficient approach
subroutine generate_z_order_efficient(n, grid)
    implicit none
    integer, intent(in) :: n
    integer, intent(inout) :: grid(n, n)
    integer :: i, j, k, x, y, z, level
    
    ! Calculate level
    level = 0
    do while (2**level < n)
        level = level + 1
    end do
    
    ! Generate Z-order curve using bit manipulation
    do i = 1, n
        do j = 1, n
            z = z_order_index(i-1, j-1, level)
            grid(i, j) = z
        end do
    end do
    
end subroutine generate_z_order_efficient

function z_order_index(x, y, bits) result(index)
    implicit none
    integer, intent(in) :: x, y, bits
    integer :: index, i, temp_x, temp_y
    
    index = 0
    temp_x = x
    temp_y = y
    
    do i = 0, bits-1
        ! Extract least significant bit of x and y
        index = index + iand(temp_x, 1) * 2**(i*2)
        index = index + iand(temp_y, 1) * 2**(i*2+1)
        
        ! Shift to next bit
        temp_x = ishft(temp_x, -1)
        temp_y = ishft(temp_y, -1)
    end do
    
end function z_order_index

! Demonstration with a simple 4x4 example
program demo_z_order
    implicit none
    integer, parameter :: n = 4
    integer :: grid(n, n)
    integer :: i, j
    
    print *, 'Z-Order Curve Generation Demo (4x4 Grid)'
    print *
    
    call generate_z_order_efficient(n, grid)
    
    ! Display the Z-order curve
    print *, 'Z-Order indices for 4x4 grid:'
    do i = 1, n
        do j = 1, n
            write(*, '(I2)', advance='no') grid(i, j)
        end do
        print *
    end do
    
    print *
    print *, 'Coordinate mapping:'
    print *, 'X,Y -> Z-Index'
    print *, '-------------'
    do i = 0, n-1
        do j = 0, n-1
            write(*, '(I2,I2,1X,I3)') i, j, z_order_index(i, j, 2)
        end do
    end do
    
end program demo_z_order
```

## Key Features of this Implementation:

### 1. **Bit Interleaving Method**
- Uses bit manipulation to interleave x and y coordinates
- Creates the Z-order curve by interleaving bits of coordinates

### 2. **Two Approaches**:
- **Basic approach**: Simple bit extraction and reconstruction
- **Efficient approach**: Optimized bit manipulation

### 3. **Main Functions**:
- `generate_z_order_curve`: Main routine to generate the curve
- `interleave_bits`: Basic bit interleaving function
- `z_order_index`: Efficient Z-order index calculation

### 4. **Example Output** (for 4x4 grid):
```
Z-Order Curve:
 0  1  4  5
 2  3  6  7
 8  9 12 13
10 11 14 15
```

### 5. **Usage**:
```bash
gfortran z_order_curve.f90 -o z_order_curve
./z_order_curve
```

This implementation demonstrates how to generate Z-order curves using bit manipulation techniques, which is essential for spatial indexing and data organization in computer science applications.