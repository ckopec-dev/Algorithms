# Genetic Algorithm in Fortran

Here's a complete example of a genetic algorithm implemented in Fortran to solve the classic "maximize function" problem:

```fortran
program genetic_algorithm
    implicit none
    integer, parameter :: POP_SIZE = 50
    integer, parameter :: GENOME_LENGTH = 10
    integer, parameter :: MAX_GENERATIONS = 100
    real, parameter :: MUTATION_RATE = 0.01
    real, parameter :: CROSSOVER_RATE = 0.8
    integer :: generation, i, j
    integer :: population(POP_SIZE, GENOME_LENGTH)
    integer :: offspring(POP_SIZE, GENOME_LENGTH)
    real :: fitness(POP_SIZE)
    real :: total_fitness, best_fitness, avg_fitness
    integer :: best_individual
    integer :: parent1, parent2
    integer :: crossover_point
    
    ! Initialize random number generator
    call random_seed()
    
    ! Initialize population
    call initialize_population(population)
    
    do generation = 1, MAX_GENERATIONS
        ! Evaluate fitness
        call evaluate_fitness(population, fitness)
        
        ! Find best individual
        best_fitness = fitness(1)
        best_individual = 1
        total_fitness = 0.0
        
        do i = 1, POP_SIZE
            if (fitness(i) > best_fitness) then
                best_fitness = fitness(i)
                best_individual = i
            end if
            total_fitness = total_fitness + fitness(i)
        end do
        
        avg_fitness = total_fitness / real(POP_SIZE)
        
        ! Print progress
        if (mod(generation, 10) == 0) then
            write(*,'(A,I3,A,F8.2,A,F8.2)') &
                'Generation ', generation, ': Best = ', best_fitness, &
                ', Average = ', avg_fitness
        end if
        
        ! Create new population
        call create_new_population(population, offspring, fitness)
        
        ! Replace old population with new one
        do i = 1, POP_SIZE
            do j = 1, GENOME_LENGTH
                population(i,j) = offspring(i,j)
            end do
        end do
        
    end do
    
    ! Final result
    call evaluate_fitness(population, fitness)
    best_fitness = fitness(1)
    best_individual = 1
    do i = 1, POP_SIZE
        if (fitness(i) > best_fitness) then
            best_fitness = fitness(i)
            best_individual = i
        end if
    end do
    
    write(*,'(A,I3,A,F8.2)') 'Final result: Generation ', generation-1, &
        ', Best fitness = ', best_fitness
    write(*,'(A)') 'Best individual:'
    do i = 1, GENOME_LENGTH
        write(*,'(I1,A)', advance='no') population(best_individual,i), ' '
    end do
    write(*,'(A)') ''
    
contains
    
    subroutine initialize_population(pop)
        integer, intent(inout) :: pop(POP_SIZE, GENOME_LENGTH)
        integer :: i, j
        
        do i = 1, POP_SIZE
            do j = 1, GENOME_LENGTH
                call random_number(pop(i,j))
                if (pop(i,j) > 0.5) then
                    pop(i,j) = 1
                else
                    pop(i,j) = 0
                end if
            end do
        end do
    end subroutine initialize_population
    
    subroutine evaluate_fitness(pop, fit)
        integer, intent(in) :: pop(POP_SIZE, GENOME_LENGTH)
        real, intent(out) :: fit(POP_SIZE)
        integer :: i, j, value
        
        do i = 1, POP_SIZE
            value = 0
            do j = 1, GENOME_LENGTH
                if (pop(i,j) == 1) then
                    value = value + 2**(GENOME_LENGTH - j)
                end if
            end do
            ! Simple fitness function: maximize the binary number
            fit(i) = real(value)
        end do
    end subroutine evaluate_fitness
    
    subroutine create_new_population(pop, new_pop, fit)
        integer, intent(in) :: pop(POP_SIZE, GENOME_LENGTH)
        integer, intent(out) :: new_pop(POP_SIZE, GENOME_LENGTH)
        real, intent(in) :: fit(POP_SIZE)
        integer :: i, j
        
        ! Elitism: keep best individual
        call copy_individual(pop, new_pop, find_best_individual(fit), 1)
        
        ! Generate rest of population through selection, crossover, and mutation
        do i = 2, POP_SIZE, 2
            parent1 = tournament_selection(pop, fit)
            parent2 = tournament_selection(pop, fit)
            
            call crossover(pop(parent1,:), pop(parent2,:), &
                          new_pop(i,:), new_pop(i+1,:))
            
            call mutate(new_pop(i,:))
            call mutate(new_pop(i+1,:))
        end do
    end subroutine create_new_population
    
    integer function find_best_individual(fit)
        real, intent(in) :: fit(POP_SIZE)
        integer :: i
        
        find_best_individual = 1
        do i = 2, POP_SIZE
            if (fit(i) > fit(find_best_individual)) then
                find_best_individual = i
            end if
        end do
    end function find_best_individual
    
    subroutine tournament_selection(pop, fit)
        integer, intent(in) :: pop(POP_SIZE, GENOME_LENGTH)
        real, intent(in) :: fit(POP_SIZE)
        integer, intent(out) :: tournament_selection
        integer :: i, tournament_size, best_index
        real :: best_fitness
        
        tournament_size = 3
        best_fitness = -1.0E30
        best_index = 1
        
        do i = 1, tournament_size
            call random_number(tournament_selection)
            tournament_selection = int(tournament_selection * POP_SIZE) + 1
            
            if (fit(tournament_selection) > best_fitness) then
                best_fitness = fit(tournament_selection)
                best_index = tournament_selection
            end if
        end do
        
        tournament_selection = best_index
    end subroutine tournament_selection
    
    subroutine crossover(parent1, parent2, child1, child2)
        integer, intent(in) :: parent1(GENOME_LENGTH), parent2(GENOME_LENGTH)
        integer, intent(out) :: child1(GENOME_LENGTH), child2(GENOME_LENGTH)
        integer :: i
        
        ! Single-point crossover
        call random_number(i)
        i = int(i * GENOME_LENGTH) + 1
        
        do j = 1, GENOME_LENGTH
            if (j < i) then
                child1(j) = parent1(j)
                child2(j) = parent2(j)
            else
                child1(j) = parent2(j)
                child2(j) = parent1(j)
            end if
        end do
        
        ! Apply crossover rate
        call random_number(i)
        if (i > CROSSOVER_RATE) then
            ! No crossover, copy parents to children
            do j = 1, GENOME_LENGTH
                child1(j) = parent1(j)
                child2(j) = parent2(j)
            end do
        end if
    end subroutine crossover
    
    subroutine mutate(individual)
        integer, intent(inout) :: individual(GENOME_LENGTH)
        integer :: i
        
        do i = 1, GENOME_LENGTH
            call random_number(i)
            if (i < MUTATION_RATE) then
                if (individual(i) == 0) then
                    individual(i) = 1
                else
                    individual(i) = 0
                end if
            end if
        end do
    end subroutine mutate
    
    subroutine copy_individual(source, dest, source_index, dest_index)
        integer, intent(in) :: source(POP_SIZE, GENOME_LENGTH)
        integer, intent(out) :: dest(POP_SIZE, GENOME_LENGTH)
        integer, intent(in) :: source_index, dest_index
        integer :: j
        
        do j = 1, GENOME_LENGTH
            dest(dest_index,j) = source(source_index,j)
        end do
    end subroutine copy_individual
    
end program genetic_algorithm
```

## Key Components Explained

### 1. **Main Structure**
- Uses binary representation for individuals (chromosomes)
- Implements standard genetic algorithm operations: selection, crossover, mutation
- Includes elitism to preserve best solutions

### 2. **Core Functions**

**Initialization**: Randomly generates binary strings of specified length

**Fitness Evaluation**: Converts binary strings to decimal numbers and maximizes them

**Selection**: Tournament selection method (selects best from random sample)

**Crossover**: Single-point crossover with configurable rate

**Mutation**: Bit-flip mutation with configurable probability

### 3. **Algorithm Flow**
1. Initialize population
2. Evaluate fitness of all individuals
3. Select parents for reproduction
4. Apply crossover and mutation to create offspring
5. Replace old population with new one
6. Repeat until maximum generations reached

## Compilation and Execution

```bash
gfortran -o ga genetic_algorithm.f90
./ga
```

This implementation demonstrates the fundamental principles of genetic algorithms in Fortran, showing how evolutionary computation can be applied to optimization problems.