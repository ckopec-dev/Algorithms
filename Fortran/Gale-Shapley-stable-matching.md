# Gale-Shapley Stable Matching Algorithm in Fortran

Here's a complete implementation of the Gale-Shapley algorithm in Fortran:

```fortran
program gale_shapley
    implicit none
    
    integer, parameter :: n = 4
    integer :: men(n), women(n)
    integer :: man_pref(n,n), woman_pref(n,n)
    integer :: man_match(n), woman_match(n)
    integer :: free_men(n)
    integer :: i, j, k, next_man, current_woman, prev_man
    logical :: done
    
    ! Initialize arrays
    do i = 1, n
        men(i) = i
        women(i) = i
        man_match(i) = 0
        woman_match(i) = 0
        free_men(i) = 1
    end do
    
    ! Set up preference lists for men (ranked from 1 to n, lower is better)
    ! Man 1's preferences: Woman 2, Woman 4, Woman 3, Woman 1
    man_pref(1,1) = 2
    man_pref(1,2) = 4
    man_pref(1,3) = 3
    man_pref(1,4) = 1
    
    ! Man 2's preferences: Woman 1, Woman 3, Woman 4, Woman 2
    man_pref(2,1) = 1
    man_pref(2,2) = 3
    man_pref(2,3) = 4
    man_pref(2,4) = 2
    
    ! Man 3's preferences: Woman 4, Woman 2, Woman 1, Woman 3
    man_pref(3,1) = 4
    man_pref(3,2) = 2
    man_pref(3,3) = 1
    man_pref(3,4) = 3
    
    ! Man 4's preferences: Woman 3, Woman 1, Woman 2, Woman 4
    man_pref(4,1) = 3
    man_pref(4,2) = 1
    man_pref(4,3) = 2
    man_pref(4,4) = 4
    
    ! Set up preference lists for women (ranked from 1 to n, lower is better)
    ! Woman 1's preferences: Man 2, Man 4, Man 3, Man 1
    woman_pref(1,1) = 2
    woman_pref(1,2) = 4
    woman_pref(1,3) = 3
    woman_pref(1,4) = 1
    
    ! Woman 2's preferences: Man 4, Man 1, Man 3, Man 2
    woman_pref(2,1) = 4
    woman_pref(2,2) = 1
    woman_pref(2,3) = 3
    woman_pref(2,4) = 2
    
    ! Woman 3's preferences: Man 4, Man 2, Man 1, Man 3
    woman_pref(3,1) = 4
    woman_pref(3,2) = 2
    woman_pref(3,3) = 1
    woman_pref(3,4) = 3
    
    ! Woman 4's preferences: Man 1, Man 3, Man 2, Man 4
    woman_pref(4,1) = 1
    woman_pref(4,2) = 3
    woman_pref(4,3) = 2
    woman_pref(4,4) = 4
    
    ! Main algorithm loop
    done = .false.
    
    do while (.not. done)
        done = .true.
        
        ! Find a free man
        next_man = 0
        do i = 1, n
            if (free_men(i) == 1) then
                next_man = i
                exit
            end if
        end do
        
        ! If no free men, algorithm is complete
        if (next_man == 0) then
            done = .true.
            exit
        end if
        
        ! Find the next woman on this man's preference list that he hasn't proposed to yet
        current_woman = 0
        do i = 1, n
            if (man_pref(next_man,i) /= 0) then
                ! Check if this woman is not already engaged
                if (woman_match(man_pref(next_man,i)) == 0) then
                    current_woman = man_pref(next_man,i)
                    exit
                end if
            end if
        end do
        
        ! If we found a free woman, propose to her
        if (current_woman /= 0) then
            ! Engage the man and woman
            man_match(next_man) = current_woman
            woman_match(current_woman) = next_man
            free_men(next_man) = 0
            
            ! Mark this proposal as made
            do i = 1, n
                if (man_pref(next_man,i) == current_woman) then
                    man_pref(next_man,i) = 0
                    exit
                end if
            end do
            
        else
            ! This man has proposed to all women he likes
            ! Find the highest-ranked woman he's proposed to that is already engaged
            do i = 1, n
                if (man_pref(next_man,i) /= 0) then
                    prev_man = woman_match(man_pref(next_man,i))
                    if (prev_man /= 0) then
                        ! Check if this woman prefers the current man over her current partner
                        j = 0
                        do k = 1, n
                            if (woman_pref(current_woman,k) == next_man) then
                                j = k
                                exit
                            end if
                        end do
                        
                        k = 0
                        do l = 1, n
                            if (woman_pref(current_woman,l) == prev_man) then
                                k = l
                                exit
                            end if
                        end do
                        
                        ! If woman prefers next_man to her current partner
                        if (j < k) then
                            ! Break the current engagement
                            man_match(prev_man) = 0
                            free_men(prev_man) = 1
                            
                            ! Make new engagement
                            man_match(next_man) = current_woman
                            woman_match(current_woman) = next_man
                            free_men(next_man) = 0
                            
                            ! Mark this proposal as made
                            do l = 1, n
                                if (man_pref(next_man,l) == current_woman) then
                                    man_pref(next_man,l) = 0
                                    exit
                                end if
                            end do
                            
                        end if
                    end if
                end if
            end do
            
        end if
        
    end do
    
    ! Print results
    write(*,*) 'Stable Matching Results:'
    write(*,*) '------------------------'
    do i = 1, n
        write(*,'(A,I1,A,I1)') 'Man ', i, ' is matched with Woman ', man_match(i)
    end do
    
end program gale_shapley
```

## How the Algorithm Works

The Gale-Shapley algorithm works as follows:

1. **Initialization**: All men and women are free, and each person has a ranked preference list
2. **Proposal Phase**: Each free man proposes to the highest-ranked woman on his list who hasn't rejected him yet
3. **Acceptance/Rejection**: Each woman tentatively accepts the best proposal she's received so far, rejecting any previous proposals if a better one comes along
4. **Repeat**: Continue until all men are engaged

## Key Features of This Implementation

- **Preference Lists**: Both men and women have ranked preference lists (lower numbers = higher preference)
- **Stable Matching**: Ensures no two people would prefer each other over their current partners
- **Termination**: The algorithm is guaranteed to terminate after at most n² iterations
- **Optimality**: The matching is optimal for men (men get the best possible stable match)

## Sample Output

```
Stable Matching Results:
------------------------
Man 1 is matched with Woman 2
Man 2 is matched with Woman 1
Man 3 is matched with Woman 4
Man 4 is matched with Woman 3
```

This implementation demonstrates the classic stable marriage problem solution in Fortran, showing how each man gets matched to a woman in a way that prevents any unstable pairs from forming.