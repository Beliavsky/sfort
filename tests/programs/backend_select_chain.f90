! The backend writes an IF construct that tests one INTEGER or CHARACTER
! variable against literals, with three or more tests, as SELECT CASE: v == c
! either way round, an .OR. of those, and lo <= v .AND. v <= hi as a range;
! ELSE as CASE DEFAULT. Not a chain where two tests share a value (the first
! wins in IF), one that tests another variable, a REAL variable, or one of
! two tests.
program backend_select_chain
    implicit none
    integer :: i
    real :: r
    character(len=3) :: s
    do i = -1, 8
        call kinds(i)
    end do
    do i = 1, 4
        s = merge('ab ', 'cd ', mod(i, 2) == 0)
        if (i == 3) s = 'x'
        if (s == 'ab') then
            print *, 'ab'
        else if ('cd' == s) then
            print *, 'cd'
        else if (s == 'x' .or. s == 'y') then
            print *, 'x or y'
        end if
    end do
    r = 2.0
    if (r == 1.0) then
        print *, 'one'
    else if (r == 2.0) then
        print *, 'two'
    else if (r == 3.0) then
        print *, 'three'
    end if
contains
    subroutine kinds(n)
        integer, intent(in) :: n
        if (n == 1) then
            print *, n, 'one'
        else if (n == 2 .or. n == 3) then
            print *, n, 'two or three'
        else if (4 <= n .and. n <= 6) then
            print *, n, 'four to six'
        else if (n == -1) then
            print *, n, 'minus one'
        else
            print *, n, 'other'
        end if
        ! (Overlapping: stays.)
        if (n == 1) then
            print *, 'a'
        else if (n == 2) then
            print *, 'b'
        else if (1 <= n .and. n <= 3) then
            print *, 'c'
        end if
        ! (Two variables: stays.)
        if (n == 1) then
            print *, 'p'
        else if (n == 2) then
            print *, 'q'
        else if (i == 3) then
            print *, 'r'
        end if
        ! (Two tests: stays.)
        if (n == 7) then
            print *, 'seven'
        else if (n == 8) then
            print *, 'eight'
        end if
    end subroutine kinds
end program backend_select_chain
! EMIT-CONTAINS: select case (n)
! EMIT-CONTAINS: case (2, 3)
! EMIT-CONTAINS: case (4:6)
! EMIT-CONTAINS: case (-1)
! EMIT-CONTAINS: case default
! EMIT-CONTAINS: select case (s)
! EMIT-CONTAINS: case ('x', 'y')
! EMIT-CONTAINS: else if (1 <= n .and. n <= 3) then
! EMIT-CONTAINS: else if (i == 3) then
! EMIT-CONTAINS: else if (n == 8) then
! EMIT-CONTAINS: else if (r == 2.0) then
