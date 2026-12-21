! SFORT-OPTIONS: --one-line-ifs
! With --one-line-ifs an IF construct with no ELSE and one statement in its
! body is written as an IF statement; not one with a comment inside, an
! ELSE, a name, two statements, an IF statement in its body (which an IF
! statement cannot hold), or a statement continued on another line.
program oneif
    implicit none
    integer :: i, n, k(5)
    real :: x
    logical :: m(5)
    n = 0
    x = 2.5
    k = [1, 2, 3, 4, 5]
    do i = 1, 5
        if (mod(i, 2) == 0) then
            n = n + i
        end if
        if (i == 4) then
            cycle
        end if
        if (i > 3) then
            print *, 'large', i ! a trailing comment
        end if
        if (i == 1) then
            ! a comment inside
            x = x + 1
        end if
        if (i == 2) then
            x = x * 2
        else
            x = x - 1
        end if
        if (i == 3) then
            if (n > 0) n = n + 100
        end if
        named: if (i == 5) then
            n = n + 1
        end if named
        if (i == 5) then
            call show(n)
        end if
        if (i == 1) then
            n = n + 1
            n = n + 2
        end if
        if (i == 2) then
            if (x > 0) then
                x = -x
            end if
        end if
        if (i == 4) then
            k(i) = k(i) + 1000000 + 2000000 + 3000000 + 4000000 + 5000000 + 6000000 + 7000000 + 8000000 + 9000000
        end if
    end do
    m = k > 2
    if (n > 0) then
        where (m) k = 0
    end if
    if (n > 0) then
        go to 10
    end if
10  print *, n, x, k
    call skips(5)
    call skips(1)
    call skips(0)
contains
    ! IF (c) GO TO l over one statement, and GO TO a RETURN: IF statements too.
    subroutine skips(n)
        integer, intent(in) :: n
        integer :: r
        r = 1
        if (n == 0) go to 90
        if (n > 2) go to 10
        r = r + 1
10      continue
        r = r*3
        r = r + 4
        r = r - 1
        print *, 'skips', n, r
        return
90      continue
        return
    end subroutine skips

    subroutine show(j)
        integer, intent(in) :: j
        print *, 'show', j
    end subroutine show
end program oneif
! EMIT-CONTAINS: if (mod(i, 2) == 0) n = n + i
! EMIT-CONTAINS: if (n <= 2) r = r + 1
! EMIT-CONTAINS: if (n == 0) return
! EMIT-CONTAINS: if (i == 4) cycle
! EMIT-CONTAINS: if (i > 3) print *, 'large', i  ! a trailing comment
! EMIT-CONTAINS: if (i == 5) call show(n)
! EMIT-CONTAINS: if (x > 0) x = -x
! EMIT-CONTAINS: named: if (i == 5) then
! EMIT-LACKS: if (i == 1) x = x + 1
! EMIT-LACKS: if (i == 2) x = x*2
! EMIT-LACKS: if (i == 3) if
! EMIT-LACKS: if (i == 2) if
! EMIT-LACKS: if (i == 4) k(i)
! EMIT-LACKS: if (n > 0) where
