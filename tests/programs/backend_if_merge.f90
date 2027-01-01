! Successive IF constructs testing the same condition, which nothing in the
! procedure changes (nder, INTENT(IN)), written by the backend as one IF
! construct of their blocks, with the comments between them (Burkardt's
! zoomin). Not where a block may change what the condition tests (k).
subroutine tests(nder, k)
    implicit none
    integer, intent(in) :: nder
    integer :: k
    !  First.
    if (1 <= nder) then
        print *, 'first'
    end if
    !  Second.
    if (1 <= nder) then
        print *, 'second'
    end if
    if (1 <= nder) then
        print *, 'third'
    end if
    if (k > 0) then
        k = k - 1
    end if
    if (k > 0) then
        print *, 'k'
    end if
end subroutine tests

program backend_if_merge
    implicit none
    integer :: k
    k = 1
    call tests(2, k)
end program backend_if_merge
! EMIT-CONTAINS: if (nder >= 1) then
! EMIT-LACKS: if (nder >= 1) print
! EMIT-CONTAINS: if (k > 0) k = k - 1
! EMIT-CONTAINS: if (k > 0) print *, 'k'
