! -Wrepeated-if: successive IF constructs testing the same condition, which
! nothing in the procedure changes (nder, a dummy nothing changes), as in
! Burkardt's zoomin: one IF construct would do. Not where the condition
! names a variable the blocks may change (k), nor an IF with a label.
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

program warn_repeated_if
    implicit none
    integer :: k
    k = 1
    call tests(2, k)
end program warn_repeated_if
! SFORT-OPTIONS: -Wrepeated-if
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_repeated_if.f90:10:5: warning: the 2 IF constructs after this one, to line 17, test the same condition, which nothing changes: they can be one IF construct [-Wrepeated-if]
