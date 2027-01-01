! SFORT-OPTIONS: --keep-goto
! A function's dummy changed only sometimes (clip2's n) is INTENT(INOUT)
! though references pass it a constant: in an assignment (either side), a
! PRINT item or a CALL's argument the reference passes a copy, assigned
! just before the statement, which takes its label. One passed a constant
! where no copy can be made (an IF's condition, an implied DO, which may
! call it again) stays without INTENT (keep2's m).
program copies_fn
    implicit none
    integer, parameter :: five = 5
    integer :: k, j, t, i, clip2, keep2
    integer :: v(2)
    k = clip2(3) + clip2(five)
    print *, k, clip2(2)
    call show(clip2(1))
    j = 7
    v = 0
    v(clip2(0) + 1) = clip2(j)
    print *, v(1), j
    t = 0
10  k = clip2(1) + t
    t = t + 1
    if (t < 3) go to 10
    print *, k, t
    if (keep2(4) > 1) print *, 'if'
    print *, (keep2(i), i = 1, 2)
end program copies_fn

integer function clip2(n)
    implicit none
    integer :: n
    if (n < 0) n = 0
    clip2 = 2*n
end function clip2

integer function keep2(m)
    implicit none
    integer :: m
    if (m < 0) m = 0
    keep2 = 2*m
end function keep2

subroutine show(m)
    implicit none
    integer, intent(in) :: m
    print *, 'show', m
end subroutine show
! EMIT-CONTAINS: integer, intent(inout) :: n
! EMIT-CONTAINS: sfort_copy1 = 3
! EMIT-CONTAINS: k = clip2(sfort_copy1) + clip2(sfort_copy2)
! EMIT-CONTAINS: print *, k, clip2(sfort_copy3)
! EMIT-CONTAINS: call show(clip2(sfort_copy4))
! EMIT-CONTAINS: v(clip2(sfort_copy5) + 1) = clip2(j)
! EMIT-CONTAINS: 10 sfort_copy6 = 1
! EMIT-LACKS: intent(inout) :: m
