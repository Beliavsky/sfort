! An INTENT(IN) POINTER dummy array given an actual that is not a pointer
! (F2008): a TARGET array, a pointer's section, or a TARGET's section. The
! dummy is associated with it, so its changes through the dummy's target
! are the actual's.
module pointer_intent_in_target_m
    implicit none
contains
    subroutine show(p)
        integer, pointer, intent(in) :: p(:)
        print *, associated(p), size(p), lbound(p), p
        p(1) = p(1) + 100
    end subroutine show
    integer function total(p)
        real, pointer, intent(in) :: p(:, :)
        total = int(sum(p))
    end function total
end module pointer_intent_in_target_m

program pointer_intent_in_target
    use pointer_intent_in_target_m
    implicit none
    integer, target :: a(0:4) = [1, 2, 3, 4, 5]
    integer, pointer :: q(:)
    real, target :: r(2, 3) = 1.0
    call show(a)
    call show(a(2:3))
    print *, a
    allocate (q(3), source=[7, 8, 9])
    call show(q(:))
    print *, q
    print *, total(r), total(r(:, 2:3))
end program pointer_intent_in_target
