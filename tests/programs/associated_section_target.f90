! ASSOCIATED(p, x) with a section or element of a pointer or TARGET array
! as x: true when p is associated with exactly those elements.
program associated_section_target
    implicit none
    integer, pointer :: t(:), q(:), e
    integer, target :: g(5) = 0
    type tt
        integer, pointer :: p(:) => null()
    end type tt
    type(tt) :: a
    allocate (t(4))
    t = [1, 2, 3, 4]
    q => t(2:3)
    a%p => t(2:3)
    print *, associated(q, t(2:3)), associated(a%p, t(2:3)), associated(a%p, q), associated(q, t), &
        associated(q, t(1:2))
    e => t(3)
    print *, associated(e, t(3)), associated(e, t(2))
    q => g(2:4)
    print *, associated(q, g(2:4)), associated(q, g), associated(q, g(2:3))
end program associated_section_target
