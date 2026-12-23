! POINTERs in COMMON blocks, scalar and array: one pointer shared by the
! units that name the block (Fujitsu suite 0070_0187).
program common_pointer
    implicit none
    integer, pointer :: p, q(:)
    common /c1/ p
    common /c2/ q
    allocate (p, q(3))
    p = 3
    q = [1, 2, 3]
    call show
    call change
    print *, p, q, size(q)
end program common_pointer

subroutine show
    implicit none
    integer, pointer :: r, s(:)
    common /c1/ r
    common /c2/ s
    print *, associated(r), r, s
end subroutine show

subroutine change
    implicit none
    integer, pointer :: r, s(:)
    integer, target, save :: t(2) = [7, 8]
    common /c1/ r
    common /c2/ s
    r = 5
    s => t
end subroutine change
