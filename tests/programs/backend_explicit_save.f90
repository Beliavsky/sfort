! The backend writes SAVE on a variable of a procedure that keeps a value
! between calls because it is given one (an initializer, an initialized
! pointer, DATA), each in a declaration of its own, so that no other entity
! gets the attribute; an initialized variable nothing changes becomes a
! named constant. Not in the main program, whose variables are SAVE anyway.
program backend_explicit_save
    implicit none
    integer :: m = 5, q
    real, pointer :: pp => null()
    q = 1
    m = m + q
    print *, m, associated(pp)
    call s(1)
    call s(2)
contains
    subroutine s(k)
        integer, intent(in) :: k
        integer :: a = 1, b, c(2) = [3, 4]
        real, pointer :: p => null()
        integer :: d
        data d / 7 /
        b = k
        a = a + b
        d = d + 1
        print *, a, b, c, d, associated(p)
    end subroutine s
end program backend_explicit_save
! EMIT-CONTAINS: integer :: m = 5, q
! EMIT-CONTAINS: integer :: b
! EMIT-CONTAINS: integer, save :: a = 1, d = 7
! EMIT-CONTAINS: integer, parameter :: c(2) = [3, 4]
! EMIT-CONTAINS: real, pointer, save :: p => null()
