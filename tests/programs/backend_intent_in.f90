! SFORT-OPTIONS: --procedure-interfaces=none
! The backend declares a dummy argument without INTENT as INTENT(IN) where
! nothing may change it: not assigned, read, written as an internal file,
! a DO variable, an ASSOCIATE selector, changed by an internal procedure,
! or passed to a procedure that may change it (an external procedure of
! the program is followed; an intrinsic subroutine, a dummy procedure or
! a cycle of calls counts as a change). Not procedure or POINTER dummies.
! One every call changes is INTENT(INOUT) (MULT's Y, TWICE's X).
program backend_intent_in
    implicit none
    real :: a(3), s, t
    integer :: n, k
    real, target :: z
    real, pointer :: pz
    external :: twice
    real, external :: first
    n = 3
    a = 1.5
    k = 10
    z = 0.5
    pz => z
    call total(a, n, s)
    call scale(a, n, 2.0)
    call wrap(a, n)
    call host(a, n)
    call bump(k)
    call apply(twice, a(1))
    call point(pz)
    call down(k, 3)
    t = first(a, n)
    print *, s, a, t, k, z
contains
    subroutine point(p)
        real, pointer :: p
        p = p + 1
    end subroutine point
end program backend_intent_in

subroutine total(x, n, s)
    integer :: n
    real :: x(n), s
    integer :: i
    s = 0
    do i = 1, n
        s = s + x(i)
    end do
end subroutine total

subroutine scale(x, n, c)
    integer :: n
    real :: x(n), c
    call mult(x, n, c)
end subroutine scale

subroutine mult(y, m, c)
    integer :: m
    real :: y(m), c
    y = y*c
end subroutine mult

subroutine wrap(y, m)
    integer :: m
    real :: y(m)
    call assoc(y, m)
end subroutine wrap

! (Copied as written: the backend does not translate ASSOCIATE.)
subroutine assoc(x, n)
    integer :: n
    real :: x(n)
    associate (v => x)
        v(1) = v(1) + n
    end associate
end subroutine assoc

subroutine host(x, n)
    integer :: n
    real :: x(n)
    call inner()
contains
    subroutine inner()
        x(n) = -x(n)
    end subroutine inner
end subroutine host

subroutine bump(k)
    integer :: k
    call mvbits(5, 0, 2, k, 0)
end subroutine bump

subroutine apply(f, x)
    external :: f
    real :: x
    call f(x)
end subroutine apply

subroutine twice(x)
    real :: x
    x = 2*x
end subroutine twice

recursive subroutine down(k, n)
    integer :: k, n
    if (n > 0) call up(k, n - 1)
end subroutine down

recursive subroutine up(k, n)
    integer :: k, n
    if (n > 0) call down(k, n - 1)
end subroutine up

real function first(x, n)
    integer :: n
    real :: x(n)
    first = x(1) + n
end function first
! EMIT-CONTAINS: real, intent(out) :: s
! EMIT-CONTAINS: integer, intent(in) :: n
! EMIT-CONTAINS: real, intent(in) :: x(n)
! EMIT-CONTAINS: real, intent(in) :: c
! EMIT-CONTAINS: real, intent(inout) :: y(m)
! EMIT-CONTAINS: real :: x(n)
! EMIT-CONTAINS: integer :: n, k
! EMIT-CONTAINS: external :: f
! EMIT-CONTAINS: real, intent(inout) :: x
! EMIT-CONTAINS: real, pointer :: p
! EMIT-LACKS: real, intent(in) :: x(n), s
! EMIT-LACKS: real, intent(in) :: y(m)
! EMIT-CONTAINS: integer, intent(in) :: m
! EMIT-LACKS: integer, intent(in) :: k
! EMIT-LACKS: intent(in) :: f
! EMIT-LACKS: pointer, intent(in)
