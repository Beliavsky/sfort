! SFORT-OPTIONS: --procedure-interfaces=functions --callback-shape=assumed --keep-unused
! With --callback-shape=assumed, a dummy procedure a library calls with
! arrays whose bounds are not among the call's arguments (call f(t, y, dy)
! with y(n)) gets an interface whose array dummies are assumed shape, y(:),
! instead of staying EXTERNAL. Not where the dummy is passed on to one
! without the same interface (step calls g and passes it to advance, which
! calls it with a scalar where step passes an array, so has none): a
! procedure taking assumed-shape arrays must not be reached through an
! implicit interface, so both keep EXTERNAL.
subroutine euler_step(f, n, t, y, h)
    implicit none
    external :: f
    integer, intent(in) :: n
    real, intent(inout) :: t, y(n)
    real, intent(in) :: h
    real :: dy(n)
    call f(t, y, dy)
    y = y + h*dy
    t = t + h
end subroutine euler_step

subroutine step(g, n, t, y)
    implicit none
    external :: g
    integer, intent(in) :: n
    real, intent(inout) :: t, y(n)
    real :: dy(n)
    call g(t, y, dy)
    call advance(g, n, t, y)
end subroutine step

subroutine advance(g, n, t, y)
    implicit none
    external :: g
    integer, intent(in) :: n
    real, intent(inout) :: t, y(n)
    real :: dy(n)
    call g(t, y + 1.0, dy)
    call g(t, 2.0, dy)
    y = y + dy
end subroutine advance

program callback_shape
    implicit none
    print *, 'ok'
end program callback_shape
! EMIT-CONTAINS: procedure(sub_real_realv_realv) :: f
! EMIT-CONTAINS: real, intent(inout) :: a2(:)
! EMIT-CONTAINS: external :: g
! EMIT-LACKS: procedure(sub_real_realv_realv_2)

