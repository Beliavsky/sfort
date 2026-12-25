! The module sfort --c-interfaces writes for lib.c (c_interfaces_generate checks
! that it still does), used by a program built with sfort --compile.
program main
    use lib_c
    implicit none
    real(c_double) :: x(4) = [1d0, 2d0, 3d0, 4d0]
    integer(c_int) :: k(1)
    type(point) :: p, q
    type(item_t) :: it
    print *, c_sum(x, 4_c_int)
    call c_scale(x, 4_c_int, 0.5d0)
    print *, x
    print *, c_length('hello'//c_null_char)
    call c_get(k)
    print *, k
    p = point(1d0, 2d0)
    q = point(3d0, 6d0)
    p = c_mid(p, q)
    print *, p%x, p%y
    call c_move(p, 1d0)
    print *, p%x, c_norm2(p)
    call c_label(it, 7_c_int)
    print *, it%id, it%name(1:4)
    print *, c_big(5_c_int32_t)
    print *, c_apply(c_funloc(twice), 2.5d0)
    print *, c_associated(c_open())
    print *, c_color(GREEN), c_color(BLUE), c_count()
contains
    real(c_double) function twice(v) bind(c)
        real(c_double), value :: v
        twice = 2*v
    end function twice
end program main
