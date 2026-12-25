! Interfaces to the C functions of lib.c, written by sfort --c-interfaces.
! C does not say whether a pointer argument is an array or one value the
! function sets: the lines marked "check" say what to check.
module lib_c
    use, intrinsic :: iso_c_binding
    implicit none

    type, bind(c) :: point
        real(c_double) :: x
        real(c_double) :: y
    end type point

    type, bind(c) :: item_t
        integer(c_int) :: id
        character(kind=c_char) :: name(16)
        type(point) :: where
    end type item_t

    ! enum color
    enum, bind(c)
        enumerator :: RED
        enumerator :: GREEN = 5
        enumerator :: BLUE
    end enum

    interface

        function c_sum(x, n) result(res) bind(c, name='c_sum')
            import :: c_double, c_int
            implicit none
            real(c_double), intent(in) :: x(*)
            integer(c_int), value :: n
            real(c_double) :: res
        end function c_sum

        subroutine c_scale(x, n, f) bind(c, name='c_scale')
            import :: c_double, c_int
            implicit none
            real(c_double) :: x(*) ! check: an array, or one value it sets (then no (*), intent(out))
            integer(c_int), value :: n
            real(c_double), value :: f
        end subroutine c_scale

        function c_length(s) result(res) bind(c, name='c_length')
            import :: c_char, c_int
            implicit none
            character(kind=c_char), intent(in) :: s(*)
            integer(c_int) :: res
        end function c_length

        subroutine c_get(n) bind(c, name='c_get')
            import :: c_int
            implicit none
            integer(c_int) :: n(*) ! check: an array, or one value it sets (then no (*), intent(out))
        end subroutine c_get

        function c_mid(a, b) result(res) bind(c, name='c_mid')
            import :: point
            implicit none
            type(point), value :: a
            type(point), value :: b
            type(point) :: res
        end function c_mid

        subroutine c_move(p, dx) bind(c, name='c_move')
            import :: point, c_double
            implicit none
            type(point) :: p ! check: one point, or an array of them (then add (*))
            real(c_double), value :: dx
        end subroutine c_move

        function c_norm2(p) result(res) bind(c, name='c_norm2')
            import :: point, c_double
            implicit none
            type(point), intent(in) :: p
            real(c_double) :: res
        end function c_norm2

        subroutine c_label(it, id) bind(c, name='c_label')
            import :: item_t, c_int
            implicit none
            type(item_t) :: it ! check: one item_t, or an array of them (then add (*))
            integer(c_int), value :: id
        end subroutine c_label

        function c_big(a) result(res) bind(c, name='c_big')
            import :: c_int32_t, c_int64_t
            implicit none
            integer(c_int32_t), value :: a ! unsigned in C
            integer(c_int64_t) :: res
        end function c_big

        function c_apply(f, x) result(res) bind(c, name='c_apply')
            import :: c_funptr, c_double
            implicit none
            type(c_funptr), value :: f ! a C function pointer: c_funloc of a BIND(C) procedure
            real(c_double), value :: x
            real(c_double) :: res
        end function c_apply

        function c_open() result(res) bind(c, name='c_open')
            import :: c_ptr
            implicit none
            type(c_ptr) :: res ! a C pointer
        end function c_open

        function c_color(c) result(res) bind(c, name='c_color')
            import :: c_int
            implicit none
            integer(c_int), value :: c
            integer(c_int) :: res
        end function c_color

        function c_count() result(res) bind(c, name='c_count')
            import :: c_int
            implicit none
            integer(c_int) :: res
        end function c_count
    end interface

    ! Left out:
    ! union number: Fortran has no interoperable unions
    ! int c_log(const char *fmt, ...): variadic (...), which BIND(C) interfaces cannot declare
    ! double c_first(union number u): parameter 1: a union, which Fortran cannot declare
end module lib_c
