! A C source (file.c) without --compile: sfort cannot call C functions when
! it runs a program itself, so it says so (not a Fortran syntax error).
program main
    use, intrinsic :: iso_c_binding, only: c_double, c_int, c_char, c_null_char
    implicit none
    interface
        function c_sum(x, n) result(s) bind(c, name='c_sum')
            import :: c_double, c_int
            integer(c_int), value :: n
            real(c_double), intent(in) :: x(n)
            real(c_double) :: s
        end function c_sum
        subroutine c_scale(x, n, f) bind(c, name='c_scale')
            import :: c_double, c_int
            integer(c_int), value :: n
            real(c_double), intent(inout) :: x(n)
            real(c_double), value :: f
        end subroutine c_scale
        function c_length(s) result(n) bind(c, name='c_length')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: s(*)
            integer(c_int) :: n
        end function c_length
    end interface
    real(c_double) :: x(4) = [1d0, 2d0, 3d0, 4d0]
    print *, c_sum(x, 4_c_int)
    call c_scale(x, 4_c_int, 0.5d0)
    print *, x
    print *, c_length('hello'//c_null_char)
end program main
