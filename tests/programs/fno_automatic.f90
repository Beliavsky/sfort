! -fno-automatic: locals keep their values between calls, as if SAVE;
! with -finit-local-zero they start as zero once. Implicitly typed locals
! too, and those of a procedure with a SAVE statement naming nothing (which
! are not set again on entry). A RECURSIVE procedure's locals are still new
! in each call.
program fno_automatic
    call s(1)
    call s(2)
    call t(1)
    call t(2)
    print *, f(3)
contains
    subroutine s(k)
        integer, intent(in) :: k
        integer :: n, v(3)
        real :: x
        n = n + 1
        v(k) = v(k) + k
        x = x + 0.5
        icount = icount + 10
        print *, k, n, v, x, icount
    end subroutine s

    subroutine t(k)
        integer, intent(in) :: k
        save
        if (k == 2) print *, 'second:', jt, yt
        jt = 7
        yt = 2.5
    end subroutine t

    recursive integer function f(k) result(r)
        integer, intent(in) :: k
        integer :: loc
        loc = loc + k
        r = loc
        if (k > 1) r = r + f(k - 1)
    end function f
end program fno_automatic
! SFORT-OPTIONS: -finit-local-zero -fno-automatic --implicit-typing
