! -Wunguarded-optional: an OPTIONAL dummy argument used where no test has
! found it present (the condition of an IF or ELSE IF, of a conditional
! expression, an IF that leaves the block when it is absent), each dummy
! once. Passing one on to an OPTIONAL dummy, or as a later argument of an
! intrinsic, is not a reference. In -Wextra, not -Wall.
! SFORT-OPTIONS: -Wunguarded-optional
module warn_unguarded_optional_m
    implicit none
contains
    subroutine inner(x, y)
        real, intent(in) :: x
        real, intent(in), optional :: y
        if (present(y)) print *, x + y
    end subroutine inner
    subroutine guarded(a, b, c, d, e, f, g)
        real, intent(in) :: a
        real, intent(in), optional :: b, c, d, e, f
        integer, intent(in), optional :: g(:)
        real :: t
        if (present(b)) then
            t = a + b
        else if (present(c)) then
            t = a + c
        end if
        if (.not. present(d)) return
        t = t + d
        call inner(a, e)
        t = max(a, 0.0)
        t = (present(f) ? f : 0.0)
        if (present(g)) t = t + sum(g)
        print *, t
    end subroutine guarded
    subroutine unguarded(a, b, c, d, n, w)
        real, intent(in) :: a
        real, intent(in), optional :: b, c, d
        integer, intent(in), optional :: n
        real, intent(out), optional :: w
        real :: t
        t = a + b
        if (present(c)) then
            t = t + 1
        else
            t = t + c
        end if
        print *, sqrt(d)
        t = real(size([1.0, 2.0], n))
        w = t
    end subroutine unguarded
end module warn_unguarded_optional_m
program warn_unguarded_optional
    use warn_unguarded_optional_m
    call guarded(1.0, 2.0, d=3.0)
end program warn_unguarded_optional
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unguarded_optional.f90:39:17: warning: OPTIONAL dummy argument "b" is used where no test has found it present: if it is absent, the reference is an error; test present(b) first [-Wunguarded-optional]
! (Then:)
! warn_unguarded_optional.f90:43:21: warning: OPTIONAL dummy argument "c" is used where no test has found it present: if it is absent, the reference is an error; test present(c) first [-Wunguarded-optional]
! warn_unguarded_optional.f90:45:23: warning: OPTIONAL dummy argument "d" is used where no test has found it present: if it is absent, the reference is an error; test present(d) first [-Wunguarded-optional]
! warn_unguarded_optional.f90:47:9: warning: OPTIONAL dummy argument "w" is used where no test has found it present: if it is absent, the reference is an error; test present(w) first [-Wunguarded-optional]
