! -Wmissing-intent, -Wcould-be-intent-in and -Wcould-be-intent-out: dummies
! with no INTENT (and the one each can have: IN if nothing changes it, OUT
! if it gets a whole new value first, INOUT if every call changes it), and
! INTENT(INOUT) ones that nothing changes, or whose value on entry is never
! used. Not procedures, POINTER or VALUE dummies; not the INTENT(INOUT) of
! a procedure passed as an argument, whose interface others fix.
! SFORT-OPTIONS: -Wmissing-intent -Wcould-be-intent-in -Wcould-be-intent-out
module intents_m
    implicit none
contains
    subroutine no_intents(a, b, c, d, p, v, f)
        real :: a, b, c, d
        real, pointer :: p
        real, value :: v
        interface
            real function f(x)
                real, intent(in) :: x
            end function f
        end interface
        b = a + v + f(1.0)
        c = c + 1
        if (a > 0) d = 0
        p = 1
    end subroutine no_intents

    subroutine inouts(x, y, z)
        real, intent(inout) :: x, y, z
        print *, x
        y = 2
        z = z + y
    end subroutine inouts

    subroutine passed(x)
        real, intent(inout) :: x
        print *, x
    end subroutine passed

    subroutine run()
        call apply(passed)
    end subroutine run

    subroutine apply(s)
        interface
            subroutine s(x)
                real, intent(inout) :: x
            end subroutine s
        end interface
        real :: r
        r = 1
        call s(r)
    end subroutine apply

    real function half(x)
        real, intent(in) :: x
        half = x/2
    end function half
end module intents_m

program warn_intents
    use intents_m
    implicit none
    real :: a = 1, b, c = 0, d = 3, x = 1, y, z = 0
    real, pointer :: p
    allocate (p)
    call no_intents(a, b, c, d, p, 2.0, half)
    call inouts(x, y, z)
    call run()
    print *, b, c, d, y, z
end program warn_intents
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_intents.f90:12:17: warning: dummy argument "a" has no INTENT; nothing changes it, so it can be INTENT(IN) [-Wmissing-intent]
! (Then:)
! warn_intents.f90:12:20: warning: dummy argument "b" has no INTENT; its value on entry is never used, so it can be INTENT(OUT) [-Wmissing-intent]
! warn_intents.f90:12:23: warning: dummy argument "c" has no INTENT; it is changed, so it can be INTENT(INOUT) [-Wmissing-intent]
! warn_intents.f90:12:26: warning: dummy argument "d" has no INTENT [-Wmissing-intent]
! warn_intents.f90:27:32: warning: dummy argument "x" is INTENT(INOUT) but nothing changes it; it can be INTENT(IN) [-Wcould-be-intent-in]
! warn_intents.f90:27:35: warning: dummy argument "y" is INTENT(INOUT) but its value on entry is never used; it can be INTENT(OUT) [-Wcould-be-intent-out]
