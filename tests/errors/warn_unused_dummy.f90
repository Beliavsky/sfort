! -Wunused-dummy-argument (in -Wall, as in gfortran): dummy arguments the
! procedure never uses. Not those of a procedure bound to a type, passed as
! an actual argument or the target of a procedure pointer (others fix its
! interface), of a separate module procedure (its interface body does), nor
! an INTENT(OUT) dummy that is ALLOCATABLE or of derived type (deallocated
! or initialized on entry), nor one used only in another's declaration.
module shapes
    implicit none
    type :: t
    contains
        procedure :: m
    end type t
    interface
        module subroutine separate(z)
            integer, intent(in) :: z
        end subroutine separate
    end interface
    abstract interface
        real function fn(x, y)
            real, intent(in) :: x, y
        end function fn
    end interface
contains
    subroutine m(self, x)
        class(t), intent(in) :: self
        integer, intent(in) :: x
    end subroutine m
    real function passed(x, y)
        real, intent(in) :: x, y
        passed = x
    end function passed
    real function pointed(x, y)
        real, intent(in) :: x, y
        pointed = y
    end function pointed
    subroutine sub(a, b, n, v, f)
        integer, intent(in) :: a, b, n
        real, intent(in) :: v(n)
        interface
            real function f(y)
                real, intent(in) :: y
            end function f
        end interface
        print *, a, size(v)
    end subroutine sub
    subroutine apply(g)
        procedure(fn) :: g
        procedure(fn), pointer :: p
        p => pointed
        print *, g(1.0, 2.0), p(1.0, 2.0)
    end subroutine apply
    subroutine run()
        call apply(passed)
    end subroutine run
    module procedure separate
        print *, 'separate'
    end procedure separate
    subroutine reset(v, w)
        integer, allocatable, intent(out) :: v(:)
        type(t), intent(out) :: w
    end subroutine reset
end module shapes

program warn_unused_dummy
    use shapes
    implicit none
    call run()
end program warn_unused_dummy
! SFORT-OPTIONS: -Wunused-dummy-argument
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unused_dummy.f90:36:23: warning: unused dummy argument "b" [-Wunused-dummy-argument]
! (Then:)
! warn_unused_dummy.f90:36:32: warning: unused dummy argument "f" [-Wunused-dummy-argument]
