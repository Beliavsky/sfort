! -Wshadow: a local variable or named constant of a module procedure, or of
! an internal procedure of one, with the name of a variable or constant of
! the module, which it hides (fortran-bug-checks' "local copy" bugs: a
! procedure declares its own radix, and no longer sees the module's). Not a
! dummy argument or a function result, nor an internal procedure's local
! that hides its host procedure's (a loop index of its own).
! SFORT-OPTIONS: -Wshadow
module warn_shadow_m
    implicit none
    integer :: radix = 2, l = 0, n = 5
    integer, parameter :: kmax = 10
contains
    subroutine set(nb)
        integer, intent(in) :: nb
        integer :: radix
        radix = 16
        l = nb*radix
    end subroutine set
    integer function count(n) result(l)
        integer, intent(in) :: n
        l = n + kmax
    end function count
    subroutine outer()
        integer :: i
        i = 1
        call inner()
        print *, i, l
    contains
        subroutine inner()
            integer :: i, kmax
            kmax = 3
            do i = 1, kmax
                l = l + i
            end do
        end subroutine inner
    end subroutine outer
end module warn_shadow_m

program warn_shadow
    use warn_shadow_m
    implicit none
    call set(3)
    print *, radix, l, count(1)
    call outer()
end program warn_shadow
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_shadow.f90:15:20: warning: "radix" declared in "set" hides the variable of that name of module "warn_shadow_m": the procedure neither sees nor sets the module's [-Wshadow]
! (Then:)
! warn_shadow.f90:30:27: warning: "kmax" declared in "inner" hides the named constant of that name of module "warn_shadow_m": the procedure does not see its value [-Wshadow]
