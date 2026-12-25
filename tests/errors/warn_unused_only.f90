! -Wunused-only (sfort -Wunused-only): names of ONLY lists nothing refers
! to: a named constant, a variable, a type, a procedure and a rename. Used:
! a type in a declaration, a kind, a procedure called from an internal
! procedure; a module passes on a name it makes PUBLIC.
! SFORT-OPTIONS: -Wunused-only
module wuo_base
    implicit none
    integer, parameter :: dp = kind(1.0d0), k = 3
    integer :: v = 1, w = 2
    type :: pt
        real(dp) :: x = 0
    end type pt
contains
    subroutine hello()
        print *, 'hello'
    end subroutine hello
    integer function twice(n)
        integer, intent(in) :: n
        twice = 2*n
    end function twice
end module wuo_base

module wuo_pass
    use wuo_base, only: k, v
    implicit none
    private
    public :: k
end module wuo_pass

program warn_unused_only
    use wuo_base, only: dp, k, v, w, pt, hello, twice, vv => v
    implicit none
    type(pt) :: p
    real(dp) :: y = 1
    p%x = y
    print *, w, p%x
    call inner()
contains
    subroutine inner()
        call hello()
    end subroutine inner
end program warn_unused_only
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unused_only.f90:24:28: warning: unused name "v" from module "wuo_base" [-Wunused-only]
! (Then:)
! warn_unused_only.f90:31:29: warning: unused name "k" from module "wuo_base" [-Wunused-only]
! warn_unused_only.f90:31:32: warning: unused name "v" from module "wuo_base" [-Wunused-only]
! warn_unused_only.f90:31:49: warning: unused name "twice" from module "wuo_base" [-Wunused-only]
! warn_unused_only.f90:31:56: warning: unused name "vv" from module "wuo_base" [-Wunused-only]
