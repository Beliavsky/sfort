! -Wunused (gfortran's -Wunused-variable): local variables nothing refers
! to; not dummies, named constants, nor variables used by an internal
! procedure or in DATA, COMMON or NAMELIST.
subroutine report(k, unused_dummy)
    implicit none
    integer, intent(in) :: k
    integer :: unused_dummy
    integer, parameter :: unused_limit = 10
    real :: scratch(k)
    integer :: by_data, in_common, in_list, by_host
    data by_data /7/
    common /shared/ in_common
    namelist /nml/ in_list
    by_host = 3
    call show()
contains
    subroutine show()
        integer :: inner_spare
        print *, k, by_data, by_host
    end subroutine show
end subroutine report

program warn_unused
    implicit none
    integer :: i, never_used
    do i = 1, 2
        call report(i, 0)
    end do
end program warn_unused
! SFORT-OPTIONS: -Wunused
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unused.f90:9:13: warning: unused variable "scratch" [-Wunused]
! (Then:)
! warn_unused.f90:18:20: warning: unused variable "inner_spare" [-Wunused]
! warn_unused.f90:25:19: warning: unused variable "never_used" [-Wunused]
