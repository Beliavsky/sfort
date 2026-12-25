! -Wunused-parameter (in -Wextra, as in gfortran): local named constants
! nothing refers to, in a procedure and in a BLOCK construct; a kind in a
! literal (1.5_dp, .true._lk) is a reference. -Wunused reports the BLOCK's
! unused variable.
subroutine s(k)
    implicit none
    integer, intent(in) :: k
    integer, parameter :: dp = kind(1d0), unused_n = 5, used_n = 4
    integer, parameter :: lk = kind(.true.), ik = kind(1)
    real(dp) :: x
    logical(lk) :: t
    x = 1.5_dp*used_n + 2_ik
    t = .true._lk
    print *, x, k, t
    block
        integer :: block_spare, block_used
        integer, parameter :: block_const = 2
        block_used = 1
        print *, block_used
    end block
end subroutine s

program warn_unused_parameter
    implicit none
    call s(1)
end program warn_unused_parameter
! SFORT-OPTIONS: -Wextra
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unused_parameter.f90:8:43: warning: unused parameter "unused_n" [-Wunused-parameter]
! (Then:)
! warn_unused_parameter.f90:16:20: warning: unused variable "block_spare" [-Wunused]
! warn_unused_parameter.f90:17:31: warning: unused parameter "block_const" [-Wunused-parameter]
