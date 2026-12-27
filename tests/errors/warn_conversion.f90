! -Wconversion: conversions that may change a value, as gfortran's: in
! assignments, initializers, DO limits (to the DO variable's kind) and
! operands (INTEGER(8) in a default REAL sum), REAL to INTEGER, REAL(8) to
! REAL(4), INTEGER(8) to INTEGER(4), COMPLEX to REAL, INTEGER(8) to
! REAL(4). A constant (of literals and named constants) only where its
! value changes: 2.0 to INTEGER, 0.5_dp to REAL and -32768 to INTEGER(2)
! are exact, 16777217 to REAL(4) is not. Not widening, nor INT and REAL,
! which convert on purpose, nor initializers with functions.
! SFORT-OPTIONS: -Wconversion
program warn_conversion
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    real(dp), parameter :: half = 0.5_dp, third = 1.0_dp/3
    integer :: i = 2.0, k = 2.5
    integer(8) :: big
    real :: x = 0.5_dp, y
    real(dp) :: d
    complex :: z
    integer(2) :: s = -32768
    integer(4), parameter :: m = int(z'1111', 8)
    d = 1.5_dp
    big = 3
    z = (1.0, 2.0)
    x = d
    i = x
    k = big
    y = z
    x = half
    x = third
    d = x
    i = int(d)
    x = real(d)
    x = big
    x = 16777217
    y = big + x
    do s = 1, big
    end do
    print *, i, k, x, y, d, m
end program warn_conversion
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_conversion.f90:14:29: warning: change of value in conversion from REAL(4) to INTEGER(4) [-Wconversion]
! (Then:)
! warn_conversion.f90:24:9: warning: possible change of value in conversion from REAL(8) to REAL(4) [-Wconversion]
! warn_conversion.f90:25:9: warning: possible change of value in conversion from REAL(4) to INTEGER(4) [-Wconversion]
! warn_conversion.f90:26:9: warning: possible change of value in conversion from INTEGER(8) to INTEGER(4) [-Wconversion]
! warn_conversion.f90:27:9: warning: possible change of value in conversion from COMPLEX(4) to REAL(4) [-Wconversion]
! warn_conversion.f90:29:9: warning: change of value in conversion from REAL(8) to REAL(4) [-Wconversion]
! warn_conversion.f90:33:9: warning: possible change of value in conversion from INTEGER(8) to REAL(4) [-Wconversion]
! warn_conversion.f90:34:9: warning: change of value in conversion from INTEGER(4) to REAL(4) [-Wconversion]
! warn_conversion.f90:35:9: warning: possible change of value in conversion from INTEGER(8) to REAL(4) [-Wconversion]
! warn_conversion.f90:36:15: warning: possible change of value in conversion from INTEGER(8) to INTEGER(2) [-Wconversion]
