! MOD, MODULO and DIM with INTEGER arguments of different kinds, gfortran's
! extension (an error with -std=): both are converted to the larger kind,
! as mod(n8, 2) relies on.
program mod_mixed_integer_kinds
    use, intrinsic :: iso_fortran_env, only: int16, int64
    implicit none
    integer(int16) :: i2
    integer :: i4
    integer(int64) :: n8
    i2 = 7_int16
    i4 = -1000
    n8 = 12345678901_int64
    print *, mod(i2, i4), mod(i4, i2), modulo(i4, i2), dim(i2, i4)
    print *, mod(n8, 2), modulo(n8, 1000), dim(n8, 3)
    print *, kind(mod(i2, i4)), kind(mod(n8, 2)), kind(dim(i2, 1_int16))
end program mod_mixed_integer_kinds
